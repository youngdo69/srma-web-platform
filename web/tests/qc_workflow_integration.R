source("web/load.R")

local({
  row<-list(outcome_name="Repeat procedure",outcome_definition="Repeat procedure",
    timepoint="12 months",intervention_group="Group A",comparator_group="Group B",
    intervention_events="3",intervention_total="20",comparator_events="4",comparator_total="18")
  a<-"Repeat procedure at 12 months in Group A 3/20"
  b<-"Repeat procedure at 12 months in Group B 4/18"
  matched<-web_qc_search_primary_pdf(row,c(a,b))
  stopifnot(identical(matched[[1L]]$source_comparison$definition,"EXACT_TEXT_MATCH"),
    identical(matched[[1L]]$source_comparison$timepoint,"EXACT_TEXT_MATCH"),
    identical(matched[[1L]]$source_comparison$events_total$intervention,"EXACT_CONTEXT_MATCH"),
    identical(matched[[2L]]$source_comparison$events_total$comparator,"EXACT_CONTEXT_MATCH"))
  ambiguous<-web_qc_search_primary_pdf(row,c(a,"Repeat procedure at 6 months in Group B 3 of 20"))
  combined<-web_qc_search_primary_pdf(row,"Repeat procedure at 6 and 12 months in Group A 3/20")
  adjacent<-web_qc_search_primary_pdf(row,"Repeat procedure at 12 months   Group A 3/20")
  stopifnot(all(vapply(c(ambiguous,combined,adjacent),function(x)
    identical(x$source_comparison$events_total$intervention,"REVIEW_REQUIRED"),logical(1))))

  root<-tempfile("qc-workflow-")
  dir.create(root)
  on.exit(unlink(root,recursive=TRUE),add=TRUE)
  settings<-list(data_root=root)
  con<-DBI::dbConnect(RSQLite::SQLite(),":memory:")
  on.exit(DBI::dbDisconnect(con),add=TRUE)
  commands<-c(
    "CREATE TABLE projects(id,workspace_id,title)",
    "CREATE TABLE project_versions(id,project_id)",
    "CREATE TABLE workspace_members(workspace_id,user_id)",
    "CREATE TABLE evidence_versions(version_id,project_id,parent_version_id,stage)",
    "CREATE TABLE manuscript_versions(version_id,project_id,evidence_version_id)",
    "CREATE TABLE gates(id,project_id,version_id,gate_type,status,reviewer_id)",
    "CREATE TABLE audit_events(project_id,object_id,event_type)",
    "CREATE TABLE jobs(id,project_id,version_id,operation,state,idempotency_key,updated_at,created_at)",
    "INSERT INTO projects VALUES('p','w','Fixture')",
    "INSERT INTO project_versions VALUES('plan','p')",
    "INSERT INTO workspace_members VALUES('w','owner')",
    "INSERT INTO evidence_versions VALUES('old','p','source','EXTRACTION'),('draft','p','old','EXTRACTION'),('ready','p','draft','READY'),('sibling','p','old','READY'),('other','q','draft','READY')",
    "INSERT INTO manuscript_versions VALUES('original','p','old')",
    "INSERT INTO gates VALUES('plan-gate','p','plan','analysis_plan','PENDING',NULL)")
  for(sql in commands)DBI::dbExecute(con,sql)

  binding<-list(project_id="p",manuscript_version_id="original",evidence_version_id="old")
  scope_id<-web_c2_hash(binding)
  sha<-strrep("a",64L)
  e<-list(id=strrep("b",32L),binding=binding,actor="editor",decision="MODIFY",family="primary",
    evidence=list(list(row_id="extraction",report="paper",sha256=sha,
      matches=list(list(page=2L,excerpt="Quoted source")))))
  e$evidence_sha256<-web_c2_hash(e$evidence)
  choice<-names(web_qc_bound_revision_choices(list(family=e$family,sources=e$evidence)))[[1L]]
  marker<-list(event="QC_CONFIRMATION_DRAFT",row_id="extraction",actor="editor",source_version="old",
    confirmation=list(scope=scope_id,event_id=e$id,choice_id=choice))
  event_dir<-file.path(root,"qc-confirmation",scope_id)
  dir.create(event_dir,recursive=TRUE)
  event_file<-file.path(event_dir,paste0(e$id,".json"))
  write_event<-function(x)jsonlite::write_json(list(event=x,sha256=web_c2_hash(x)),event_file,auto_unbox=TRUE)
  write_event(e)
  row<-verified_row<-list(.row_id="extraction",outcome_row_id="eligible",screening_id="paper",.pdf_sha256=sha,
    .actor="editor",.verified_by="reviewer",verification_status="Verified",human_include_in_planned_analysis="Yes")
  draft_row<-c(verified_row[c(".row_id","screening_id",".pdf_sha256")],
    list(source_location="PDF page 2",source_evidence="Quoted source"))
  draft<-list(row=list(version_id="draft"),packet=list(history=list(marker),
    tables=list(Target_Outcome_Verification=list(draft_row))))
  ready<-function(version)list(row=list(version_id=version),
    packet=list(history=list(marker),tables=list(Target_Outcome_Verification=list(row))))
  local_scope<-new.env(parent=environment(web_qc_followup_affected))
  local_scope$web_b2_context<-function(con,settings,actor,project_id,version_id) {
    stopifnot(project_id=="p")
    if(version_id=="draft")draft else ready(version_id)
  }
  local_scope$web_c1_context<-function(con,settings,actor,project_id,version_id,current) {
    stopifnot(project_id=="p",isTRUE(current))
    list(packet=list(stage="PLAN",evidence_version="ready",
      plan=list(row_ids=as.list(if(version_id=="plan")"eligible" else "unrelated"))))
  }
  functions<-c("web_qc_followup_affected","web_qc_followup_eligible","web_qc_followup_queue",
    "web_qc_followup_decide_gate","web_qc_followup_worker_complete","web_qc_followup_reconcile")
  for(n in functions) {
    f<-get(n,mode="function")
    environment(f)<-local_scope
    assign(n,f,local_scope)
  }
  affected<-function(version,row_ids="eligible")
    local_scope$web_qc_followup_affected(con,settings,"owner","p",ready(version),row_ids)
  stopifnot(identical(affected("ready"),"eligible"),!length(affected("sibling")),
    !length(affected("other")),!length(affected("ready","unrelated")))
  row$.verified_by<-"editor"
  stopifnot(!length(affected("ready")))
  row<-verified_row
  bad<-e
  bad$binding$project_id<-"q"
  write_event(bad)
  stopifnot(!length(affected("ready")))
  write_event(e)

  local_scope$web_decide_gate<-function(con,actor,project_id,gate_id,decision,rationale) {
    web_exec(con,"UPDATE gates SET status=?s,reviewer_id=?a WHERE project_id=?p AND id=?g",
      s=decision,a=actor,p=project_id,g=gate_id)
  }
  local_scope$web_submit<-function(con,settings,actor,project_id,version_id,operation,idempotency_key) {
    stopifnot(operation=="run_meta_analysis",version_id=="plan",
      identical(idempotency_key,web_qc_followup_job_key(version_id,operation)),
      identical(web_query(con,"SELECT status FROM gates WHERE id='plan-gate'")$status,"APPROVED"))
    web_exec(con,"INSERT INTO jobs VALUES('job',?p,?v,?op,'QUEUED',?k,'1','1')",
      p=project_id,v=version_id,op=operation,k=idempotency_key)
    "job"
  }
  local_scope$web_scoped_job<-function(con,actor,project_id,version_id,job_id,operation)
    web_query(con,"SELECT state FROM jobs WHERE project_id=?p AND version_id=?v AND id=?j AND operation=?o",
      p=project_id,v=version_id,j=job_id,o=operation)
  local_scope$web_qc_followup_register<-function(con,settings,actor,project_id,version_id,job_id,operation) {
    stopifnot(project_id=="p",version_id=="plan", job_id=="job", operation=="run_meta_analysis",
      identical(local_scope$web_scoped_job(con,actor,project_id,version_id,job_id,operation)$state,"COMPLETE"))
    list(version_id="unapproved-result")
  }
  local_scope$web_audit<-function(con,project,event,object,detail)
    web_exec(con,"INSERT INTO audit_events VALUES(?p,?o,?e)",p=project$id,o=object,e=event)

  stopifnot(is.null(local_scope$web_qc_followup_queue(con,settings,"owner","p","unrelated","run_meta_analysis")))
  triggered<-local_scope$web_qc_followup_decide_gate(con,settings,"reviewer","p","plan-gate","APPROVED","Reviewed plan")
  stopifnot(identical(triggered$followup$worker_state,"QUEUED"),
    is.null(local_scope$web_qc_followup_reconcile(con,settings)))
  DBI::dbExecute(con,"UPDATE jobs SET state='COMPLETE'")
  saved<-local_scope$web_qc_followup_reconcile(con,settings)
  stopifnot(identical(saved$version_id,"unapproved-result"),
    is.null(local_scope$web_qc_followup_reconcile(con,settings)),!nzchar(web_qc_followup_job_key("v","run_r40")))

  submit_scope<-new.env(parent=environment(web_submit))
  for(guard in c("web_b2_guard","web_c1_guard","web_c2_guard","web_c3_guard","web_pipeline_prerequisites","web_require_activated"))
    assign(guard,function(...)invisible(TRUE),submit_scope)
  submit_scope$web_authorize<-function(...)list(id="p",workspace_id="w")
  submit_scope$web_register_engine<-function(...)"engine"
  submit<-web_submit
  environment(submit)<-submit_scope
  stopifnot(identical(submit(con,settings,"owner","p","plan","run_meta_analysis","manual-click"),"job"),
    identical(submit(con,settings,"owner","p","plan","run_meta_analysis",
      web_qc_followup_job_key("plan","run_meta_analysis")),"job"))

  analysis<-list(stage="APPROVED",evidence_version="ready",plan=list(row_ids=list("eligible")))
  manuscript<-list(stage="HUMAN_EDITED",evidence_version="ready",source=list(analyses=list(result=analysis)),
    sections=setNames(lapply(web_c2_sections(),function(x)list(status="APPROVED")),web_c2_sections()))
  local_scope$web_c1_context<-function(...)list(packet=analysis)
  local_scope$web_c2_context<-function(...)list(packet=manuscript)
  permit_word<-function()local_scope$web_qc_followup_eligible(con,settings,"owner","p","word","generate_manuscript_docx")
  stopifnot(permit_word())
  manuscript$source$route<-"NARRATIVE"
  stopifnot(!permit_word())
  manuscript$source$route<-"QUANTITATIVE"
  manuscript$sections[[1L]]$status<-"REVIEW_REQUIRED"
  stopifnot(!permit_word())
  cat("Contextual PDF comparisons, exact revision lineage, approval-triggered queue and separate result registration PASS\n")
})
