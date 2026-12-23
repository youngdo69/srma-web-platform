source("web/load.R")
source("web/qc/runtime.R",encoding="UTF-8")

local({
  con<-DBI::dbConnect(RSQLite::SQLite(),":memory:")
  on.exit(DBI::dbDisconnect(con),add=TRUE)
  root<-tempfile("qc-p4-")
  stopifnot(dir.create(root))
  root<-web_inside(root,tempdir())
  on.exit(unlink(root,recursive=TRUE),add=TRUE)
  settings<-list(data_root=root,engine_root=web_root)
  sql<-c(
    "CREATE TABLE projects(id TEXT,canonical_id TEXT)",
    "CREATE TABLE project_versions(id TEXT,project_id TEXT,version INTEGER,manifest_json TEXT,config_hash TEXT)",
    "CREATE TABLE version_origins(version_id TEXT,project_id TEXT,kind TEXT)",
    "CREATE TABLE gates(id TEXT,project_id TEXT,version_id TEXT,gate_type TEXT,status TEXT,decision TEXT,reviewer_id TEXT,decided_at TEXT,rationale TEXT)",
    "CREATE TABLE evidence_versions(version_id TEXT,project_id TEXT,parent_version_id TEXT,stage TEXT)",
    "CREATE TABLE analysis_versions(version_id TEXT)",
    "CREATE TABLE manuscript_versions(version_id TEXT,project_id TEXT,evidence_version_id TEXT)",
    "CREATE TABLE nma_versions(version_id TEXT,project_id TEXT,evidence_version_id TEXT,stage TEXT)",
    "CREATE TABLE artifacts(id TEXT,project_id TEXT,version_id TEXT,logical_name TEXT,status TEXT,checksum TEXT,approval_state TEXT,job_id TEXT,storage_locator TEXT)",
    "INSERT INTO projects VALUES('p','canonical')",
    "INSERT INTO manuscript_versions VALUES('original','p','source'),('next','p','ready')",
    "INSERT INTO evidence_versions VALUES('source','p','older','EXTRACTION'),('draft','p','source','EXTRACTION'),('ready','p','draft','EXTRACTION'),('sibling','p','source','READY')",
    "INSERT INTO version_origins VALUES('approved','p','ACTIVATED')")
  for(statement in sql)DBI::dbExecute(con,statement)
  sha<-strrep("a",64L)
  manifest<-list("config/project_config.yml"=sha,"config/generated/web_evidence.json"=sha)
  DBI::dbAppendTable(con,"project_versions",data.frame(id=c("approved","source","ready"),
    project_id="p",version=1:3,manifest_json=as.character(web_json(manifest)),config_hash=sha))
  put_gate<-function(id,type,rationale)web_exec(con,paste(
    "INSERT INTO gates VALUES(?i,'p','approved',?k,'APPROVED','APPROVED','reviewer','time',?r)"),
    i=id,k=type,r=rationale)
  put_gate("registration","protocol_registration","Registration status: In progress")
  config<-list(protocol=list(synthesis_method="narrative",certainty=list(required=TRUE)),
    registration=list(status="REGISTERED",registration_id="fixture-id"))
  x<-list(stage="REVIEW_REQUIRED",evidence_version="ready",source=c(list(project_version="ready",analyses=list()),config),
    docx=list(docx_sha256=sha),reference_sha256=sha,
    production=list(qc=list(publication_9cd=list(frozen=TRUE))))
  x$source_sha256<-web_c2_hash(x$source)
  binding<-list(project_id="p",manuscript_version_id="original",evidence_version_id="source")
  context<-list(binding=binding,scope=web_c2_hash(binding),route="NARRATIVE")
  item<-function(id)list(id=id,family="primary",proposal="Fixture decision",
    sources=list(list(row_id=id,report="report",sha256=sha,
      matches=list(list(page=2L,excerpt="Fixture endpoint and timepoint")))),impact=list("evidence","r40"))
  context$items<-list(item("row-a"),item("row-b"))
  scope<-new.env(parent=globalenv())
  scope$web_qc_confirmation_context<-function(con,settings,actor,project_id,version_id,for_save) {
    stopifnot(project_id=="p",version_id=="original",isTRUE(for_save))
    context
  }
  save<-web_qc_confirmation_save
  environment(save)<-scope
  record<-function(id,decision)save(con,settings,"editor","p","original",id,decision,"Reviewed fixture")
  event_a<-record("row-a","MODIFY")
  event_b<-record("row-b","MODIFY")
  marker<-function(event)list(event="QC_CONFIRMATION_DRAFT",row_id=event$item_id,actor=event$actor,
    source_version="source",confirmation=list(scope=context$scope,event_id=event$id,choice_id=names(
      web_qc_bound_revision_choices(list(family="primary",sources=event$evidence)))[[1L]]))
  markers<-list(marker(event_a),marker(event_b))
  row<-function(id)list(.row_id=id,screening_id="report",.pdf_sha256=sha,.actor="editor",
    .verified_by="reviewer",verified_at="verification-time",verification_status="Verified",
    source_location="PDF page 2",source_evidence="Fixture endpoint and timepoint")
  packet<-list(history=markers,tables=list(Target_Outcome_Verification=list(row("row-a"),row("row-b"))),
    synthesis_plan=list(decisions=list(list(mode="NARRATIVE"))))
  draft<-packet
  scope$web_b2_context<-function(con,settings,actor,project_id,version_id) {
    stopifnot(actor=="editor",project_id=="p",version_id=="source")
    origin<-row("row-a")
    origin$.verified_by<-NULL
    origin$verification_status<-"Needs clarification"
    list(packet=list(stage="EXTRACTION",tables=list(Target_Outcome_Verification=list(origin))))
  }
  scope$web_b2_edit<-function(con,settings,actor,project_id,version_id,table,row_id,values,
                              require_current,qc_confirmation) {
    stopifnot(actor=="editor",project_id=="p",version_id=="source",table=="Target_Outcome_Verification",
      row_id=="row-a",isTRUE(require_current),identical(qc_confirmation,markers[[1L]]$confirmation))
    draft$tables$Target_Outcome_Verification[[1L]]$source_location<<-values$source_location
    draft$tables$Target_Outcome_Verification[[1L]]$source_evidence<<-values$source_evidence
    list(version_id="draft")
  }
  apply<-web_qc_confirmation_apply
  environment(apply)<-scope
  applied_draft<-apply(con,settings,"editor","p","original","row-a",markers[[1L]]$confirmation$choice_id)
  stopifnot(identical(applied_draft$version_id,"draft"),
    identical(applied_draft$followup$decision_id,event_a$id),
    identical(applied_draft$followup$outcome,"INDEPENDENT_VERIFICATION_REQUIRED"))
  request<-function(action,args) {
    stopifnot(args$project_id=="p")
    switch(action,configuration=config,evidence_view=if(args$version_id=="draft")draft else packet)
  }
  collect<-function()srma_qc_link_collect(request,con,settings,"p","next",x)
  stopifnot(is.null(collect()$protocol),is.null(collect()$registration))
  put_gate("configuration","configuration_human_review","Reviewed frozen protocol")
  stopifnot(identical(collect()$protocol$approval_ids,list("configuration")),is.null(collect()$registration))
  stopifnot(identical(collect()$protocol$approvals[[1L]]$reviewer_id,"reviewer"))
  web_exec(con,"UPDATE gates SET rationale=?r WHERE id='registration'",
    r="Registration status: Registered\nRegistration ID or URL: fixture-id")
  stopifnot(identical(collect()$registration$approval_ids,list("registration")))
  web_exec(con,"UPDATE project_versions SET config_hash=?h WHERE id='approved'",h=strrep("b",64L))
  stopifnot(is.null(collect()$protocol),is.null(collect()$registration))
  web_exec(con,"UPDATE project_versions SET config_hash=?h WHERE id='approved'",h=sha)

  approval<-list(stage="VERIFIED_SOURCE",approval="APPROVED")
  snapshot<-list(links=list(protocol=approval,prisma=approval,references=approval),
    meta=list(selection_final=TRUE,narrative_final=TRUE),snapshot_sha256=sha,
    adaptive=list(source_sha256=x$source_sha256,evidence_version=x$evidence_version,
      profiles=list("CORE","NARRATIVE_SWIM"),certainty_required=TRUE,r40_required=TRUE))
  qc<-list(status="BLOCKED",ai=list(checks=list(list(rule_id="C03",status="NOT_ASSESSED"))))
  policy<-srma_qc_policy_load(web_root)
  contract<-function()web_r40_input_contract(con,settings,"p","next",x,collect(),snapshot,policy,qc)
  proof<-contract()
  applied<-function(p)p$binding$inputs$human_confirmation$binding$applied
  stopifnot(length(applied(proof))==2L,identical(applied(proof)[[1L]]$draft_version,"draft"),
    identical(applied(proof)[[1L]]$row_sha256,web_c2_hash(row("row-a"))),
    identical(proof$binding$inputs$r38$status,"NOT_ASSESSED"),
    identical(proof$binding$inputs$r39$status,"NOT_ASSESSED"),!proof$execution$ready)
  status<-srma_qc_submission_evaluate(x,qc,snapshot)
  stopifnot(all(c("PROTOCOL_REGISTRATION_PENDING","ROB_APPROVAL_PENDING","CERTAINTY_ASSESSMENT_PENDING") %in%
    unlist(status$blockers)),!any(c("PRISMA_APPROVAL_PENDING","REFERENCES_APPROVAL_PENDING") %in%
    unlist(status$blockers)))
  snapshot$links$registration<-approval
  stopifnot(!"PROTOCOL_REGISTRATION_PENDING" %in%
    unlist(srma_qc_submission_evaluate(x,qc,snapshot)$blockers))

  version_lineage<-web_qc_followup_ancestor(con,"p","ready")
  approvable<-function(v)web_qc_followup_marker_proof(con,settings,"p",v,markers[[1L]],
    packet$tables$Target_Outcome_Verification,function(...)draft)
  stopifnot(is.list(approvable(version_lineage)),
    is.null(approvable(version_lineage[version_lineage$version_id!="draft",])))
  packet$tables$Target_Outcome_Verification[[1L]]$.verified_by<-"editor"
  stopifnot(length(applied(contract()))==1L)
  packet$tables$Target_Outcome_Verification[[1L]]<-row("row-a")
  packet$tables$Target_Outcome_Verification[[1L]]$source_evidence<-"Other source"
  stopifnot(length(applied(contract()))==1L)
  packet$tables$Target_Outcome_Verification[[1L]]<-row("row-a")
  stopifnot(identical(web_qc_followup_markers(list(history=c(markers,list(
    within(markers[[1L]],confirmation$event_id<-"replacement")))))[[2L]]$confirmation$event_id,"replacement"))
  defer<-record("row-a","DEFER")
  entries<-web_qc_confirmation_log(settings,context)$events
  stopifnot(length(entries)==3L,identical(entries[[3L]]$id,defer$id),
    identical(entries[[3L]]$revalidation,"WAITING_FOR_EVIDENCE"))
  revised<-contract()
  stopifnot(length(applied(revised))==1L,identical(applied(revised)[[1L]],applied(proof)[[2L]]),
    !identical(revised$execution$sha256,proof$execution$sha256))

  rule<-web_r40_rule("NUMERIC_CLAIMS","Fixture rule")
  make_plan<-function(contract) {
    result<-list(ready=TRUE,binding=list(inputs_sha256=contract$sha256,ruleset="fixture-rules"),
      rules=list(NUMERIC_CLAIMS=rule))
    result$fingerprint<-web_c2_hash(result$binding)
    result
  }
  old_plan<-make_plan(proof)
  receipt<-list(status="PASS",input_contract_sha256=proof$sha256,validation_fingerprint=old_plan$fingerprint,
    validation_ruleset="fixture-rules",validation_checks=list(NUMERIC_CLAIMS=list(result="PASS",
      source_ref="fixture proof",artifact_id="artifact",sha256=sha)))
  check_artifact<-function(a)identical(a$artifact_id,"artifact") && identical(a$sha256,sha)
  stopifnot(is.list(web_r40_reuse_matrix(old_plan,list(receipt),check_artifact)),
    is.null(web_r40_reuse_matrix(make_plan(revised),list(receipt),check_artifact)),
    is.null(web_r40_reuse_matrix(old_plan,list(receipt),function(a)FALSE)))
  file<-file.path(root,"receipt-source.txt")
  writeLines("bound validation evidence",file)
  artifact<-list(id="artifact",version="next",checksum=web_sha(file))
  receipt_sources<-list(artifacts=list(artifact),read_artifact=function(a)file)
  check<-list(artifact_id=artifact$id,sha256=artifact$checksum)
  stopifnot(web_r40_verify_check(receipt_sources,"next",check),
    !web_r40_verify_check(receipt_sources,"original",check))
  writeLines("changed validation evidence",file)
  stopifnot(!web_r40_verify_check(receipt_sources,"next",check))
  DBI::dbAppendTable(con,"project_versions",data.frame(id="new-evidence",project_id="p",version=4L,
    manifest_json=as.character(web_json(manifest)),config_hash=sha))
  stopifnot(inherits(tryCatch(web_c1_current(con,"p","ready"),error=identity),"srma_web_error"),
    is.null(approvable(version_lineage)))
  rejected<-web_r40_apply_input_contract(status,revised,make_plan(revised))
  stopifnot(inherits(tryCatch(web_c3_require_submission(rejected),error=identity),"srma_web_error"))
  stopifnot(identical(web_b2_nr_summary(list(decision="NOT_REPORTED",values=list())),""),
    grepl("Intervention 0/7",web_b2_nr_summary(list(decision="CORRECTED",values=list(
      intervention_events="0",intervention_total="7",comparator_events="1",comparator_total="8"))),fixed=TRUE))
  cat("P4 isolated: approvals, correction lineage and invalidation, native readiness and submission denial PASS\n")
})
