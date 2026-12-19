source("web/load.R")
source("web/qc/runtime.R",encoding="UTF-8")

review_fixture<-function(two_studies=FALSE) {
  settings<-web_settings(data_root=tempfile("researcher-review-"))
  con<-web_db(settings)
  web_migrate(con,settings)
  web_local_identity(con)
  db<-function(sql)DBI::dbExecute(con,sql)
  db("INSERT INTO projects (id,workspace_id,canonical_id,title,created_at) VALUES('p','local-workspace','fixture','Fixture','time')")
  db("INSERT INTO project_versions VALUES('v','p',1,'sha','snapshot','{}','time')")
  db("INSERT INTO gates (id,project_id,workspace_id,version_id,gate_type,required_operation,status,created_at) VALUES('gate','p','local-workspace','v','manuscript_review','approve_manuscript','PENDING','time')")
  db("INSERT INTO app_users VALUES('reviewer-2','Second researcher')")
  db("INSERT INTO workspace_members VALUES('local-workspace','reviewer-2')")
  first<-strrep("a",64L); second<-strrep("b",64L)
  tok<-function(token,actor)web_exec(con,"INSERT INTO auth_sessions VALUES(?h,?a,'fixture',0,?e,0)",
    h=web_token_hash(token),a=actor,e=as.numeric(Sys.time())+600)
  tok(first,"local-researcher");tok(second,"reviewer-2")
  make_pdf<-function(name,label) {
    path<-file.path(settings$data_root,name)
    grDevices::pdf(path)
    graphics::plot.new()
    graphics::text(.5,.5,label)
    grDevices::dev.off()
    path
  }
  doc<-make_pdf("fixture.pdf","Isolated study source page")
  hash<-web_sha(doc)
  report<-function(file,id,study)list(screening_id=id,study_id=study,
    .pdf_relative=basename(file),.pdf_sha256=web_sha(file))
  reports<-list(report(doc,"report","Study_A"))
  if(two_studies)reports[[2L]]<-report(make_pdf("other.pdf","Second study source page"),"other","Study_B")
  rows<-lapply(reports,function(r)c(r,list(.row_id=if(r$screening_id=="report")"a" else "b",
    outcome_row_id=paste0(r$screening_id,"-endpoint"),outcome_name="repeat procedure")))
  packet<-list(final_study_selection=list(study_ids=lapply(rows,`[[`,"study_id")),
    tables=list(Author_Final_Review=reports,Target_Outcome_Verification=rows))
  version<-list(root=settings$data_root,manifest=setNames(lapply(reports,`[[`,".pdf_sha256"),
    vapply(reports,`[[`,character(1),".pdf_relative")))
  scope<-new.env(parent=globalenv())
  scope$web_c2_context<-function(con,settings,actor,project_id,version_id,...) {
    web_authorize(con,actor,project_id)
    web_assert(identical(version_id,"v"),"Archived version.","STALE_UPSTREAM_VERSION")
    list(packet=list(stage="REVIEW_REQUIRED",evidence_version="e",docx=list(present=TRUE)))
  }
  scope$web_b2_context<-function(...)list(version=version,packet=packet)
  sources<-lapply(rows,function(r)web_qc_primary_source(r,packet,version,
    read_pages=function(path)structure(if(r$study_id=="Study_A")
      "Repeat procedure. Isolated study source page" else "Repeat procedure. Second study source page",
      pdf_status="TEXT_EXTRACTED")))
  item<-list(id=strrep("1",64L),family="primary",question="Verify the study evidence",proposal="Fixture value",
    sources=sources,impact=list("outcome"))
  finding<-function(i,note,sha=reports[[i]]$.pdf_sha256)list(rule="C02",status="WARNING",
    scope=list(study_ids=list(reports[[i]]$study_id),outcome_ids=list(rows[[i]]$outcome_row_id)),
    references=list(paste(reports[[i]]$.pdf_relative,paste0("sha256=",sha),sep="; ")),
    excerpt=note)
  pico<-list(family="pico",sources=list(finding(1L,"First study comparator")))
  if(two_studies)pico$sources<-c(pico$sources,list(finding(2L,"Second study comparator"),
    finding(1L,"Wrong PDF",reports[[2L]]$.pdf_sha256)))
  entry<-function()list(current="Archived settings",decision="Check protocol",approval="Pending",
    page="Human Review Required",details=list())
  package<-list(open=list(protocol=entry(),registration=entry()))
  dashboard<-web_qc_review_items(list(item,pico),package,strrep("f",64L))
  binding<-list(project_id="p",manuscript_version_id="v",evidence_version_id="e",
    source_sha256=hash,docx_sha256=hash)
  context<-list(binding=binding,scope=web_c2_hash(binding),items=dashboard,
    dashboard_ids=vapply(dashboard,function(i)i$id,character(1)),
    reused=list(selection=list(source="fixture",approval="APPROVED",decision_version=list(version=32L)),
      outcomes=list(source="fixture",approval="APPROVED",decision_version=list(version=35L))))
  scope$web_qc_confirmation_context<-function(con,settings,actor,project_id,version_id,for_save=FALSE) {
    scope$web_c2_context(con,settings,actor,project_id,version_id)
    context
  }
  scope$web_c3_submission<-function(...)list(r40_integration=list(standalone_required=TRUE,R40_VALIDATION_COMPLETE=FALSE))
  for(name in c("web_request","web_qc_review_submit","web_qc_confirmation_view","web_qc_review_pdf",
    "web_qc_author_review_ready","web_c2_approve","web_qc_confirmation_apply")) {
    f<-get(name)
    environment(f)<-scope
    assign(name,f,scope)
  }
  invoke<-function(action,args,token=first,upload_root=NULL,csrf="fixture-csrf")scope$web_request(con,token,action,args,
    csrf=csrf,expected_csrf="fixture-csrf",settings=settings,upload_root=upload_root)
  list(con=con,settings=settings,context=context,invoke=invoke,second=second,document=doc,sha=hash,scope=scope,
    item=item,pico=pico,package=package)
}

rc1<-any(c("--rc1","--serve-rc1") %in% commandArgs(TRUE))
f<-review_fixture(rc1)
base<-list(project_id="p",version_id="v")
if(any(c("--serve","--serve-rc1") %in% commandArgs(TRUE))) {
  cat("Isolated review path:",f$settings$data_root,"\n")
  source("web/ui/final_qc.R",encoding="UTF-8")
  ui<-shiny::fluidPage(shiny::div(style="display:none",shiny::textInput("project",NULL,"p"),
    shiny::textInput("version",NULL,"v")),shiny::tabsetPanel(id="page",srma_qc_simple_ui()))
  app<-shiny::shinyApp(ui,function(input,output,session) {
    upload_root<-web_bind_upload_root(session,f$settings)
    request<-function(action,args)f$invoke(action,args,upload_root=upload_root)
    read_review<-function()request("qc_confirmation",base)
    review<-shiny::reactiveVal(read_review())
    notice<-shiny::reactiveVal("")
    r40<-function()list(manuscript_stage="REVIEW_REQUIRED",
      rule_matrix=rep(list(list(applicability="REQUIRED",result="NOT_ASSESSED")),18L),
      integration=list(SUBMISSION_READY=FALSE,R40_VALIDATION_COMPLETE=FALSE))
    srma_qc_review_attach(input,output,session,request,review,notice,read_review,r40,function()NULL)
  })
  shiny::runApp(app,host="127.0.0.1",port=as.integer(Sys.getenv("SRMA_QC_FIXTURE_PORT","8874")),launch.browser=FALSE)
} else if(rc1) {
  source("web/tests/qc_researcher_review_rc1.R",encoding="UTF-8")
} else {
  input<-function(id,...)utils::modifyList(c(base,list(item_id=id,mode="SUBMIT",expected_event="",
    expected_draft="",decision="CONFIRM",text="",reason="",comment="")),list(...))
  put<-function(args,...)f$invoke("qc_confirmation_save",args,...)
  read<-function(...)f$invoke("qc_confirmation",base,...)
  blocked<-function(expr,code=NULL) {
    err<-tryCatch({force(expr);NULL},error=identity)
    inherits(err,"srma_web_error") && (is.null(code) || identical(err$code,code))
  }
  id<-f$context$dashboard_ids[[3L]]
  protocol<-f$context$dashboard_ids[[1L]]
  stopifnot(length(read()$reused)==2L,blocked(put(input(protocol),csrf="wrong")),
    blocked(put(input(id,decision="MODIFY",reason="Rationale"))),
    blocked(put(input(id,decision="NOT_APPLICABLE",reason="Unsupported"))))
  draft<-put(input(id,mode="DRAFT",decision="MODIFY",text="A draft"))
  stopifnot(identical(draft$approval,"DRAFT"),length(read()$history)==0L,
    identical(read()$items[[3L]]$working_draft$id,draft$id),is.null(read(token=f$second)$items[[3L]]$working_draft))
  optimistic<-input(id,expected_draft=draft$id,decision="MODIFY",text="Revised",reason="Source distinction")
  result<-put(optimistic)
  stopifnot(identical(result$id,put(optimistic)$id),length(read()$history)==1L,
    identical(result$binding$manuscript_version_id,"v"),identical(result$actor,"local-researcher"),
    identical(result$review$approval,"SUBMITTED_FOR_REVIEW"),identical(result$review$input$text,"Revised"),
    blocked(put(input(id,decision="DEFER",reason="Other decision"),token=f$second),"STALE_UPSTREAM_VERSION"),
    blocked(put(input(id,version_id="archived")),"STALE_UPSTREAM_VERSION"))
  comment<-put(input(protocol,comment="I will supply the evidence"))
  stopifnot(identical(comment$revalidation,"CONFIRMED_FOR_REVIEW"),is.null(read()$items[[2L]]$latest),
    identical(web_query(f$con,"SELECT status FROM gates WHERE id='gate'")$status,"PENDING"),
    blocked(f$invoke("decide_gate",list(project_id="p",gate_id="gate",decision="APPROVED",rationale="Fixture attempt"))),
    blocked(f$invoke("manuscript_approve",c(base,list(confirmed=TRUE,rationale="No validation"))),"USER_ACTION_REQUIRED"))
  deferred<-put(input(id,expected_event=result$id,expected_draft=draft$id,decision="DEFER",reason="Need more evidence"))
  stopifnot(identical(deferred$revalidation,"WAITING_FOR_EVIDENCE"),
    identical(read()$items[[1L]]$latest$id,comment$id),
    identical(read()$items[[3L]]$latest$id,deferred$id),length(read()$history)==3L)
  upload<-data.frame(name="source.pdf",datapath=f$document,size=file.info(f$document)$size)
  draft_attachment<-put(c(input(f$context$dashboard_ids[[2L]],mode="DRAFT"),list(upload=upload)),
    upload_root=dirname(f$document))
  stopifnot(identical(draft_attachment$input$attachment$sha256,f$sha),length(read()$history)==3L,
    identical(f$invoke("qc_review_pdf",c(base,list(report="report",sha256=f$sha))),normalizePath(f$document,winslash="/")),
    blocked(f$invoke("qc_review_pdf",c(base,list(report="report",sha256=strrep("0",64L))))))
  study<-f$context$items[[4L]]
  correction<-put(input(study$id,decision="MODIFY",text="Study-specific change",reason="Source excerpt"))
  choice<-names(web_qc_bound_revision_choices(study))[[1L]]
  apply<-function(event)f$invoke("qc_confirmation_apply",c(base,list(item_id=study$id,choice_id=choice,expected_event=event)))
  stopifnot(blocked(apply(strrep("0",32L)),"STALE_UPSTREAM_VERSION"))
  f$scope$web_b2_context<-function(...)list(packet=list(stage="EXTRACTION",
    tables=list(Target_Outcome_Verification=list(list(.row_id="a",screening_id="report",.pdf_sha256=f$sha,
      study_id="Study_A",outcome_row_id="report-endpoint")))))
  f$scope$web_b2_edit<-function(con,settings,actor,project_id,version_id,table,row_id,values,
                               require_current,qc_confirmation) {
    stopifnot(identical(version_id,"e"),identical(row_id,"a"),isTRUE(require_current),
      identical(qc_confirmation$event_id,correction$id),identical(values$source_location,"PDF page 1"))
    list(project_id=project_id,version_id="revised-evidence")
  }
  applied<-apply(correction$id)
  stopifnot(identical(applied$version_id,"revised-evidence"),
    identical(applied$followup$outcome,"INDEPENDENT_VERIFICATION_REQUIRED"),
    identical(applied$followup$r40$state,"NOT_VERIFIED"))
  DBI::dbDisconnect(f$con)
  f<-review_fixture()
  shiny::testServer(function(input,output,session) {
    read_review<-function()f$invoke("qc_confirmation",base)
    review<-shiny::reactiveVal(read_review())
    notice<-shiny::reactiveVal("")
    checks<-shiny::reactiveVal(list(manuscript_stage="REVIEW_REQUIRED",
      rule_matrix=list(list(applicability="REQUIRED",result="NOT_ASSESSED")),
      integration=list(SUBMISSION_READY=FALSE,R40_VALIDATION_COMPLETE=FALSE)))
    srma_qc_review_attach(input,output,session,f$invoke,review,notice,read_review,checks,function()NULL)
  },{
    session$setInputs(project="p",version="v")
    id<-f$context$dashboard_ids[[1L]]
    binding<-function() {
      current<-review()$items[[1L]]
      web_c2_hash(list(base,id,current$latest$id,current$working_draft$id))
    }
    stopifnot(grepl("Researcher Review &amp; Approval",output$srma_qc_confirmation_ui$html,fixed=TRUE),
      grepl("reused",output$srma_qc_review_metrics$html,fixed=TRUE),
      !grepl("srma_qc_author_approve",output$srma_qc_review_author$html,fixed=TRUE))
    session$setInputs(srma_qc_review_binding=binding(),srma_qc_review_decision="MODIFY",
      srma_qc_review_text="Draft written in a Shiny session",srma_qc_review_save_draft=1L)
    stopifnot(grepl("Draft saved",output$srma_qc_confirmation_notice,fixed=TRUE),
      grepl("Draft written in a Shiny session",output$srma_qc_confirmation_ui$html,fixed=TRUE),
      length(review()$history)==0L)
    session$setInputs(srma_qc_review_binding=binding(),srma_qc_review_text="",
      srma_qc_review_preview=1L)
    stopifnot(grepl("Enter the change",output$srma_qc_confirmation_notice,fixed=TRUE))
    session$setInputs(srma_qc_review_text="Revised after draft",srma_qc_review_reason="Fixture reason",
      srma_qc_review_preview=2L)
    session$setInputs(srma_qc_review_send=1L)
    stopifnot(grepl("Review submitted",output$srma_qc_confirmation_notice,fixed=TRUE),
      identical(review()$items[[1L]]$latest$review$input$text,"Revised after draft"),
      grepl("Previous submission",output$srma_qc_confirmation_ui$html,fixed=TRUE),
      grepl("Blocked",output$srma_qc_review_metrics$html,fixed=TRUE))
  })
  DBI::dbDisconnect(f$con)

  f<-review_fixture()
  con<-f$con
  DBI::dbExecute(con,"INSERT INTO engine_releases VALUES('fixture-engine','commit','sha','{}','time')")
  DBI::dbExecute(con,"INSERT INTO project_versions VALUES('e','p',2,'sha','fixture','{}','time')")
  DBI::dbExecute(con,"INSERT INTO evidence_versions VALUES('e','p','v','READY',NULL,'local-researcher','time')")
  DBI::dbExecute(con,paste("INSERT INTO jobs (id,project_id,version_id,engine_id,operation,idempotency_key,state,message,progress,created_at,updated_at)",
    "VALUES ('word-job','p','v','fixture-engine','generate_manuscript_docx','fixture','COMPLETE','ready',100,'time','time')"))
  word<-file.path(f$settings$data_root,"frozen-word.docx")
  writeLines("Frozen fixture artifact",word)
  stored<-web_store(f$settings)$put(word,"abc123")
  web_exec(con,paste("INSERT INTO artifacts (id,project_id,version_id,job_id,logical_name,artifact_type,version,status,checksum,storage_locator,engine_id,approval_state,created_at)",
    "VALUES ('word','p','v','word-job','frozen-word.docx','manuscript',1,",
    "'AVAILABLE',?h,?k,'fixture-engine','UNREVIEWED','time')"),h=stored$checksum,k=stored$locator)
  x<-list(stage="REVIEW_REQUIRED",manuscript_id="m",evidence_version="e",source=list(route="QUANTITATIVE"),
    sections=list(),spec=list(),docx=list(artifact_id="word",job_id="word-job",docx_sha256=stored$checksum,
      content_sha256=web_c2_hash(list())))
  scope<-f$scope
  scope$web_c2_context<-function(...)list(packet=x)
  scope$web_c2_check<-function(...)list(status="PASS")
  scope$web_c2_current<-function(...)invisible(TRUE)
  scope$web_register_engine<-function(...)"fixture-engine"
  scope$web_copy_version<-function(con,settings,actor,project_id,version_id,root)
    dir.create(file.path(root,"config/generated"),recursive=TRUE)
  for(name in c("web_c2_save","web_c2_mutate")) {
    callback<-get(name)
    environment(callback)<-scope
    assign(name,callback,scope)
  }
  readiness<-c(TRUE,FALSE)
  scope$web_c3_submission<-function(...) {
    result<-readiness[[1L]]
    if(length(readiness)>1L)readiness<<-readiness[-1L]
    list(r40_integration=list(standalone_required=TRUE,R40_VALIDATION_COMPLETE=result))
  }
  importer_fails<-TRUE
  scope$web_import_project<-function(con,settings,actor,workspace_id,root,configuration_only,transaction) {
    DBI::dbExecute(con,"INSERT INTO project_versions VALUES('approved','p',3,'sha','fixture','{}','time')")
    if(importer_fails)web_error("SYSTEM_FAILED","Fixture import failed.")
    list(project_id="p",version_id="approved")
  }
  approve<-function()f$invoke("manuscript_approve",c(base,list(confirmed=TRUE,rationale="Fixture author approval")))
  assert_no_partial_approval<-function()stopifnot(
    identical(web_query(con,"SELECT status FROM gates WHERE id='gate'")$status,"PENDING"),
    !nrow(web_query(con,"SELECT id FROM project_versions WHERE id='approved'")),
    !nrow(web_query(con,"SELECT id FROM audit_events WHERE event_type='GATE_DECIDED'")))
  stopifnot(blocked(approve(),"STALE_UPSTREAM_VERSION"))
  assert_no_partial_approval()
  readiness<-TRUE
  stopifnot(blocked(approve(),"SYSTEM_FAILED"))
  assert_no_partial_approval()
  importer_fails<-FALSE
  stopifnot(identical(approve()$version_id,"approved"))
  gate<-web_query(con,"SELECT status,reviewer_id,decided_at FROM gates WHERE id='gate'")
  manuscript<-web_query(con,"SELECT parent_version_id,evidence_version_id,stage FROM manuscript_versions WHERE version_id='approved'")
  stopifnot(identical(gate$status,"APPROVED"),identical(gate$reviewer_id,"local-researcher"),
    nzchar(gate$decided_at),identical(manuscript$parent_version_id,"v"),identical(manuscript$evidence_version_id,"e"),
    identical(manuscript$stage,"APPROVED"),
    nrow(web_query(con,"SELECT id FROM audit_events WHERE event_type='GATE_DECIDED' AND object_id='gate'"))==1L)
  DBI::dbDisconnect(con)
  cat("Researcher review isolated Shiny, persistence, conflicts, author approval and rollback PASS\n")
}
