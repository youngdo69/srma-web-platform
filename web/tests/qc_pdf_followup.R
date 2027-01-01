source("web/load.R")
source("web/qc/runtime.R",encoding="UTF-8")

local({
  root<-tempfile("qc-pdf-followup-")
  dir.create(root)
  on.exit(unlink(root,recursive=TRUE),add=TRUE)
  pdf<-file.path(root,"registered source.pdf")
  grDevices::pdf(pdf,onefile=TRUE)
  graphics::plot.new()
  graphics::text(.2,.7,"Study methods")
  graphics::plot.new()
  graphics::plot.new()
  graphics::text(.15,.7,"Table 2",adj=0)
  graphics::text(.15,.6,"Repeat intervention 4/20 at 12 months",adj=0)
  grDevices::dev.off()

  pages<-web_qc_pdf_pages(pdf)
  stopifnot(identical(attr(pages,"pdf_status"),"TEXT_EXTRACTED"),length(pages)==3L,
    !nzchar(trimws(pages[[2L]])),grepl("4/20",web_qc_pdf_page(pdf,3L),fixed=TRUE),
    identical(attr(web_qc_pdf_page(pdf,2L),"pdf_status"),"NO_TEXT_LAYER_IN_RANGE"))
  sha<-web_sha(pdf)
  row<-list(.row_id="outcome",study_id="study",screening_id="paper",.pdf_sha256=sha,
    outcome_name="1. Mortality; Freedom from repeat intervention",
    timepoint="12 months",intervention_events="4",intervention_total="20")
  report<-list(study_id="study",screening_id="paper",.pdf_relative=basename(pdf),.pdf_sha256=sha)
  supplementary<-report
  supplementary$screening_id<-"supplement"
  supplementary$pdf_status<-"Available"
  supplementary$publication_type<-"Supplementary Material"
  packet<-list(tables=list(Author_Final_Review=list(report,supplementary)))
  version<-list(root=root,manifest=setNames(list(sha),basename(pdf)))
  proof<-web_qc_primary_source(row,packet,version)
  hit<-proof$matches[[1L]]
  stopifnot(identical(proof$sha256,sha),identical(hit$page,3L),identical(hit$section,"TABLE"),
    identical(hit$counts$intervention,"PAIR_LOCATED_ARM_UNCONFIRMED"),
    identical(hit$comparison$intervention_group,"NOT_EXTRACTED"),
    identical(hit$reported_timepoints,list("12 months")),
    identical(proof$supplements[[1L]]$matches[[1L]]$section,"SUPPLEMENT"))
  wrong<-version
  wrong$manifest[[basename(pdf)]]<-strrep("0",64L)
  stopifnot(identical(web_qc_primary_source(row,packet,wrong,
    read_pages=function(...)stop("Unverified bytes must never be read"))$reader_state,"REGISTRY_BINDING_INVALID"))
  report$.pdf_relative<-"../registered source.pdf"
  stopifnot(identical(web_qc_bound_pdf(report,version,sha)$state,"REGISTRY_BINDING_INVALID"))

  prior<-Sys.getenv("SRMA_PDFTOTEXT",unset=NA_character_)
  Sys.setenv(SRMA_PDFTOTEXT=file.path(root,"pdftotext"))
  stopifnot(identical(attr(web_qc_pdf_pages(pdf),"pdf_status"),"READER_UNAVAILABLE"))
  if(is.na(prior))Sys.unsetenv("SRMA_PDFTOTEXT") else Sys.setenv(SRMA_PDFTOTEXT=prior)

  con<-DBI::dbConnect(RSQLite::SQLite(),":memory:")
  on.exit(DBI::dbDisconnect(con),add=TRUE)
  commands<-c(
    "CREATE TABLE projects(id,title)",
    "CREATE TABLE project_versions(id,project_id,version)",
    "CREATE TABLE evidence_versions(version_id,project_id,parent_version_id,stage,source_job_id,actor_id,created_at)",
    "CREATE TABLE analysis_versions(version_id,project_id,evidence_version_id,stage,parent_version_id,source_job_id)",
    "CREATE TABLE manuscript_versions(version_id,project_id,evidence_version_id,stage,parent_version_id,source_job_id)",
    "CREATE TABLE nma_versions(version_id,project_id,nma_id,parent_version_id,evidence_version_id,stage,source_job_id,created_at)",
    "CREATE TABLE gates(id,project_id,workspace_id,version_id,gate_type,required_operation,status,created_at)",
    "CREATE TABLE jobs(id,version_id,project_id,operation,state,created_at)",
    "INSERT INTO projects VALUES('p','Fixture')",
    "INSERT INTO project_versions VALUES('old','p',1)",
    "INSERT INTO evidence_versions VALUES('old','p','prior','EXTRACTION',NULL,'u','1')",
    "INSERT INTO evidence_versions VALUES('ready','p','draft','READY',NULL,'reviewer','3')",
    "INSERT INTO evidence_versions VALUES('other','p','old','READY',NULL,'reviewer','4')",
    "INSERT INTO analysis_versions VALUES('plan','p','ready','PLAN',NULL,NULL),('foreign','q','ready','PLAN',NULL,NULL)",
    "INSERT INTO manuscript_versions VALUES('fresh','p','ready','APPROVED',NULL,NULL),('stale','p','other','APPROVED',NULL,NULL)",
    "INSERT INTO jobs VALUES('1','plan','p','run_meta_analysis','QUEUED','1'),('2','foreign','q','run_meta_analysis','COMPLETE','2'),('3','fresh','p','run_final_qc','COMPLETE','3'),('4','stale','p','run_final_qc','COMPLETE','4')")
  for(sql in commands)DBI::dbExecute(con,sql)
  context<-list(route="QUANTITATIVE",binding=list(project_id="p",evidence_version_id="old",
    manuscript_version_id="original"))
  event<-list(id="decision",actor="u",family="primary",decision="MODIFY",evidence=list(proof))
  item<-list(family="primary",sources=list(proof))
  choice_id<-names(web_qc_bound_revision_choices(item))[[1L]]
  item$id<-"item"
  event$item_id<-item$id
  event$text<-"Check whether the fraction refers to the intended cohort."
  row$verification_status<-"Needs clarification"
  draft_row<-NULL

  # Exercise the real edit contract while confining snapshot writes to a fixture.
  edit_scope<-new.env(parent=environment(web_b2_edit))
  edit_scope$web_b2_context<-function(...)list(packet=list(stage="EXTRACTION",
    editable=list(Target_Outcome_Verification=as.list(c("source_location","source_evidence","extraction_notes"))),
    tables=list(Target_Outcome_Verification=list(row))))
  edit_scope$web_b2_final_active_reports<-function(...)"paper"
  edit_scope$web_copy_version<-edit_scope$web_b2_invalidate<-function(...)invisible(NULL)
  edit_scope$web_b2_invalidate_packet<-identity
  edit_scope$web_b2_write<-function(root,x,...)draft_row<<-x$tables$Target_Outcome_Verification[[1L]]
  snapshot_scope<-new.env(parent=environment(web_b2_save_snapshot))
  snapshot_scope$web_authorize<-function(con,actor,project_id)list(id=project_id,workspace_id="w")
  snapshot_scope$web_c1_invalidate_audit<-snapshot_scope$web_audit<-function(...)invisible(NULL)
  snapshot_scope$web_import_project<-function(con,settings,actor,workspace_id,root,configuration_only,transaction,...) {
    DBI::dbExecute(con,"INSERT INTO project_versions VALUES('draft','p',2)")
    list(project_id="p",version_id="draft")
  }
  snapshot<-web_b2_save_snapshot
  environment(snapshot)<-snapshot_scope
  edit_scope$web_b2_save_snapshot<-snapshot
  edit<-web_b2_edit
  environment(edit)<-edit_scope
  apply_scope<-new.env(parent=environment(web_qc_confirmation_apply))
  apply_scope$web_qc_confirmation_context<-function(...)c(context,list(items=list(item)))
  apply_scope$web_qc_confirmation_log<-function(...)list(events=list(event))
  apply_scope$web_b2_context<-edit_scope$web_b2_context
  apply_scope$web_b2_edit<-edit
  apply<-web_qc_confirmation_apply
  environment(apply)<-apply_scope
  for(decision in c("CONFIRM","PROPOSE_CORRECTION","DEFER")) {
    event$decision<-decision
    stopifnot(inherits(tryCatch(apply(con,list(data_root=root),"u","p","original","item",choice_id),
      error=identity),"srma_web_error"),is.null(draft_row))
  }
  event$decision<-"MODIFY"
  result<-apply(con,list(data_root=root),"u","p","original","item",choice_id)
  retry<-tryCatch(apply(con,list(data_root=root),"u","p","original","item",choice_id),error=identity)
  stopifnot(identical(result$version_id,"draft"),identical(draft_row$source_location,"PDF page 3"),
    inherits(retry,"srma_web_error"),identical(retry$code,"USER_ACTION_REQUIRED"),
    identical(DBI::dbGetQuery(con,"SELECT parent_version_id FROM evidence_versions WHERE version_id='draft'")$parent_version_id,"old"),
    identical(DBI::dbGetQuery(con,"SELECT status FROM gates WHERE version_id='draft'")$status,"PENDING"),
    identical(row$intervention_events,draft_row$intervention_events),is.null(draft_row$.verified_by),
    identical(draft_row$verification_status,"Needs clarification"),
    grepl(event$text,draft_row$extraction_notes,fixed=TRUE),
    identical(result$followup$outcome,"INDEPENDENT_VERIFICATION_REQUIRED"),
    setequal(names(result$followup$outputs),c("tables","figures","manuscript")))
  track<-web_qc_confirmation_track
  track_scope<-new.env(parent=environment(track))
  track_scope$web_b2_context<-function(con,settings,actor,project_id,version_id) {
    stopifnot(identical(version_id,"draft"),identical(project_id,"p"))
    list(packet=list(tables=list(Target_Outcome_Verification=list(draft_row))))
  }
  environment(track)<-track_scope
  followed<-track(con,list(),"u",context,event)
  stopifnot(identical(followed$draft_version,"draft"),
    identical(followed$analysis$operation,"run_meta_analysis"),
    identical(followed$final_qc$operation,"run_final_qc"),
    identical(followed$r40$state,"NOT_VERIFIED"),
    setequal(followed$worker_jobs$version_id,c("plan","fresh")),
    setequal(followed$worker_jobs$validation_state,c("PENDING_EXECUTION","VALIDATION_PENDING")),
    inherits(tryCatch(web_c3_require_submission(list(blockers=list("canonical_r40"),
      finding_sha256=sha)),error=identity),"srma_web_error"))
  DBI::dbExecute(con,"UPDATE jobs SET state='COMPLETE' WHERE id='1'")
  DBI::dbExecute(con,"INSERT INTO analysis_versions VALUES('result','p','ready','RESULT','plan','1')")
  registered<-track(con,list(),"u",context,event)$worker_jobs
  stopifnot(identical(registered$validation_state[registered$version_id=="plan"],"REGISTERED_FOR_HUMAN_REVIEW"),
    identical(registered$approval_state[registered$version_id=="plan"],"PENDING"))
  DBI::dbExecute(con,"INSERT INTO analysis_versions VALUES('reviewed','p','ready','APPROVED','result','1')")
  accepted<-track(con,list(),"u",context,event)$worker_jobs
  stopifnot(identical(accepted$approval_state[accepted$version_id=="plan"],"APPROVED"),
    identical(accepted$approval_state[accepted$version_id=="fresh"],"PENDING"))
  cat("Real PDF pages, arm ambiguity, canonical draft, scoped Worker status and release guard PASS\n")
})
