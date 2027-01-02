# Evidence page follow-ups from the Linde pilot: stage-specific heading of the
# record review section, distinct record labels, no dead-end focused
# verification step, and automatic saving of a step started on this page.
source("web/load.R");source("web/ui/app.R")
h<-web_b2_ui_review_heading
stopifnot(grepl("Full-text review",h("FULLTEXT")$title),grepl("Risk of bias",h("ROB")$title),
  grepl("Human Numeric Verification",h("EXTRACTION")$title),!grepl("Step 5",h("FULLTEXT")$title),
  nzchar(h(NULL)$title),nzchar(h(NA)$hint))
cat("PASS: the record review section is named after the current stage\n")
row<-function(...)list(.row_id=web_id(),screening_id="S1",outcome_name="Response",...)
labs<-web_b2_ui_row_labels(list(
  row(timepoint="Week 8",intervention_events="76",intervention_total="106",comparator_events="29",comparator_total="47",.actor="a",.verified_by="b"),
  row(timepoint="Week 8",intervention_events="70",intervention_total="110",comparator_events="29",comparator_total="47",.actor="a"),
  row(),row(),
  list(.row_id=web_id(),screening_id="S2",study_id="Alpha 2001",title="A trial"),list(.row_id=web_id())))
stopifnot(!anyDuplicated(labs),grepl("76/106 vs 29/47 \\| verified",labs[1]),grepl("70/110 vs 29/47 \\| entered",labs[2]),
  grepl("needs entry$",labs[3]),grepl("needs entry #2$",labs[4]),identical(labs[5],"S2 (Alpha 2001) A trial"),identical(labs[6],"Record"))
cat("PASS: outcome rows of one report have distinct labels\n")
# Synthetic server answers; the page logic under test is real.
state<-new.env();state$job<-"RUNNING";state$accepted<-character();state$ops<-NULL
jobs<-function()data.frame(id="job-1",version_id="v1",operation="register_fulltext",state=state$job,
  created_at="2026-12-20",message="",progress=0L,stringsAsFactors=FALSE)
pk<-list(stage="EXTRACTION",tables=list(),history=list())
fake<-function(action,args=list())switch(action,
  view=list(jobs=jobs(),versions=data.frame(id=c("v1","v2"),label=c("Version 1","Version 2")),gates=data.frame()),
  evidence_view=if(identical(args$version_id,"v2"))utils::modifyList(pk,list(stage="FULLTEXT")) else pk,
  submit="job-1",
  evidence_accept={state$accepted<-c(state$accepted,args$job_id);list(project_id="p",version_id="v2")},
  NULL)
shiny::testServer(function(input,output,session){
 notice<-shiny::reactiveVal("");refresh<-shiny::reactiveVal(0L)
 safe<-function(expr)tryCatch(expr,error=function(e){notice(conditionMessage(e));NULL})
 web_b2_server(input,output,session,fake,safe,notice,refresh);output$notice<-shiny::renderText(notice())
},{
 session$setInputs(project="p",version="v1");session$flushReact()
 session$setInputs(evidence_refresh=1);session$flushReact()
 stopifnot(grepl("Check the numbers against the papers",output$evidence_review_title))
 session$setInputs(evidence_operation="register_fulltext",evidence_run=1);session$flushReact()
 stopifnot(grepl("saved as a new version automatically",output$notice),!length(state$accepted))
 state$job<-"COMPLETE";session$elapse(2100);session$flushReact()
 stopifnot(identical(state$accepted,"job-1"))
 session$setInputs(version="v2");session$flushReact()
 stopifnot(grepl("saved as a new version and loaded",output$notice),grepl("Full-text review",output$evidence_review_title))
 session$elapse(2100);session$flushReact();stopifnot(identical(state$accepted,"job-1"))   # saved once only
})
cat("PASS: a step started on the page is saved once, automatically, and the new version is loaded\n")
