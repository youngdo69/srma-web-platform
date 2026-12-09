# Run with qc_researcher_review.R --rc1 to reuse its isolated database and HTTP service.
study_cards<-Filter(function(i)!is.null(i$study_binding),f$context$items)
a<-study_cards[[1L]]
b<-study_cards[[2L]]
stopifnot(identical(a$study_binding$study_id,"Study_A"),
  identical(a$study_binding$outcomes[[1L]]$outcome_id,"report-endpoint"),
  identical(b$study_binding$study_id,"Study_B"),
  identical(b$study_binding$outcomes[[1L]]$outcome_id,"other-endpoint"),
  identical(a$review_notes[[1L]]$excerpt,"First study comparator"),length(a$review_notes)==1L,
  identical(b$review_notes[[1L]]$excerpt,"Second study comparator"),length(b$review_notes)==1L)

put<-function(item,decision="CONFIRM",text="",reason="",expected_event="",token=NULL,version="v") {
  args<-list(project_id="p",version_id=version,item_id=item$id,mode="SUBMIT",decision=decision,
    expected_event=expected_event,expected_draft="",text=text,reason=reason,comment="")
  if(is.null(token))f$invoke("qc_confirmation_save",args) else f$invoke("qc_confirmation_save",args,token=token)
}
rejected<-function(expr,code)identical(tryCatch({force(expr);NULL},srma_web_error=function(e)e$code),code)
read<-function()f$invoke("qc_confirmation",base)
log<-function()web_qc_confirmation_log(f$settings,f$context)
db_state<-function()lapply(c("project_versions","gates","audit_events"),DBI::dbReadTable,conn=f$con)
before<-db_state()
approval<-put(a)
same<-put(a)
stopifnot(identical(approval$id,same$id),length(log()$events)==1L,
  identical(approval$review$approval,"SUBMITTED_FOR_REVIEW"),
  identical(approval$study_binding,a$study_binding),identical(approval$evidence,a$sources),
  identical(approval$evidence_sha256,web_c2_hash(a$sources)),
  rejected(put(a,"MODIFY","Stale revision","Old screen",token=f$second),"STALE_UPSTREAM_VERSION"),
  rejected(put(b,version="archived"),"STALE_UPSTREAM_VERSION"))
revision<-put(a,"MODIFY","Revised extraction","Exact PDF excerpt",approval$id)
deferral<-put(b,"DEFER",reason="Needs clinical interpretation")
stopifnot(identical(revision$review$before,approval$review$input),
  identical(revision$review$input$text,"Revised extraction"),
  identical(revision$review$prior_event,approval$id),
  identical(deferral$study_binding,b$study_binding),
  identical(deferral$revalidation,"WAITING_FOR_EVIDENCE"),identical(db_state(),before))

# Rebuild the server context with a cross-study report reference. A browser
# cannot submit approval or apply a revision using either the old or new card.
old_context<-f$context
bad<-f$item
bad$sources[[1L]]$scope_verified<-FALSE
bad$sources[[1L]]$report<-b$sources[[1L]]$report
items<-web_qc_review_items(list(bad,f$pico),f$package,strrep("f",64L))
invalid<-Filter(function(i)identical(i$study_binding$study_id,"Study_A"),items)[[1L]]
modified<-old_context
modified$items<-items
modified$dashboard_ids<-vapply(items,`[[`,character(1),"id")
f$scope$web_qc_confirmation_context<-function(...)modified
stopifnot(!invalid$source_ready,length(invalid$sources)==0L,length(invalid$review_notes)==0L,
  rejected(put(a),"STALE_UPSTREAM_VERSION"),rejected(put(invalid),"SOURCE_BINDING_UNVERIFIED"),
  rejected(put(invalid,"MODIFY","Change","Wrong source"),"SOURCE_BINDING_UNVERIFIED"),
  length(log()$events)==3L,identical(db_state(),before))
f$scope$web_qc_confirmation_context<-function(...)old_context

# Check actual append-only records, including checksum, reviewer, exact source
# and version. Opinion submission must leave SQL approval and its audit intact.
events<-log()$events
stopifnot(length(list.files(log()$dir,pattern="[.]json$"))==3L,length(read()$history)==3L,
  all(vapply(events,function(e)identical(e$binding,old_context$binding) &&
    identical(e$evidence_sha256,web_c2_hash(e$evidence)) && identical(e$actor,"local-researcher"),logical(1))),
  identical(db_state(),before),identical(read()$reused$selection$decision_version$version,32L),
  identical(read()$reused$outcomes$decision_version$version,35L))
for(card in study_cards) {
  s<-card$sources[[1L]]
  href<-function(hash)f$invoke("qc_review_pdf",c(base,list(report=s$report,sha256=hash)))
  stopifnot(identical(web_sha(href(s$sha256)),s$sha256),
    inherits(tryCatch(href(strrep("0",64L)),error=identity),"srma_web_error"))
}

shiny::testServer(function(input,output,session) {
  read_review<-function()f$invoke("qc_confirmation",base)
  srma_qc_review_attach(input,output,session,f$invoke,shiny::reactiveVal(read_review()),shiny::reactiveVal(""),
    read_review,function()list(),function()NULL)
},{
  session$setInputs(project="p",version="v",srma_qc_review_select=a$id)
  check_card<-function(include,exclude) {
    html<-output$srma_qc_confirmation_ui$html
    stopifnot(grepl(include,html,fixed=TRUE),!grepl(exclude,html,fixed=TRUE),
      grepl("Version 32",html,fixed=TRUE),grepl("Version 35",html,fixed=TRUE))
  }
  check_card("First study comparator","Second study comparator")
  session$setInputs(srma_qc_review_select=b$id)
  check_card("Second study comparator","First study comparator")
  session$setInputs(srma_qc_review_select=a$id)
  check_card("First study comparator","Second study comparator")
})
DBI::dbDisconnect(f$con)
cat("P5-UX RC1 scoped cards, decisions, PDF authorization, persistence and stale conflicts PASS\n")
