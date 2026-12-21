source("web/load.R")
# Researcher final approval (Final QC step 2) over the C3 service: the state
# machine and the one-step approval, with the C3 primitives replaced by an
# in-memory fake. The real C3 flow is covered by c3_reconciliation.R.
fake<-new.env()
reset<-function(status="PENDING",job="COMPLETE",machine=TRUE,current=TRUE) {
  fake$leaf<-"q1";fake$status<-status;fake$job<-job;fake$machine<-machine;fake$current<-current
  fake$resolutions<-list();fake$calls<-character();fake$review<-NULL
}
findings<-list(list(id="h1",mode="HUMAN",affected="C02",message="Eligibility wording."),
  list(id="h2",mode="HUMAN",affected="Revised manuscript",message="Review the Word layout."),
  list(id="m1",mode="MACHINE",affected="Table 2",message="Number differs from the analysis."))
web_authorize<-function(...)invisible(TRUE)
web_c3_final_leaf<-function(con,project_id,version_id)fake$leaf
web_c3_view<-function(con,settings,actor,project_id,qc_id) {
  stopifnot(identical(qc_id,fake$leaf))
  f<-if(fake$machine)findings[1:2] else findings
  list(status=fake$status,effective_status=fake$job,eligibility=list(CURRENT=fake$current),
    result=if(!identical(fake$status,"PENDING"))list(machine_pass=fake$machine,findings=f),
    resolutions=fake$resolutions,review=fake$review)
}
web_c3_accept<-function(...){fake$calls<-c(fake$calls,"accept");fake$status<-"USER_ACTION_REQUIRED";fake$leaf<-"q2"}
web_c3_resolve<-function(con,settings,actor,project_id,qc_id,finding_id,decision,rationale) {
  stopifnot(identical(qc_id,fake$leaf),decision=="CONFIRMED",nzchar(rationale))
  fake$calls<-c(fake$calls,paste0("resolve:",finding_id))
  fake$resolutions[[finding_id]]<-list(decision=decision);fake$leaf<-paste0(fake$leaf,"r")
}
web_c3_approve<-function(con,settings,actor,project_id,qc_id,confirmed,rationale) {
  stopifnot(identical(qc_id,fake$leaf),isTRUE(confirmed))
  fake$calls<-c(fake$calls,"approve");fake$status<-"PASSED";fake$review<-list(actor=actor,at="t",rationale=rationale)
}
st<-function()web_c3_final_state(NULL,list(),"pm","p","v")
ok<-function(qc="q1",confirmed=TRUE,why="Checked.")web_c3_final_approve(NULL,list(),"pm","p","v",qc,confirmed,why)
fails<-function(expr)inherits(tryCatch(expr,error=identity),"error")

reset();fake$leaf<-NULL
stopifnot(identical(st()$state,"NOT_STARTED"))
reset(current=FALSE);stopifnot(identical(st()$state,"NOT_STARTED"),isTRUE(st()$outdated))
reset(job="RUNNING");stopifnot(identical(st()$state,"RUNNING"))
reset(job="FAILED");stopifnot(identical(st()$state,"FAILED"))
reset();stopifnot(identical(st()$state,"READY"))
# A result that was not loaded (its items not shown) cannot be approved.
stopifnot(fails(ok()),!length(fake$calls))
cat("PASS: final check states (not started, outdated, running, failed, ready)\n")

reset(status="FAILED",machine=FALSE)
s<-st();stopifnot(identical(s$state,"FAILED"),length(s$problems)==1L,grepl("Table 2",s$problems[[1]]))
stopifnot(fails(ok()))
cat("PASS: deterministic problems are listed and block approval\n")

reset(status="USER_ACTION_REQUIRED")
s<-st();stopifnot(identical(s$state,"REVIEW"),length(s$items)==2L,!any(vapply(s$items,`[[`,logical(1),"resolved")))
stopifnot(fails(ok(confirmed=FALSE)),fails(ok(why="  ")),fails(ok(qc="stale")),!length(fake$calls))
done<-ok()
stopifnot(identical(done$state,"APPROVED"),identical(fake$calls,c("resolve:h1","resolve:h2","approve")),
  identical(done$review$rationale,"Checked."))
cat("PASS: one approval confirms each listed item and approves the final check\n")

# The request layer accepts only the named fields; the state read needs no CSRF token.
src<-paste(readLines("web/R/identity.R",warn=FALSE),collapse="\n")
stopifnot(grepl('qc_final_approve=c("project_id","version_id","qc_id","confirmed","rationale")',src,fixed=TRUE),
  grepl('"dossier_status","qc_final_state")',src,fixed=TRUE))
ui<-paste(readLines("web/qc/runtime.R",warn=FALSE),collapse="\n")
stopifnot(grepl('uiOutput("srma_qc_final")',ui,fixed=TRUE),grepl('request("qc_final_approve"',ui,fixed=TRUE))
cat("PASS: researcher final approval is wired into Final QC step 2\n")
