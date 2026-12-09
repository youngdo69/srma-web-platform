source("web/load.R")
source("web/qc/runtime.R",encoding="UTF-8")

local({
  x<-list(evidence_version="evidence",source=list(route="NARRATIVE",project_version="evidence"))
  config<-list(review_type="diagnostic",analysis=list(synthesis_method="NMA"))
  link<-list(stage="VERIFIED_SOURCE",approval="APPROVED")
  links<-list(protocol=link,references=link,rob=link,prisma=link)
  adapt<-function(protocol_approved) {
    x$source_sha256<-web_c2_hash(x$source)
    srma_qc_adaptive_context(x,NULL,config,list(),TRUE,protocol_approved,TRUE,links,
      FALSE,TRUE,character(),list(),NULL)
  }
  draft<-adapt(FALSE)
  stopifnot(identical(unlist(draft$profiles,use.names=FALSE),c("CORE","NARRATIVE_SWIM")),
    identical(draft$reporting$SWiM$status,"NOT_ASSESSED"),
    !"ADAPTIVE_METHOD_VALIDATOR_UNAVAILABLE" %in% unlist(draft$blockers))
  approved<-adapt(TRUE)
  nma<-Filter(function(a)identical(a$method,"NMA"),approved$methods)
  stopifnot(length(nma)==1L,identical(nma[[1L]]$execution,"APPROVED_PLAN"),
    identical(nma[[1L]]$validation$status,"NOT_ASSESSED"),
    "ADAPTIVE_METHOD_VALIDATOR_UNAVAILABLE" %in% unlist(approved$blockers))

  config<-list()
  x$source$protocol<-list(r40_required=TRUE)
  x$source_sha256<-web_c2_hash(x$source)
  q<-list(status="PASS",checks=list(),ai=list(checks=list(srma_qc_issue("C01","PASS","Bound source"))))
  snapshot<-list(links=links,meta=list(narrative_final=TRUE),adaptive=adapt(FALSE))
  draft_gate<-unlist(srma_qc_submission_evaluate(x,q,snapshot)$blockers)
  stopifnot(identical(snapshot$adaptive$r40$status,"NOT_ASSESSED"),
    "R40_PROTOCOL_APPROVAL_PENDING" %in% draft_gate,
    !"R40_REQUIRED_RESULT_PENDING" %in% draft_gate)
  snapshot$adaptive<-adapt(TRUE)
  approved_gate<-unlist(srma_qc_submission_evaluate(x,q,snapshot)$blockers)
  stopifnot(isTRUE(snapshot$adaptive$r40_required),
    "R40_REQUIRED_RESULT_PENDING" %in% approved_gate,
    !"R40_PROTOCOL_APPROVAL_PENDING" %in% approved_gate)
  cat("Unapproved configuration cannot select requirements; approved unsupported QC and missing R/40 still block submission PASS\n")
})
