source("web/load.R")
source("web/qc/runtime.R",encoding="UTF-8")

root<-tempfile("qc-search-")
dir.create(root)
pdf<-function(name,study="study",type="Journal Article") {
  rel<-paste0(name,".pdf")
  writeLines(name,file.path(root,rel))
  list(screening_id=name,study_id=study,publication_type=type,pdf_status="Available",
    .pdf_relative=rel,.pdf_sha256=web_sha(file.path(root,rel)))
}
main<-pdf("main")
supp<-pdf("supp",type="Supplementary Material")
foreign<-pdf("other",study="other",type="Supplementary Material")
manifest<-setNames(lapply(list(main,supp,foreign),`[[`,".pdf_sha256"),
  vapply(list(main,supp,foreign),`[[`,character(1),".pdf_relative"))
packet<-list(tables=list(Author_Final_Review=list(main,supp,foreign)))
row<-list(.row_id="row",screening_id="main",study_id="study",.pdf_sha256=main$.pdf_sha256,
  outcome_name="reoperation",outcome_definition="repeat intervention",timepoint="12 months",
  intervention_events="4",intervention_total="20",comparator_events="9")
read_pages<-function(path) {
  switch(basename(path),
    "main.pdf"=c("Introduction without a match",
      "Table 2\nReoperation 4/20 at 12 months; 19 comparator events"),
    "supp.pdf"=c("Supplementary materials\nRepeat intervention at 12 months"),
    stop("Other-study report must never be opened"))
}
proof<-web_qc_primary_source(row,packet,list(root=root,manifest=manifest),read_pages=read_pages)
hit<-proof$matches[[1L]]
stopifnot(identical(proof$state,"PDF_CANDIDATES_REQUIRE_REVIEW"),
  identical(hit$page,2L),identical(hit$section,"TABLE"),
  identical(hit$counts$intervention,"PAIR_LOCATED_ARM_UNCONFIRMED"),
  identical(hit$comparison$comparator_events,"NOT_LOCATED"),
  identical(proof$supplements[[1L]]$matches[[1L]]$section,"SUPPLEMENT"),
  length(proof$supplements)==1L)

item<-list(id="item",family="primary",sources=list(proof))
choice<-names(web_qc_bound_revision_choices(item))[[1L]]
scope<-new.env(parent=environment(web_qc_confirmation_apply))
scope$web_qc_confirmation_context<-function(con,settings,actor,project_id,version_id,for_save=FALSE) {
  stopifnot(for_save,project_id=="project",version_id=="manuscript")
  list(items=list(item),binding=list(evidence_version_id="evidence"))
}
decision<-"PROPOSE_CORRECTION"
scope$web_qc_confirmation_log<-function(...)list(events=list(list(item_id="item",
  id="record",decision=decision,actor="reviewer")))
row$verification_status<-"Needs clarification"
scope$web_b2_context<-function(...)list(packet=list(stage="EXTRACTION",
  tables=list(Target_Outcome_Verification=list(row))))
writes<-0L
scope$web_b2_edit<-function(con,settings,actor,project_id,version_id,table,row_id,values,require_current=FALSE,
                            qc_confirmation=NULL) {
  stopifnot(actor=="reviewer",project_id=="project",version_id=="evidence",
    table=="Target_Outcome_Verification",row_id=="row",isTRUE(require_current),
    setequal(names(values),c("source_location","source_evidence","extraction_notes")),
    identical(values$source_location,"PDF page 2"),grepl("record",values$extraction_notes))
  writes<<-writes+1L
  list(version_id="new-draft")
}
apply<-web_qc_confirmation_apply
environment(apply)<-scope
run<-function(actor="reviewer",id=choice)tryCatch(
  apply(NULL,list(),actor,"project","manuscript","item",id),error=identity)
stopifnot(inherits(run(),"srma_web_error"),writes==0L)
decision<-"DEFER"
stopifnot(inherits(run(),"srma_web_error"),writes==0L)
decision<-"CONFIRM"
stopifnot(inherits(run(),"srma_web_error"),writes==0L)
decision<-"MODIFY"
stopifnot(inherits(run("other"),"srma_web_error"),
  inherits(run(id=strrep("0",64L)),"srma_web_error"),
  identical(run()$version_id,"new-draft"),writes==1L)
row$verification_status<-"Verified"
stopifnot(inherits(run(),"srma_web_error"),writes==1L)
cat("Bounded source search, supplementary scope, draft-only handoff and approval guards PASS\n")
