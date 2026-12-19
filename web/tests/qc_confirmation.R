source("web/load.R")
source("web/qc/runtime.R",encoding="UTF-8")

# A controlled page-reader fixture exercises source scope and literal checks.
root<-tempfile("qc-confirmation-")
dir.create(root)
path<-file.path(root,"source.pdf")
writeLines("Registered PDF fixture bytes",path)
sha<-web_sha(path)
version<-list(root=root,manifest=list("source.pdf"=sha))
packet<-list(tables=list(Author_Final_Review=list(list(screening_id="report",
  .pdf_relative="source.pdf",.pdf_sha256=sha))))
row<-list(screening_id="report",.pdf_sha256=sha,source_location="p. 2",
  timepoint="12 months",outcome_definition="repeat intervention",intervention_events="9",
  comparator_events="4",intervention_total="20")
read_page<-function(path,page) {
  stopifnot(identical(page,2L))
  "repeat intervention at 12 months. 19 events. 4 events. 20 participants."
}
proof<-web_qc_primary_source(row,packet,version,read_page)
stopifnot(identical(proof$comparison$intervention_events,"NOT_LOCATED"),
  identical(proof$comparison$comparator_events,"LOCATED_REVIEW_REQUIRED"),
  identical(proof$comparison$intervention_total,"LOCATED_REVIEW_REQUIRED"),
  identical(proof$comparison$outcome_definition,"LOCATED_REVIEW_REQUIRED"),
  identical(proof$comparison$timepoint,"LOCATED_REVIEW_REQUIRED"))
row$source_location<-"p. 2 and p. 3"
stopifnot(identical(web_qc_primary_source(row,packet,version,read_page)$state,"PDF_BOUND_LOCATION_PENDING"))
row$.pdf_sha256<-strrep("0",64L)
stopifnot(identical(web_qc_primary_source(row,packet,version,read_page)$state,"PDF_NOT_BOUND"))

# Reuse the production append/read code with isolated decisions and no DB writes.
settings<-list(data_root=root)
binding<-list(project_id="project-a",manuscript_version_id="version-a",evidence_version_id="evidence-a")
item<-list(id=web_c2_hash(list(binding,proof)),family="primary",proposal="Review the bound page",
  sources=list(proof),impact=list("evidence","manuscript"))
ctx<-list(binding=binding,scope=web_c2_hash(binding),items=list(item))
isolated<-new.env(parent=environment(web_qc_confirmation_save))
isolated$web_qc_confirmation_context<-function(con,settings,actor,project_id,version_id,for_save=FALSE) {
  if(identical(project_id,"project-a") && identical(version_id,"version-a"))ctx else
    list(items=list())
}
save<-web_qc_confirmation_save
environment(save)<-isolated
rejected<-function(expr)inherits(tryCatch(force(expr),error=identity),"srma_web_error")
stopifnot(rejected(save(NULL,settings,"reviewer","other", "version-a",item$id,"CONFIRM")),
  rejected(save(NULL,settings,"reviewer","project-a","other",item$id,"CONFIRM")),
  rejected(save(NULL,settings,"reviewer","project-a","version-a",item$id,"MODIFY")))
go<-function(decision,text="")save(NULL,settings,"reviewer","project-a","version-a",item$id,decision,text)
events<-list(go("DEFER"),go("PROPOSE_CORRECTION"),go("MODIFY","Revised independently"),go("CONFIRM"))
log<-web_qc_confirmation_log(settings,ctx)$events
stopifnot(length(log)==4L,setequal(vapply(events,`[[`,character(1),"id"),vapply(log,`[[`,character(1),"id")),
  identical(events[[2L]]$text,item$proposal),
  identical(events[[4L]]$actor,"reviewer"),
  identical(web_c2_hash(events[[4L]]$evidence),events[[4L]]$evidence_sha256),
  identical(events[[4L]]$revalidation,"CONFIRMED_FOR_REVIEW"))
cat("Primary PDF comparison, source mismatch, four dispositions and immutable scoped history PASS\n")
