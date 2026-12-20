# Full text: one Human action records every report without a PDF and without
# a Human decision as "Not retrieved" (PRISMA 2020: sought, not obtained).
source("web/load.R");source("web/tests/fixture.R")
reject<-function(expr){e<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(e,"error"));invisible(e)}
s<-web_settings(data_root=tempfile("ft-nr-"));con<-web_db(s);web_migrate(con,s);web_local_identity(con)
actor<-"local-researcher";f<-web_fixture(tempfile("ft-nr-source-"),"ft-nr-synthetic")
v<-web_import_project(con,s,actor,"local-workspace",f)
# Only a synthetic full-text packet is supplied; persistence and the Human action stay real.
seed<-function(rows,stage="FULLTEXT"){
 r<-tempfile("seed-",s$data_root);dir.create(r);web_copy_version(con,s,actor,v$project_id,v$version_id,r)
 x<-list(stage=stage,tables=list(Author_Final_Review=rows),history=list());web_b2_write(r,x)
 out<-web_b2_save_snapshot(con,s,actor,v$project_id,v$version_id,r,stage);unlink(r,recursive=TRUE);out}
rep_row<-function(id,...)utils::modifyList(list(.row_id=web_id(),screening_id=id,title=paste("Synthetic",id),author_final_decision="",
  author_final_exclusion_reason="",author_notes="",study_id="",retrieval_status="Missing",pdf_status="Missing"),list(...))
rows<-list(rep_row("S1",.pdf_sha256="abc",retrieval_status="Available"),rep_row("S2"),rep_row("S3"),
  rep_row("S4",.actor="local-researcher",author_final_decision="Exclude",author_notes="Earlier Human decision"))
v<-seed(rows)
ctx<-function()web_b2_context(con,s,actor,v$project_id,v$version_id)$packet
x<-ctx();stopifnot(length(web_b2_not_retrieved_candidates(x))==2L)
bulk<-function(reason)web_b2_edit(con,s,actor,v$project_id,v$version_id,"__FULLTEXT_NOT_RETRIEVED__","__ALL_WITHOUT_PDF__",list(reason=reason))
reject(bulk("  "))
v<-bulk("Synthetic: full text could not be obtained")
r<-ctx()$tables$Author_Final_Review
st<-vapply(r,function(a)as.character(a$retrieval_status %||b2% ""),character(1))
stopifnot(identical(st,c("Available","Not retrieved","Not retrieved","Missing")),is.null(r[[1]]$.actor),
  identical(r[[4]]$author_notes,"Earlier Human decision"),
  all(vapply(r[2:3],function(a)identical(a$.actor,actor)&&identical(a$author_notes,"Synthetic: full text could not be obtained")&&
    identical(a$author_final_decision,"")&&is.null(a$.pdf_sha256),logical(1))),
  length(web_b2_not_retrieved_candidates(ctx()))==0L,
  identical(tail(ctx()$history,1)[[1]]$event,"HUMAN_BULK_NOT_RETRIEVED"))
cat("PASS: reports without a PDF or decision are marked Not retrieved in one step; others are unchanged\n")
reject(bulk("again"))                     # nothing left to mark
v<-seed(list(rep_row("S5")),stage="EXTRACTION");reject(bulk("Wrong stage"))
cat("PASS: refused with no reason, with nothing left to mark, and outside full-text review\n")
