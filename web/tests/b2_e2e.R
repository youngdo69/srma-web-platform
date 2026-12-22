# Explicit synthetic content; real canonical transforms, worker, storage and Human actions.
source("web/load.R");source("web/tests/fixture.R")
reject<-function(expr){e<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(e,"error"));invisible(e)}
s<-web_settings(data_root=tempfile("b2-e2e-"));s$timeout<-60L;con<-web_db(s);web_migrate(con,s);web_local_identity(con)
for(u in c("second","adjudicator")){web_exec(con,"INSERT INTO app_users VALUES(?u,?u)",u=u);web_exec(con,"INSERT INTO workspace_members VALUES('local-workspace',?u)",u=u)}
actor<-"local-researcher";f<-web_fixture(tempfile("b2-source-"),"b2-synthetic")
cfg<-yaml::read_yaml(file.path(f,"config/project_config.yml"));cfg$search$databases<-list(central=TRUE);cfg$research_question$outcomes<-list(primary=list("Synthetic endpoint"),secondary=list());yaml::write_yaml(cfg,file.path(f,"config/project_config.yml"))
file.copy(file.path(f,"search_strategies/pubmed_search.txt"),file.path(f,"search_strategies/central_search.txt"))
v<-web_import_project(con,s,actor,"local-workspace",f)
upload_root<-tempfile();dir.create(upload_root);ris<-file.path(upload_root,"export.ris")
writeLines(unlist(lapply(c("Alpha","Alpha","Beta","Gamma"),function(t)c("TY  - JOUR",paste0("TI  - Synthetic ",t),"AU  - Example, A","PY  - 2024","AB  - Explicitly synthetic eligibility fixture","ER  - ",""))),ris)
v<-web_upload_database(con,s,actor,v$project_id,v$version_id,"central",data.frame(name="export.ris",datapath=ris,size=file.info(ris)$size),upload_root)
# Existing labeled B1 test seam only: development R/SQLite preflight, no canonical-runtime PASS.
# Jobs still run in the configured scientific R and library, as in the app (the
# app library lacks packages the canonical B2 units need); only the runtime
# probe is skipped.
original_science<-web_science_settings
web_science_settings<-function(settings,verify=TRUE)
 if(nzchar(Sys.getenv("SRMA_SCIENTIFIC_RSCRIPT")))original_science(settings,verify=FALSE) else settings
j<-web_submit(con,s,actor,v$project_id,v$version_id,"validate_database_inputs");web_worker_once(con,s)
stopifnot(web_query(con,"SELECT state FROM jobs WHERE id=?j",j=j)$state=="COMPLETE")
v<-web_b2_start(con,s,actor,v$project_id,v$version_id)
checkpoints<-list(INPUT=v)
context<-function()web_b2_context(con,s,actor,v$project_id,v$version_id)$packet
step<-function(op){
 g<-web_query(con,"SELECT id FROM gates WHERE project_id=?p AND version_id=?v AND required_operation=?o AND status='PENDING'",p=v$project_id,v=v$version_id,o=op)
 if(nrow(g))web_decide_gate(con,actor,v$project_id,g$id,"APPROVED","Explicit synthetic human test confirmation")
 j<-web_submit(con,s,actor,v$project_id,v$version_id,op);web_worker_once(con,s)
 x<-web_query(con,"SELECT * FROM jobs WHERE id=?j",j=j)
 if(x$state!="COMPLETE"){print(web_parse(x$result_json));stop(paste("STEP FAILED",op))}
 v<<-web_b2_accept(con,s,actor,v$project_id,v$version_id,j);checkpoints[[context()$stage]]<<-v;cat("PASS:",op,context()$stage,"\n")
}
edit<-function(table,i,values,who=actor){x<-context();v<<-web_b2_edit(con,s,who,v$project_id,v$version_id,table,x$tables[[table]][[i]]$.row_id,values)}
step("prepare_screening");x<-context();stopifnot(length(x$tables$Reviewer_1)==3L)
# Title/abstract screening now takes AI Reviewer 1 from a saved, authenticated
# recommend_screening job and Human Reviewer 2 from the selective Excel import;
# on-page reviewer edits are refused. Tests have no provider seam for that AI
# job, so the later B2 stages are covered by the web-UI pilots, not here.
e<-reject(edit("Reviewer_1",1L,list(decision="Include",notes="Human screening",exclusion_reason="")))
stopifnot(grepl("on-page edits are disabled",conditionMessage(e)))
e<-reject(step("finalize_screening"))
last<-web_query(con,"SELECT result_json FROM jobs WHERE operation='finalize_screening' ORDER BY created_at DESC LIMIT 1")$result_json
stopifnot(length(last)==1L,grepl("AI Reviewer 1 is not authenticated",last,fixed=TRUE))
cat("PASS: B2 canonical screening preparation in the scientific runtime; on-page reviewer edits refused; no provider run\n")
web_science_settings<-original_science
DBI::dbDisconnect(con)
