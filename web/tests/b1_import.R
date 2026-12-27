source("web/load.R")
source("web/tests/fixture.R")
reject <- function(expr) {e <- tryCatch({force(expr); NULL}, error = identity); stopifnot(inherits(e,"error")); invisible(e)}
settings <- web_settings(data_root=tempfile("b1-import-"));con<-web_db(settings);web_migrate(con,settings);web_local_identity(con)
f<-web_fixture(tempfile("source-"));cfg<-yaml::read_yaml(file.path(f,"config/project_config.yml"))
cfg$search$databases<-list(embase=TRUE,central=TRUE)
yaml::write_yaml(cfg,file.path(f,"config/project_config.yml"))
file.copy(file.path(f,"search_strategies/pubmed_search.txt"),file.path(f,"search_strategies/embase_search.txt"))
file.copy(file.path(f,"search_strategies/pubmed_search.txt"),file.path(f,"search_strategies/central_search.txt"))
v<-web_import_project(con,settings,"local-researcher","local-workspace",f)
info<-web_database_info(con,settings,"local-researcher",v$project_id,v$version_id)
stopifnot(length(info)==2L,all(vapply(info,function(x)x$mode=="guided_manual",logical(1))),!any(vapply(info,function(x)!is.null(x$target),logical(1))))
cat("PASS: actual canonical database registry and saved strategy display\n")
upload_root<-tempfile("session-upload-");dir.create(upload_root)
path<-file.path(upload_root,"export.ris");writeLines(c("TY  - JOUR","TI  - Synthetic parser test, no real study","ER  - "),path)
upload<-data.frame(name="export.ris",size=file.info(path)$size,datapath=path)
upload_call<-function(u=upload,pid=v$project_id,vid=v$version_id,actor="local-researcher",limit=20*1024^2) web_upload_database(con,settings,actor,pid,vid,"embase",u,upload_root,max_bytes=limit)
v2<-upload_call();stopifnot(v2$version_id!=v$version_id)
x<-web_version_root(con,settings,"local-researcher",v2$project_id,v2$version_id)
stopifnot(any(unlist(x$manifest)==web_sha(path)),nrow(web_view(con,"local-researcher",v$project_id)$gates)==4L)
cat("PASS: immutable export version, checksum, project binding, audit and new gates\n")
bad<-upload;bad$name<-"../export.ris";reject(upload_call(bad))
bad$name<-"export.exe";reject(upload_call(bad))
bad<-upload;bad$datapath<-file.path(f,"config/project_config.yml");reject(upload_call(bad))
link<-file.path(upload_root,"link.ris");file.symlink(path,link);bad<-upload;bad$datapath<-link;reject(upload_call(bad))
reject(upload_call(limit=1));reject(upload_call(actor="unknown"))
other<-web_import_project(con,settings,"local-researcher","local-workspace",web_fixture(tempfile("other-")))
reject(upload_call(pid=other$project_id));reject(upload_call(vid=other$version_id))
cat("PASS: traversal, unsupported type, path escape, symlink, size and project isolation rejected\n")
# A database export split into parts (Web of Science: up to 1,000 records each)
# is chosen as several files and combined into one export.
bom<-as.raw(c(0xef,0xbb,0xbf))
part<-function(name,n,with_bom=TRUE,eol="\r\n",final_eol=TRUE){
  recs<-unlist(lapply(seq_len(n),function(i)c("TY  - JOUR",paste0("TI  - Synthetic part ",name," record ",i),"ER  - ","")))
  txt<-paste(recs,collapse=eol);txt<-if(final_eol)paste0(txt,eol) else sub("[\r\n]+$","",txt)
  path<-file.path(upload_root,name);writeBin(c(if(with_bom)bom,charToRaw(txt)),path);path}
p1<-part("savedrecs (1).ris",3);p2<-part("savedrecs (2).ris",2);p3<-part("part3.ris",1,final_eol=FALSE)
parts<-data.frame(name=basename(c(p1,p2,p3)),size=file.info(c(p1,p2,p3))$size,datapath=c(p1,p2,p3))
v3<-upload_call(parts);stopifnot(v3$files==3L,v3$records==6)
expected<-tempfile(fileext=".ris")
writeBin(c(readBin(p1,"raw",1e6),readBin(p2,"raw",1e6)[-(1:3)],readBin(p3,"raw",1e6)[-(1:3)],charToRaw("\r\n")),expected)
x3<-web_version_root(con,settings,"local-researcher",v3$project_id,v3$version_id)
combined<-names(x3$manifest)[unlist(x3$manifest)==web_sha(expected)]
stopifnot(length(combined)==1L,web_ris_record_count(file.path(x3$root,combined))==6)
raw3<-readBin(file.path(x3$root,combined),"raw",1e6)
bom_at<-grepRaw(bom,raw3,fixed=TRUE,all=TRUE)
stopifnot(identical(bom_at,1L))
audit<-web_query(con,"SELECT detail_json FROM audit_events WHERE event_type='DATABASE_EXPORT_UPLOADED' ORDER BY rowid DESC LIMIT 1")
stopifnot(grepl("savedrecs (2).ris",audit[[1]],fixed=TRUE))
# One file keeps its exact bytes and reports its records.
stopifnot(upload_call()$records==1)
# The same part twice, a part without records, or too many files is refused.
reject(upload_call(parts[c(1,1),]))
empty<-file.path(upload_root,"empty.ris");writeLines("Not a RIS export",empty)
reject(upload_call(rbind(parts[1,],data.frame(name="empty.ris",size=file.info(empty)$size,datapath=empty))))
reject(web_upload_database(con,settings,"local-researcher",v$project_id,v$version_id,"embase",parts,upload_root,max_files=2L))
bad<-parts;bad$name[2]<-"../x.ris";reject(upload_call(bad))
cat("PASS: split RIS exports are combined into one export with their record count; duplicates and empty parts refused\n")
# The saved exports of a version are listed with file names, size and records,
# also after a later upload of another database.
u0<-web_database_uploads(con,settings,"local-researcher",v$project_id,v$version_id)
stopifnot(identical(sort(u0$database),c("central","embase")),!any(u0$saved))
u3<-web_database_uploads(con,settings,"local-researcher",v3$project_id,v3$version_id)
e3<-u3[u3$database=="embase",];c3<-u3[u3$database=="central",]
stopifnot(e3$saved,e3$files=="savedrecs (1).ris, savedrecs (2).ris, part3.ris",e3$records==6,e3$size==file.info(expected)$size,nzchar(e3$saved_at),!c3$saved)
cpath<-part("central.ris",4)
v4<-web_upload_database(con,settings,"local-researcher",v3$project_id,v3$version_id,"central",
  data.frame(name="central.ris",size=file.info(cpath)$size,datapath=cpath),upload_root)
u4<-web_database_uploads(con,settings,"local-researcher",v4$project_id,v4$version_id)
stopifnot(all(u4$saved),u4$files[u4$database=="central"]=="central.ris",u4$records[u4$database=="central"]==4,
  u4$files[u4$database=="embase"]=="savedrecs (1).ris, savedrecs (2).ris, part3.ris",u4$records[u4$database=="embase"]==6)
# A later upload replacing the Embase export shows the new file, not the earlier one.
v5<-upload_call(upload,pid=v4$project_id,vid=v4$version_id)
u5<-web_database_uploads(con,settings,"local-researcher",v5$project_id,v5$version_id)
stopifnot(u5$files[u5$database=="embase"]=="export.ris",u5$records[u5$database=="embase"]==1,u5$files[u5$database=="central"]=="central.ris")
cat("PASS: saved database exports listed per version with file names, size and records\n")
# Each upload version names the version it was saved from, and carries the plan
# approval only when its plan review is approved (never a concept draft).
vw<-web_view(con,"local-researcher",v5$project_id,settings)
src<-setNames(vw$versions$source_version,vw$versions$id)
stopifnot(src[[v5$version_id]]==v4$version_id,src[[v4$version_id]]==v3$version_id,src[[v$version_id]]=="")
plan<-setNames(vw$versions$plan_approved,vw$versions$id)
stopifnot(!plan[[v5$version_id]])
# An approved plan review (here in a separate review, so later checks keep theirs open).
web_exec(con,"INSERT INTO gates(id,project_id,workspace_id,version_id,gate_type,required_operation,status,decision,reviewer_id,decided_at,created_at) VALUES(?g,?p,'local-workspace',?v,'configuration_human_review','generate_search','APPROVED','APPROVED','local-researcher',?t,?t)",g=web_id(),p=other$project_id,v=other$version_id,t=web_now())
vo<-web_view(con,"local-researcher",other$project_id,settings)
stopifnot(isTRUE(vo$versions$plan_approved[vo$versions$id==other$version_id]))
source("web/ui/app.R")
stopifnot(identical(srma_version_chain(vw$versions,v5$version_id)[1:3],c(v5$version_id,v4$version_id,v3$version_id)),
  srma_plan_approved(vo$versions,other$version_id),!srma_plan_approved(vw$versions,v5$version_id))
cat("PASS: upload versions name their source version and carry an approved plan\n")
# The Search & Import page shows that list above the upload field.
source("web/ui/app.R")
DBI::dbExecute(con,"INSERT INTO external_identities VALUES('local-test','import-ui-test','local-researcher')")
Sys.setenv(SRMA_WEB_TEST_IDP="1");prov<-web_test_provider("import-ui-test");tok<-web_sign_in(con,prov$provider,prov$credential)
shiny::testServer(web_app(settings),{
  session$setInputs(credential=tok,login=1);session$flushReact()
  session$setInputs(csrf=csrf,project=v5$project_id,version=v5$version_id);session$flushReact()
  html<-output$database_uploads_table$html
  stopifnot(grepl("Saved database exports in this version: 2 of 2",html,fixed=TRUE),grepl("export.ris",html,fixed=TRUE),
    grepl("central.ris",html,fixed=TRUE),grepl("Saved",html,fixed=TRUE))
  # A version with an approved plan does not offer to prepare search concepts again.
  session$setInputs(project=other$project_id,version=other$version_id);session$flushReact()
  stopifnot(is.null(output$canonical_review_launcher)||!grepl("Prepare search concepts",output$canonical_review_launcher$html,fixed=TRUE))
  session$setInputs(project=v5$project_id,version=v5$version_id);session$flushReact()
  session$setInputs(version=v$version_id);session$flushReact()
  html<-output$database_uploads_table$html
  stopifnot(grepl("0 of 2",html,fixed=TRUE),grepl("Not saved yet",html,fixed=TRUE))
  # A chosen file is named as not saved until Save export as new version is clicked.
  # testServer shows a copy of the server variables; the session root is set in the server itself.
  ui_root<-tempfile("ui-upload-");dir.create(ui_root);assign("upload_root",ui_root,envir=session$env)
  up<-file.path(ui_root,"0.ris");file.copy(cpath,up)
  session$setInputs(upload_database="central",export_file=data.frame(name="central.ris",size=file.info(up)$size,type="",datapath=up));session$flushReact()
  hint<-output$export_pending_hint$html
  stopifnot(grepl("Not saved yet: central.ris (CENTRAL).",hint,fixed=TRUE),grepl("Click Save export as new version",hint,fixed=TRUE))
  session$setInputs(upload_export=1);session$flushReact()
  stopifnot(grepl("Export saved as a new version",output$notice,fixed=TRUE),grepl("4 records",output$notice,fixed=TRUE))
  stopifnot(is.null(output$export_pending_hint)||!grepl("Not saved yet",output$export_pending_hint$html,fixed=TRUE))
})
cat("PASS: Search & Import lists the saved exports\n")
# This private mapping test uses the selected Web test runtime. Production job
# execution additionally requires the separately verified scientific runtime;
# b1_preflight.R supplies that end-to-end evidence.
isolated <- tempfile("preflight-");dir.create(isolated)
for (p in names(x$manifest)) {target<-file.path(isolated,p);dir.create(dirname(target),recursive=TRUE,showWarnings=FALSE);file.copy(file.path(x$root,p),target)}
r<-web_engine_call(settings,list(action="validate_database_inputs",project_dir=isolated,project_id=v$project_id,job_id="private-integration-test",engine_version="frozen-baseline"))
if (!r$status %in% c("COMPLETE","USER_ACTION_REQUIRED")) print(r)
stopifnot(r$status=="USER_ACTION_REQUIRED",length(r$artifacts)==2L)
cat("PASS: actual canonical preflight reports missing CENTRAL without generic file-not-found\n")
DBI::dbDisconnect(con)
