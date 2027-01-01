# Saving a version quickly must not change what is saved or what is refused.
source("web/load.R");source("web/ui/evidence.R")
reject<-function(expr,pattern=""){e<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(e,"error"),grepl(pattern,conditionMessage(e)));invisible(e)}

# ---- the packet text is exactly jsonlite's ------------------------------------
reference<-function(x){f<-tempfile();on.exit(unlink(f));jsonlite::write_json(x,f,auto_unbox=TRUE,null="null",pretty=TRUE);readBin(f,"raw",file.size(f))}
same<-function(x){d<-tempfile("w-");dir.create(d);on.exit(unlink(d,recursive=TRUE));web_b2_write(d,x)
 f<-file.path(d,"config/generated/web_evidence.json");stopifnot(identical(readBin(f,"raw",file.size(f)),reference(x)))}
odd<-c("plain","","a \"quote\"","back\\slash","line\nbreak","tab\tcr\rff\fbs\b","\u0001\u001f\u007f\u0085","</script> a/b <b>","\ud55c\uae00 \u00e9\u2028\u2029 \U1F600",
 "@@table-x@@","[1, 2]","{}","NA","null","1e5"," spaces ","%s\\1$&")
latin<-"caf\xe9";Encoding(latin)<-"latin1";odd<-c(odd,latin)
plain<-lapply(seq_len(300),function(i)stats::setNames(as.list(c(odd[(i-1)%%length(odd)+1],odd[(i*7)%%length(odd)+1],i)),c("id","we\"ird \ud55c","n/a")))
uneven<-plain;uneven[[5]]<-list(only="one field");uneven[[300]]<-c(uneven[[300]],list(extra="x"))
stopifnot(!is.null(web_b2_rows_json(plain)),!is.null(web_b2_rows_json(uneven)))
for(rows in list(plain,uneven))same(list(stage="FULLTEXT",tables=list(Big=rows,Small=plain[1:3],Other=rows),history=list(),note=NULL,n=3L))
# Anything that is not plain text rows is left to jsonlite.
put<-function(v){p<-plain;p[[7]]$id<-v;p}
special<-list(put(1.5),put(TRUE),put(NA_character_),put(c("a","b")),put(list(a="b")),put(character()),
 {p<-plain;p[7]<-list(NULL);p},{p<-plain;p[[7]]<-list();p},{p<-plain;names(p[[7]])[2]<-"id";p},{p<-plain;p[[7]]<-unname(p[[7]]);p},stats::setNames(plain,seq_along(plain)))
for(rows in special){stopifnot(is.null(web_b2_rows_json(rows)));same(list(stage="X",tables=list(Big=rows,Good=plain)))}
same(list(stage="X",tables=list()));same(list(stage="X"));same(list(stage="X",tables=list(Big=plain)))
# Tables an edit leaves alone keep their text from the file they were read from.
edited<-function(x,change,kept){d<-tempfile("e-");dir.create(d);on.exit(unlink(d,recursive=TRUE));web_b2_write(d,x)
 f<-file.path(d,"config/generated/web_evidence.json");before<-web_b2_packet(d);after<-change(before)
 stopifnot(setequal(names(web_b2_kept_tables(f,after,before)),kept));web_b2_write(d,after,before)
 stopifnot(identical(readBin(f,"raw",file.size(f)),reference(after)),identical(web_b2_packet(d),after))}
x<-list(stage="FULLTEXT",note="\n    \"Big\": [",Big=plain,tables=list(Big=plain,Small=plain[1:3],`we"ird`=plain,Other=uneven,Mixed=put(list(a=list("b")))),history=list(list(Other=plain)),n=3L)
edited(x,function(p){p$tables$Small[[2]]$id<-"x";p},c("Big","Other","Mixed"))
edited(x,function(p){p$tables$Big[[300]]$id<-"changed";p$history<-c(p$history,list(list(e=1L)));p},c("Other","Mixed"))
edited(x,function(p){p$tables$Big<-NULL;p},c("Other","Mixed"));edited(x,function(p){p$tables<-rev(p$tables);p},c("Big","Other","Mixed"))
cat("PASS: the saved review file is byte for byte what it was before\n")

# ---- private keys are still found anywhere in a file ---------------------------
key<-"sk-synthetic-0123456789";old<-Sys.getenv(c("OPENAI_API_KEY","NCBI_API_KEY"),NA);Sys.setenv(OPENAI_API_KEY=key,NCBI_API_KEY="other-synthetic-key")
f<-tempfile();block<-4194304L;engine<-web_settings()$engine_root
with_key<-function(at,size,k=key){b<-rep(as.raw(115L),size);if(!is.null(at))b[at+seq_len(nchar(k))-1L]<-charToRaw(k);writeBin(b,f)}
with_key(NULL,2L*block+10L);web_no_file_secrets(f,engine)
for(at in c(1L,block-22L,block-10L,block,block+1L,2L*block-5L,2L*block+50L)){with_key(at,2L*block+100L);reject(web_no_file_secrets(f,engine),"private credential")}
with_key(block-5L,block+100L,"other-synthetic-key");reject(web_no_file_secrets(f,engine),"private credential")
with_key(1L,nchar(key));reject(web_no_file_secrets(f,engine),"private credential")
writeBin(raw(),f);web_no_file_secrets(f,engine);unlink(f)
# A repeated search is skipped only for the same content and the same keys.
with_key(5L,1000L);sha<-web_sha(f);for(i in 1:2)reject(web_no_file_secrets(f,engine,sha),"private credential")
with_key(5L,1000L,"a-key-set-later");sha<-web_sha(f);web_no_file_secrets(f,engine,sha);web_no_file_secrets(f,engine,sha)
Sys.setenv(NCBI_API_KEY="a-key-set-later");reject(web_no_file_secrets(f,engine,sha),"private credential");Sys.setenv(NCBI_API_KEY="other-synthetic-key")
writeBin(as.raw(rep(1:200,20000)),f);stopifnot(file.size(f)>1048576,identical(web_sha(f),digest::digest(file=f,algo="sha256")));unlink(f)
for(k in names(old))if(is.na(old[[k]]))Sys.unsetenv(k) else do.call(Sys.setenv,as.list(old[k]))
cat("PASS: a private key is refused wherever it is in the file, also across read blocks\n")

# ---- does the PDF carry the report's title? -----------------------------------
row<-list(screening_id="S1",title="Sac regression after fenestrated repair: a synthetic cohort",authors="Van Doe, J.; Roe, A.",year="2024",doi="10.1000/s1")
# A stand-in reader prints the text, so the real check runs without a PDF tool.
check<-function(text){root<-tempfile("engine-");dir.create(file.path(root,"web/adapter"),recursive=TRUE);on.exit(unlink(root,recursive=TRUE))
 writeLines(c(readLines("web/adapter/free_pdfs.R"),paste0("web_b2_free_pdf_read<-function(path,...)",deparse(text,width.cutoff=500L))),file.path(root,"web/adapter/free_pdfs.R"))
 web_b2_pdf_check(list(engine_root=root),"x.pdf",row)}
filler<-strrep("words of a paper ",30)
stopifnot(check(paste(row$title,"doi 10.1000/s1",filler))=="MATCH",check(paste("Another paper",filler))=="DIFFERS",check("")=="UNREADABLE",
 web_b2_ui_pdf_name(row)=="Van Doe 2024.pdf",web_b2_ui_pdf_name(list(screening_id="S9",authors="",year=""))=="S9.pdf",
 web_b2_ui_pdf_name(list(screening_id="S9",authors="A/B: C, D.",year="2020"))=="AB C 2020.pdf")
uploaded<-function(check)c(row,list(.row_id=paste0("r",check),.pdf_sha256="x",.pdf_check=check,retrieval_status="Available",pdf_status="Available",author_final_decision=""))
html<-function(...)as.character(web_b2_ui_pdf_list(list(stage="FULLTEXT",tables=list(Author_Final_Review=list(...)))))
stopifnot(grepl("was not found in the PDF",html(uploaded("DIFFERS"))),grepl("<details open",html(uploaded("DIFFERS"))),
 grepl("Its title matches",html(uploaded("MATCH"))),!grepl("<details open",html(uploaded("MATCH"))))
cat("PASS: a PDF without the report's title is pointed out; file names are only suggested\n")

# ---- database info is worked out once for versions with the same search inputs --
source("web/tests/fixture.R")
s<-web_settings(data_root=tempfile("fast-save-"));con<-web_db(s);web_migrate(con,s);web_local_identity(con);actor<-"local-researcher"
v<-web_import_project(con,s,actor,"local-workspace",web_fixture(tempfile("fast-src-"),"fast-save-synthetic"))
engine_calls<-0L;real_call<-web_engine_call
web_engine_call<-function(settings,request,...){if(identical(request$action,"database_context"))engine_calls<<-engine_calls+1L;real_call(settings,request,...)}
info<-function(v,...)web_database_info(con,s,actor,v$project_id,v$version_id,...)
child<-function(edit){d<-tempfile("child-",s$data_root);dir.create(d);on.exit(unlink(d,recursive=TRUE));web_copy_version(con,s,actor,v$project_id,v$version_id,d);edit(d)
 web_import_project(con,s,actor,"local-workspace",d,configuration_only=TRUE)}
first<-info(v);stopifnot(engine_calls==1L,identical(info(v),first),engine_calls==1L)
decided<-child(function(d){web_b2_write(d,list(stage="FULLTEXT"));dir.create(file.path(d,"data/raw/full_text/pdfs"),recursive=TRUE);writeLines("%PDF-1.4",file.path(d,"data/raw/full_text/pdfs/S1.pdf"))})
stopifnot(identical(info(decided),first),engine_calls==1L)
changed<-child(function(d)cat("\n# revised\n",file=file.path(d,"config/project_config.yml"),append=TRUE))
stopifnot(identical(info(changed),first),engine_calls==2L)
invisible(info(v,private=TRUE));stopifnot(engine_calls==3L)
reject(web_database_info(con,s,"someone-else",v$project_id,v$version_id))

# ---- an edit of a saved version reuses the engine's answer for the same plan ---
started<-child(function(d)web_b2_write(d,list(stage="FULLTEXT",tables=list(Big=plain),history=list())))
web_exec(con,"INSERT INTO evidence_versions VALUES(?v,?p,?v,'FULLTEXT',NULL,?a,?n)",v=started$version_id,p=v$project_id,a=actor,n=web_now())
inspections<-0L;counted<-web_engine_call
web_engine_call<-function(settings,request,...){if(identical(request$action,"inspect_configuration"))inspections<<-inspections+1L;counted(settings,request,...)}
manifest_of<-function(id)web_parse(web_query(con,"SELECT manifest_json FROM project_versions WHERE id=?v",v=id)$manifest_json)
folders<-function()length(list.files(file.path(s$data_root,"snapshots")))
edit<-function(change,id=started$version_id){d<-tempfile("edit-",s$data_root);dir.create(d);on.exit(unlink(d,recursive=TRUE));web_copy_version(con,s,actor,v$project_id,id,d);change(d)
 web_b2_save_snapshot(con,s,actor,v$project_id,id,d,"FULLTEXT")}
decide<-function(d){x<-web_b2_packet(d);y<-x;y$tables$Big[[1]]$id<-"decided";web_b2_write(d,y,x);dir.create(file.path(d,"R"));writeLines("x",file.path(d,"R/not-saved.R"))}
a1<-edit(decide);a2<-edit(decide);stopifnot(inspections==1L,identical(manifest_of(a1$version_id),manifest_of(a2$version_id)),!"R/not-saved.R"%in%names(manifest_of(a2$version_id)))
m<-manifest_of(a2$version_id);r<-file.path(s$data_root,"snapshots",a2$version_id)
stopifnot(identical(unname(unlist(m)),unname(vapply(file.path(r,names(m)),web_sha,""))),setequal(names(m),list.files(r,recursive=TRUE)),
 identical(web_b2_context(con,s,actor,v$project_id,a2$version_id)$packet$tables$Big[[1]]$id,"decided"),
 identical(web_b2_context(con,s,actor,v$project_id,started$version_id)$packet$tables$Big[[1]]$id,plain[[1]]$id))
# A changed plan goes back to the engine; a broken one is refused.
invisible(edit(function(d)cat("\n# plan revised\n",file=file.path(d,"config/project_config.yml"),append=TRUE)));stopifnot(inspections==2L)
n<-folders();reject(edit(function(d)writeLines("project: [",file.path(d,"config/project_config.yml"))));stopifnot(inspections==3L)
# A private key in the edit is refused and leaves no half-saved version.
key_old<-Sys.getenv("OPENAI_API_KEY",NA);Sys.setenv(OPENAI_API_KEY="sk-synthetic-edit-key")
reject(edit(function(d)writeLines("note sk-synthetic-edit-key",file.path(d,"data-note.txt"))),"private credential");stopifnot(folders()==n)
if(is.na(key_old))Sys.unsetenv("OPENAI_API_KEY") else Sys.setenv(OPENAI_API_KEY=key_old)
# A saved file changed afterwards is refused even though its packet was read before.
f<-file.path(r,"config/generated/web_evidence.json");cat(" ",file=f,append=TRUE);reject(web_b2_context(con,s,actor,v$project_id,a2$version_id),"operator review")
cat("PASS: an evidence edit saves the same files, asks the engine again for a changed plan, and refuses private keys\n")
saved<-file.path(s$data_root,"snapshots",v$version_id,"config/project_config.yml");cat("tampered",file=saved,append=TRUE);reject(info(v),"operator review")
DBI::dbDisconnect(con)
cat("PASS: database info is reused only for the same search inputs; access and saved-file checks still run\n")
