# Free full-text PDFs: found through public indexes, added only when the PDF's
# own text matches the report; everything else stays on the upload list.
# Offline: indexes and sites are simulated; the job, storage and saves are real.
source("web/load.R");source("web/tests/fixture.R");source("web/ui/evidence.R");source("web/adapter/free_pdfs.R")
reject<-function(expr,pattern=""){e<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(e,"error"),grepl(pattern,conditionMessage(e)));invisible(e)}
rep_row<-function(id,title,doi="",...)utils::modifyList(list(.row_id=web_id(),screening_id=id,title=title,authors="Doe J; Roe A",year="2024",doi=doi,pmid="",
  author_final_decision="",author_final_exclusion_reason="",author_notes="",study_id="",retrieval_status="Missing",pdf_status="Missing",
  .pdf_relative=paste0("data/raw/full_text/pdfs/",id,".pdf"),.source="SYSTEM OUTPUT"),list(...))
T1<-"Sac regression after fenestrated repair: a synthetic cohort"

# ---- matching ---------------------------------------------------------------
r<-rep_row("S1",T1,"10.1000/s1")
stopifnot(web_b2_free_pdf_match("Sac regres-\nsion after \ufb01nal... ",r)=="",
  web_b2_free_pdf_match("SAC REGRESSION AFTER FENES-\nTRATED REPAIR: A synthetic cohort\nhttps://doi.org/10.1000/s1",r)=="title and DOI",
  web_b2_free_pdf_match(paste(T1,"Jane Doe"),r)=="title and first author",
  web_b2_free_pdf_match(paste(T1,"Someone Else"),r)=="",                      # title alone is not enough
  web_b2_free_pdf_match("Another paper doi 10.1000/s1 Doe",r)=="",            # nor an identifier alone
  web_b2_free_pdf_match("Editorial Doe",rep_row("S","Editorial"))=="",        # too short to identify a paper
  web_b2_free_pdf_match("De\ufb01nition of a synthetic endpoint Doe",rep_row("S","Definition of a synthetic endpoint"))=="title and first author")
public<-function(h)"93.184.216.34"
ok<-function(u,f=public)web_b2_free_pdf_url_ok(u,f)
stopifnot(ok("https://example.org/a.pdf"),!ok("http://example.org/a.pdf"),!ok("https://127.0.0.1/a"),!ok("https://localhost/a"),
  !ok("https://user@example.org/a"),!ok("https://example.org:8080/a"),!ok("file:///c:/a"),!ok("https://a.example.org/",function(h)NULL),
  !ok("https://inside.example.org/a",function(h)"192.168.0.5"),!ok("https://inside.example.org/a",function(h)c("93.184.216.34","127.0.0.1")),!ok("https://inside.example.org/a",function(h)"::1"))
cat("PASS: a PDF must carry the title plus DOI or first author; only public https addresses are used\n")

# ---- search and attach --------------------------------------------------------
loc<-function(url,version="publishedVersion",page=NULL)list(is_oa=TRUE,version=version,license="cc-by",pdf_url=url,landing_page_url=page)
index<-list("10.1000/s1"=list(loc("https://a.example/s1.pdf")),
  "10.1000/s2"=list(loc(NULL,page="https://a.example/s2")),       # page that names its PDF
  "10.1000/s3"=list(loc("https://a.example/refused.pdf")),        # site refuses programs
  "10.1000/s4"=list(loc("https://a.example/s1.pdf")),             # another paper's PDF
  "10.1000/s5"=list(loc("https://a.example/s5.pdf","submittedVersion")), # preprint only
  "10.1000/s6"=list())
asked<-character()
get<-function(url,path,...){
 asked<<-c(asked,url);say<-function(x,status=200L){writeLines(x,path);list(status=status,url=url,error="")}
 if(grepl("ebi.ac.uk",url))return(say('{"resultList":{"result":[{}]}}'))
 if(grepl("api.openalex.org",url)){d<-utils::URLdecode(sub(".*doi:","",url))
  if(is.null(index[[d]]))return(say("down",503L))
  return(say(jsonlite::toJSON(list(locations=index[[d]]),auto_unbox=TRUE,null="null")))}
 if(url=="https://a.example/s2")return(say('<html><head><meta name="citation_pdf_url" content="/files/s2.pdf"></head></html>'))
 if(grepl("refused",url))return(say("no",403L))
 id<-sub(".*/(s[0-9]).pdf","\\1",url);say(c("%PDF-1.4",id,strrep("x",1100)))}
read<-function(p){id<-readLines(p,warn=FALSE)[[2L]];paste(if(id=="s1")T1 else "Second synthetic report about sacs","Doe 10.1000/",id)}
rows<-list(rep_row("S1",T1,"10.1000/s1"),rep_row("S2","Second synthetic report about sacs","https://doi.org/10.1000/s2"),
  rep_row("S3","Third synthetic report about sacs","10.1000/s3"),rep_row("S4","Fourth synthetic report about sacs","10.1000/s4"),
  rep_row("S5","Fifth synthetic report about sacs","10.1000/s5"),rep_row("S6","Sixth synthetic report about sacs","10.1000/s6"),
  rep_row("S7","Seventh synthetic report about sacs","10.1000/down"),rep_row("S8","Eighth synthetic report about sacs"),
  rep_row("S9","Decided by a person","10.1000/s9",.actor="u",author_final_decision="Exclude"))
root<-tempfile("free-");dir.create(root);root<-normalizePath(root,winslash="/")
x<-web_b2_find_free_pdfs(root,list(stage="FULLTEXT",tables=list(Author_Final_Review=rows,AI_Eligibility=list(list(a=1)))),get,read)
st<-vapply(x$free_pdf_search$results,`[[`,"","status")
stopifnot(identical(st,c(S1="ADDED",S2="ADDED",S3="BLOCKED",S4="MISMATCH",S5="NONE",S6="NONE",S7="UNKNOWN",S8="UNKNOWN")),
  x$free_pdf_search$added==2L,is.null(x$tables$AI_Eligibility),!any(grepl("s5.pdf",asked)),sum(grepl("refused",asked))==1L)
a<-x$tables$Author_Final_Review
stopifnot(identical(a[[1]]$.pdf_sha256,web_sha(file.path(root,a[[1]]$.pdf_relative))),a[[1]]$retrieval_status=="Available",is.null(a[[1]]$.actor),
  a[[1]]$author_final_decision=="",a[[1]]$.pdf_origin$matched_by=="title and DOI",identical(a[[9]],rows[[9]]),is.null(a[[4]]$.pdf_sha256),
  !file.exists(file.path(root,a[[4]]$.pdf_relative)))
late<-web_b2_find_free_pdfs(root,list(stage="FULLTEXT",tables=list(Author_Final_Review=rows[1])),get,read,budget=-1)
stopifnot(late$free_pdf_search$results$S1$status=="NOT_REACHED")
cat("PASS: matching PDFs are added; refused, wrong, preprint-only and unanswered ones are left for upload; no decision is made\n")

# ---- the page -------------------------------------------------------------------
html<-as.character(web_b2_ui_pdf_list(x))
stopifnot(grepl("2 of 9 reports have a PDF.",html,fixed=TRUE),grepl("Added automatically: 2",html,fixed=TRUE),grepl("Still to upload: 6",html,fixed=TRUE),
  grepl("https://a.example/refused.pdf",html,fixed=TRUE),lengths(regmatches(html,gregexpr("evidence_pdf_pick",html)))==8L,!grepl("Searching for",html,fixed=TRUE),
  grepl("disabled",as.character(web_b2_ui_pdf_list(x,TRUE)),fixed=TRUE),!grepl("evidence_find_free_pdfs",as.character(web_b2_ui_pdf_list(x,TRUE)),fixed=TRUE),
  is.null(web_b2_ui_pdf_list(list(stage="SCREENING",tables=list()))),is.null(web_b2_ui_pdf_list(NULL)))
bad<-x;bad$free_pdf_search$results$S3$url<-"javascript:alert(1)";stopifnot(!grepl("javascript:alert",as.character(web_b2_ui_pdf_list(bad)),fixed=TRUE))
j<-jsonlite::read_json("web/ui/i18n_ko.json",simplifyVector=FALSE);ko<-names(j$exact)
txt<-trimws(gsub("&#39;","'",unlist(strsplit(gsub("<[^>]*>","\n",html),"\n"))));txt<-txt[nzchar(txt)&!grepl("^S[0-9]|synthetic|Decided",txt)]
known<-function(t)t %in% ko||any(vapply(j$patterns,function(p)grepl(paste0("^",p[[1]],"$"),t,perl=TRUE),logical(1)))
stopifnot(all(vapply(txt,known,logical(1))))
cat("PASS: the PDF list shows added PDFs to check and the rest with links and upload buttons, also in Korean\n")

# ---- real job, save and guards -----------------------------------------------------
s<-web_settings(data_root=tempfile("free-pdf-"));con<-web_db(s);web_migrate(con,s);web_local_identity(con);actor<-"local-researcher"
v<-web_import_project(con,s,actor,"local-workspace",web_fixture(tempfile("free-src-"),"free-pdf-synthetic"))
original_science<-web_science_settings;web_science_settings<-function(settings,verify=TRUE)original_science(settings,verify=FALSE)
seed<-function(rows){d<-tempfile("seed-",s$data_root);dir.create(d);web_copy_version(con,s,actor,v$project_id,v$version_id,d)
 web_b2_write(d,list(stage="FULLTEXT",tables=list(Author_Final_Review=rows),history=list()))
 out<-web_b2_save_snapshot(con,s,actor,v$project_id,v$version_id,d,"FULLTEXT");unlink(d,recursive=TRUE);out}
packet<-function(v)web_b2_context(con,s,actor,v$project_id,v$version_id)$packet
# No DOI or PubMed number: the job runs for real without any outside request.
two<-list(rep_row("S1","First synthetic report about sacs"),rep_row("S2","Second synthetic report about sacs"))
up<-tempfile("up-");dir.create(up);pdf<-file.path(up,"one.pdf");writeLines(c("%PDF-1.4","synthetic"),pdf)
upload<-function(v,i)web_b2_upload(con,s,actor,v$project_id,v$version_id,packet(v)$tables$Author_Final_Review[[i]]$.row_id,data.frame(name="one.pdf",datapath=pdf,size=file.info(pdf)$size),up)
v<-seed(two);job<-web_submit(con,s,actor,v$project_id,v$version_id,"find_free_pdfs")
reject(upload(v,1),"being searched");reject(web_b2_edit(con,s,actor,v$project_id,v$version_id,"__FULLTEXT_NOT_RETRIEVED__","__ALL_WITHOUT_PDF__",list(reason="x")),"being searched")
web_worker_once(con,s);q<-web_query(con,"SELECT * FROM jobs WHERE id=?j",j=job)
if(q$state!="COMPLETE")print(web_parse(q$result_json));stopifnot(q$state=="COMPLETE")
base<-v;v<-web_b2_accept(con,s,actor,base$project_id,base$version_id,job)
stopifnot(packet(v)$stage=="FULLTEXT",identical(unname(vapply(packet(v)$free_pdf_search$results,`[[`,"","status")),c("UNKNOWN","UNKNOWN")),
  identical(web_b2_accept(con,s,actor,base$project_id,base$version_id,job)$version_id,v$version_id))
# A PDF saved after the search finished but before its result was: never left behind.
job<-web_submit(con,s,actor,v$project_id,v$version_id,"find_free_pdfs");web_worker_once(con,s);newer<-upload(v,1)
reject(web_b2_accept(con,s,actor,v$project_id,v$version_id,job),"newer version")
stopifnot(!is.null(packet(newer)$tables$Author_Final_Review[[1]]$.pdf_sha256))
# Replacing an automatically added PDF by hand removes the automatic mark.
auto<-two;auto[[1]]$.pdf_origin<-list(kind="FREE_PDF_SEARCH");auto[[1]]$.pdf_sha256<-"old"
v<-upload(seed(auto),1);stopifnot(is.null(packet(v)$tables$Author_Final_Review[[1]]$.pdf_origin))
done<-list(rep_row("S1","A decided synthetic report",.actor="u",author_final_decision="Exclude",study_id="Doe 2024"))
v<-seed(done);reject(web_submit(con,s,actor,v$project_id,v$version_id,"find_free_pdfs"),"already has a PDF")
cat("PASS: the search runs as a job, saves once, blocks edits meanwhile and never leaves newer work behind\n")
DBI::dbDisconnect(con)
