# Diagnostic test accuracy (DTA) evidence stages with the AI steps answered by
# recorded responses: AI screening, full-text eligibility, AI extraction of 2x2
# counts or reported sensitivity/specificity, PDF result discovery,
# harmonisation to the DTA measure, independent verification, R/26 settling
# the 2x2 tables (one reported, one rebuilt from percentages), AI QUADAS-2 risk of bias.
#
#   Test-SRMA-NMA.ps1 -Tests b2_ai_replay_dta                     replay (no network, no cost)
#   Test-SRMA-NMA.ps1 -Tests "b2_ai_replay_dta --live"            live AI check (paid)
#   Test-SRMA-NMA.ps1 -Tests "b2_ai_replay_dta --live --update"   replace the recordings
# Synthetic review and PDFs in web/tests/fixtures/ai_replay_dta (make_pdfs.R).
source("web/load.R");source("web/tests/fixture.R")
fixture<-normalizePath("web/tests/fixtures/ai_replay_dta")
flags<-commandArgs(TRUE);live<-"--live" %in% flags;update<-"--update" %in% flags
stopifnot(!update||live)
mode<-if(live)"record" else "replay"
recordings<-if(live && !update)tempfile("ai-live-") else file.path(fixture,"recordings")
if(update)unlink(recordings,recursive=TRUE)

# ---- local AI stand-in ----------------------------------------------------
port<-sample(20000:39999,1L);ready<-tempfile("replay-ready-")
server_args<-c("--vanilla",normalizePath("web/tests/ai_replay_server.R"),mode,recordings,port,ready,
  if(identical(mode,"record"))normalizePath(".env") else NULL)
old_libs<-Sys.getenv("R_LIBS");Sys.setenv(R_LIBS=normalizePath("web/.library"))
system2(Sys.getenv("SRMA_RSCRIPT",file.path(R.home("bin"),"Rscript")),shQuote(server_args),wait=FALSE,
  stdout=file.path(tempdir(),"replay-server.log"),stderr=file.path(tempdir(),"replay-server.log"))
Sys.setenv(R_LIBS=old_libs)
for(i in 1:60){if(file.exists(ready))break;Sys.sleep(0.5)}
stopifnot(file.exists(ready));server_pid<-as.integer(readLines(ready))
on.exit(tools::pskill(server_pid),add=TRUE)
Sys.setenv(SRMA_AI_REPLAY_URL=paste0("http://127.0.0.1:",port,"/v1"),OPENAI_API_KEY="replay-placeholder-not-a-key")

# ---- synthetic review through search --------------------------------------
reject<-function(expr){e<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(e,"error"));invisible(e)}
s<-web_settings(data_root=tempfile("b2-ai-"));s$timeout<-900L;con<-web_db(s);web_migrate(con,s);web_local_identity(con)
for(u in c("second","adjudicator")){web_exec(con,"INSERT INTO app_users VALUES(?u,?u)",u=u);web_exec(con,"INSERT INTO workspace_members VALUES('local-workspace',?u)",u=u)}
actor<-"local-researcher"
src<-tempfile("ai-replay-project-");dir.create(src)
file.copy(file.path(fixture,c("config","search_strategies")),src,recursive=TRUE)
# Records arrive as a manual export (PubMed is otherwise searched online).
cfg<-yaml::read_yaml(file.path(src,"config/project_config.yml"))
cfg$search$databases$pubmed$enabled<-FALSE;cfg$search$databases$central$enabled<-TRUE
yaml::write_yaml(cfg,file.path(src,"config/project_config.yml"))
file.copy(file.path(src,"search_strategies/pubmed_search.txt"),file.path(src,"search_strategies/central_search.txt"))
v<-web_import_project(con,s,actor,"local-workspace",normalizePath(src))
upload_root<-tempfile();dir.create(upload_root);ris<-file.path(upload_root,"export.ris");file.copy(file.path(fixture,"records.ris"),ris)
v<-web_upload_database(con,s,actor,v$project_id,v$version_id,"central",data.frame(name="export.ris",datapath=ris,size=file.info(ris)$size),upload_root)
original_science<-web_science_settings
web_science_settings<-function(settings,verify=TRUE)original_science(settings,verify=FALSE)
j<-web_submit(con,s,actor,v$project_id,v$version_id,"validate_database_inputs");web_worker_once(con,s)
stopifnot(web_query(con,"SELECT state FROM jobs WHERE id=?j",j=j)$state=="COMPLETE")
v<-web_b2_start(con,s,actor,v$project_id,v$version_id)
context<-function()web_b2_context(con,s,actor,v$project_id,v$version_id)$packet
step<-function(op){
 g<-web_query(con,"SELECT id FROM gates WHERE project_id=?p AND version_id=?v AND required_operation=?o AND status='PENDING'",p=v$project_id,v=v$version_id,o=op)
 if(nrow(g))web_decide_gate(con,actor,v$project_id,g$id,"APPROVED","Explicit synthetic human test confirmation")
 j<-web_submit(con,s,actor,v$project_id,v$version_id,op);web_worker_once(con,s)
 x<-web_query(con,"SELECT * FROM jobs WHERE id=?j",j=j)
 if(x$state!="COMPLETE"){r<-web_parse(x$result_json);print(r$user_message);print(r$technical);stop(paste("STEP FAILED",op))}
 # AI screening first saves its policy as a new version; the job belongs to it.
 if(!identical(x$version_id,v$version_id))v$version_id<<-x$version_id
 v<<-web_b2_accept(con,s,actor,v$project_id,v$version_id,j);cat("PASS:",op,context()$stage,"\n")
}


# ---- screening: AI Reviewer 1 ----------------------------------------------
step("prepare_screening");stopifnot(length(context()$tables$Reviewer_1)==4L)
step("recommend_screening")
x<-context();ai_screen<-setNames(vapply(x$tables$AI_Screening,function(r)as.character(r$decision),character(1)),
  vapply(x$tables$AI_Screening,function(r)as.character(r$screening_id),character(1)))
print(ai_screen)
# The two accuracy studies are kept; the randomised trial is excluded.
stopifnot(!ai_screen[["SCR_000001"]] %in% "Exclude",!ai_screen[["SCR_000002"]] %in% "Exclude",
  identical(ai_screen[["SCR_000004"]],"Exclude"))

# ---- screening: Human Reviewer 2 through the Toolkit Excel ------------------
ctx<-web_b2_context(con,s,actor,v$project_id,v$version_id)
bound<-web_b2_bind_agent_reviewer1(ctx$packet,ctx$version$root,ctx$version$manifest)
xlsx<-file.path(upload_root,"reviewer2.xlsx");web_b2_export_selective_excel(bound,v$version_id,xlsx)
wb<-openxlsx::loadWorkbook(xlsx);review<-openxlsx::read.xlsx(xlsx,sheet="Human_Review",startRow=6,check.names=FALSE,sep.names=" ")
ids<-as.character(review[["Screening ID"]]);print(ids)
decide<-function(id)if(id %in% c("SCR_000001","SCR_000002","SCR_000003"))"Include" else "Exclude"
for(i in seq_along(ids)){openxlsx::writeData(wb,"Human_Review",decide(ids[[i]]),startRow=6+i,startCol=7)
  if(decide(ids[[i]])=="Exclude")openxlsx::writeData(wb,"Human_Review",bound$choices$reasons[[1]],startRow=6+i,startCol=8)}
openxlsx::saveWorkbook(wb,xlsx,overwrite=TRUE)
v<-web_b2_import_selective_excel(con,s,actor,v$project_id,v$version_id,
  data.frame(name="reviewer2.xlsx",datapath=xlsx,size=file.info(xlsx)$size),upload_root)
step("finalize_screening")

# ---- full text: PDFs, AI eligibility, human decisions -----------------------
edit<-function(table,i,values,who=actor){x<-context();v<<-web_b2_edit(con,s,who,v$project_id,v$version_id,table,x$tables[[table]][[i]]$.row_id,values)}
pdf_of<-c(SCR_000001="SYN_D.pdf",SCR_000002="SYN_E.pdf",SCR_000003="SYN_F.pdf")
study_of<-c(SCR_000001="Testwell 2021",SCR_000002="Samplewood 2022",SCR_000003="Fakeham 2020")
# SYN_F (no reference standard) may already be excluded at title/abstract
# when the AI and the human disagree; the two accuracy studies always go on.
x<-context();rows<-x$tables$Author_Final_Review
fulltext<-vapply(rows,function(r)as.character(r$screening_id),character(1))
stopifnot(all(c("SCR_000001","SCR_000002") %in% fulltext),all(fulltext %in% names(pdf_of)))
for(i in seq_along(rows)){id<-rows[[i]]$screening_id;p<-file.path(upload_root,paste0(id,".pdf"));file.copy(file.path(fixture,"pdfs",pdf_of[[id]]),p,overwrite=TRUE)
 x<-context();v<-web_b2_upload(con,s,actor,v$project_id,v$version_id,x$tables$Author_Final_Review[[i]]$.row_id,
  data.frame(name=paste0(id,".pdf"),datapath=p,size=file.info(p)$size),upload_root)}
# A PDF already attached to one report is refused for a different report (the
# web page can move the selection back to the previous report after a save),
# and the refused attempt saves nothing.
x<-context();rows<-x$tables$Author_Final_Review;p1<-file.path(upload_root,paste0(rows[[1]]$screening_id,".pdf"))
before<-v$version_id
e<-reject(web_b2_upload(con,s,actor,v$project_id,v$version_id,rows[[2]]$.row_id,
  data.frame(name="again.pdf",datapath=p1,size=file.info(p1)$size),upload_root))
stopifnot(grepl("already attached to another report",conditionMessage(e)),grepl(rows[[1]]$screening_id,conditionMessage(e),fixed=TRUE),
  identical(context()$tables$Author_Final_Review[[2]]$.pdf_sha256,rows[[2]]$.pdf_sha256),identical(v$version_id,before))
cat("PASS: identical PDF refused for a second report\n")
step("register_fulltext")
step("recommend_eligibility")
x<-context();ai<-x$tables$AI_Eligibility
ai_decision<-setNames(vapply(ai,function(r)as.character(r$agent_decision),character(1)),vapply(ai,`[[`,character(1),"screening_id"))
print(ai_decision)
# SYN_F has no reference standard. (The synthetic PDFs say they are test
# documents, so the AI may exclude the others too; the human decides below.)
stopifnot(setequal(names(ai_decision),fulltext),
  !"SCR_000003" %in% fulltext||identical(ai_decision[["SCR_000003"]],"Exclude"))
x<-context();rows<-x$tables$Author_Final_Review
for(i in seq_along(rows)){id<-rows[[i]]$screening_id;inc<-id!="SCR_000003"
 edit("Author_Final_Review",i,list(author_final_decision=if(inc)"Include" else "Exclude",
  author_final_exclusion_reason=if(inc)"" else "No eligible reference standard",
  author_notes="Synthetic full-text review",study_id=study_of[[id]]))}
step("finalize_included_studies");stopifnot(length(context()$included_reports)==2L)

# ---- extraction: AI extraction of the 2x2 data -------------------------------
step("prepare_extraction")
step("recommend_extraction")
x<-context();ao<-x$tables$AI_outcome_data
val<-function(r,k)trimws(as.character(r[[k]] %||% ""))
pnum<-function(v){z<-suppressWarnings(as.numeric(gsub("[^0-9.]","",v)));if(length(z)==1L&&is.finite(z))format(z) else "NA"}
cells<-c("true_positive","false_positive","false_negative","true_negative")
got<-vapply(ao,function(r){
  if(all(nzchar(vapply(cells,function(k)val(r,k),character(1)))))
   paste(val(r,"screening_id"),val(r,"data_type"),"2x2",paste(vapply(cells,function(k)pnum(val(r,k)),character(1)),collapse=" "))
  else paste(val(r,"screening_id"),val(r,"data_type"),"sens/spec",pnum(val(r,"reported_sensitivity")),
   pnum(val(r,"reported_specificity")),pnum(val(r,"diseased_n")),pnum(val(r,"non_diseased_n")))},character(1))
cat("AI outcome rows:\n");print(got)
# Counts are copied only where the PDF reports them; percentages are copied
# as reported with the group sizes, never turned into counts by the AI.
want<-c("SCR_000001 diagnostic_accuracy 2x2 45 20 5 180","SCR_000002 diagnostic_accuracy sens/spec 80 75 60 140")
stopifnot(all(want %in% got),!any(grepl("^SCR_000003 ",got)),
  !any(grepl("^SCR_000002 diagnostic_accuracy 2x2",got)))
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__FINAL_STUDY_SELECTION__","__FINAL_STUDIES__",
  list(study_ids_json=as.character(jsonlite::toJSON(unname(study_of[1:2])))))
step("discover_pdf_results")

# ---- extraction: choose and harmonise the analysed results ------------------
x<-context();groups<-web_b2_result_group_lookup(x)
dta_src<-function(g)Filter(function(r)identical(as.character(r$data_type),"diagnostic_accuracy"),g$sources)
print(vapply(groups,function(g)paste(g$screening_id,"|",g$result_kind %||% "","|",g$reported_name,"|",length(dta_src(g))),character(1)))
# One diagnostic accuracy result per study: sensitivity and specificity are
# not split, and AUC or predictive values are not offered as accuracy results.
pick<-Filter(function(g)identical(g$result_kind,"diagnostic_accuracy")&&length(dta_src(g))>=1L,groups)
stopifnot(length(pick)==2L,setequal(vapply(pick,`[[`,character(1),"screening_id"),c("SCR_000001","SCR_000002")))
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__RESULT_INVENTORY_SELECTION__","__RESULT_GROUPS__",
  list(result_group_ids_json=as.character(jsonlite::toJSON(unname(vapply(pick,`[[`,character(1),"id"))))))
x<-context();chosen<-web_b2_result_selected_groups(x)
# The measure suggested for each chosen result, from its own source row.
measure<-vapply(chosen,function(g)web_b2_resolve_effect_measure(g,dta_src(g)[[1]]$.row_id)$measure,character(1))
print(measure);stopifnot(all(measure=="DTA"))
mappings<-lapply(names(chosen),function(id){g<-chosen[[id]];src<-dta_src(g);stopifnot(length(src)==1L)
  list(group_id=id,source_row_id=src[[1]]$.row_id,final_name="Point-of-care HbA1c for type 2 diabetes",
    final_definition="Point-of-care HbA1c at 6.5% against the oral glucose tolerance test",
    analysis_window="Single test visit",effect_measure="DTA",meta_analysis_role="Primary",parent_analysis_group="")})
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__HUMAN_OUTCOME_HARMONIZATION__","__HARMONIZATION__",
  list(mappings_json=as.character(jsonlite::toJSON(mappings,auto_unbox=TRUE))))
x<-context();hm<-Filter(function(r)isTRUE(r$.web_harmonized_result),x$tables$Target_Outcome_Verification)
hm_txt<-vapply(hm,function(r)paste(r$screening_id,r$data_type,r$true_positive %||% "",r$reported_sensitivity %||% "",
  r$value_status,r$human_include_in_planned_analysis),character(1))
print(hm_txt)
stopifnot(length(hm)==2L,all(vapply(hm,function(r)identical(r$data_type,"diagnostic_accuracy"),logical(1))),
  all(vapply(hm,function(r)identical(r$value_status,"REPORTED"),logical(1))),
  identical(pnum(Filter(function(r)r$screening_id=="SCR_000001",hm)[[1]]$true_positive),"45"),
  identical(pnum(Filter(function(r)r$screening_id=="SCR_000002",hm)[[1]]$reported_sensitivity),"80"))

# ---- extraction: independent verification against the PDF ------------------
x<-context()
for(i in seq_along(x$tables$Target_Study_Verification)){
 r<-x$tables$Target_Study_Verification[[i]];if(!r$screening_id %in% x$included_reports)next
 edit("Target_Study_Verification",i,list(study_design="cross-sectional",source_location="Methods",source_evidence="Synthetic PDF methods section"))
 x<-context();v<-web_b2_verify(con,s,"second",v$project_id,v$version_id,"Target_Study_Verification",x$tables$Target_Study_Verification[[i]]$.row_id,TRUE,"Independent synthetic verification")}
x<-context();rows<-x$tables$Target_Outcome_Verification
for(i in which(vapply(rows,function(r)isTRUE(r$.web_harmonized_result),logical(1)))){
 x<-context();v<-web_b2_verify(con,s,"second",v$project_id,v$version_id,"Target_Outcome_Verification",x$tables$Target_Outcome_Verification[[i]]$.row_id,TRUE,"Independent synthetic verification")}
x<-context();hm<-Filter(function(r)isTRUE(r$.web_harmonized_result),x$tables$Target_Outcome_Verification)
summ<-vapply(hm,web_b2_verified_numerical_summary,character(1));print(summ)
stopifnot("TP 45, FP 20, FN 5, TN 180" %in% summ,
  any(grepl("^Sensitivity 80.*with condition n=60.*specificity 75.*without condition n=140",summ)))
x<-context();strata<-do.call(base::c,lapply(web_b2_synthesis_catalog(x),function(z)unname(z$strata)))
stopifnot(length(strata)==1L,isTRUE(strata[[1]]$quantitative_candidate))
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__SYNTHESIS_PLAN__","__SYNTHESIS__",
  list(decisions_json=as.character(jsonlite::toJSON(lapply(strata,function(z)list(analysis_group=z$id,mode="QUANTITATIVE_CANDIDATE")),auto_unbox=TRUE))))
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__SYNTHESIS_EXECUTION__","__EXECUTE__",list())
step("finalize_extraction")
x<-context();stopifnot(identical(x$stage,"VERIFIED"))
# R/26 settled both 2x2 tables: one as reported, one rebuilt from 80% of 60
# and 75% of 140.
ready<-list.files(web_b2_context(con,s,actor,v$project_id,v$version_id)$version$root,
  "^meta_analysis_ready_.*[.]csv$",recursive=TRUE,full.names=TRUE)
stopifnot(length(ready)==1L)
rd<-utils::read.csv(ready,stringsAsFactors=FALSE);rd<-rd[order(rd$screening_id),]
print(rd[,c("screening_id","meta_input_type","final_true_positive","final_false_positive","final_false_negative","final_true_negative","dta_table_source")])
stopifnot(identical(rd$meta_input_type,rep("raw_diagnostic_2x2",2L)),
  identical(as.numeric(rd$final_true_positive),c(45,48)),identical(as.numeric(rd$final_false_positive),c(20,35)),
  identical(as.numeric(rd$final_false_negative),c(5,12)),identical(as.numeric(rd$final_true_negative),c(180,105)),
  identical(rd$dta_table_source,c("reported","rebuilt_from_sensitivity_specificity")),
  all(rd$final_effect_measure=="DTA"))

# ---- risk of bias: AI QUADAS-2 proposals accepted by the researcher ---------
step("prepare_risk_of_bias")
x<-context();ov<-x$tables$Overall_Review %||b2% list()
stopifnot(length(ov)==2L,all(vapply(ov,function(r)identical(as.character(r$rob_tool),"QUADAS-2 (2011)"),logical(1))))
step("recommend_risk_of_bias")
x<-context();ai<-x$tables$AI_Risk_of_Bias %||b2% list()
ai_dom<-vapply(ai,function(r)as.character(r$domain_id %||b2% ""),character(1))
ai_j<-vapply(ai,function(r)as.character(r$provisional_domain_judgement %||b2% ""),character(1))
print(table(ai_dom,ai_j))
stopifnot(setequal(unique(ai_dom),c(paste0("D",1:4),paste0("A",1:3))),all(ai_j %in% c("Low","High","Unclear")))
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__ROB_ACCEPT_AI__","__ALL_PENDING__",list(confirm="yes"))
step("finalize_evidence");stopifnot(identical(context()$stage,"READY"))
x<-context()
stopifnot(all(vapply(x$tables$Overall_Review,function(r)as.character(r$author_final_overall_judgement %||b2% "") %in%
  c("Low","High","Unclear"),logical(1))))
unmatched<-file.path(recordings,"unmatched")
stopifnot(!dir.exists(unmatched)||!length(list.files(unmatched)))
if(live){u<-lapply(list.files(file.path(recordings,"responses"),full.names=TRUE),function(f)
  jsonlite::fromJSON(jsonlite::read_json(f)$body)$usage)
 cat("Live AI check: ",length(u)," calls, ",sum(vapply(u,function(z)z$input_tokens,numeric(1)))," input and ",
  sum(vapply(u,function(z)z$output_tokens,numeric(1)))," output tokens; recordings in ",recordings,"\n",sep="")}
cat("PASS: DTA evidence stages with",if(live)"live" else "replayed","AI responses: AI screening, AI full-text eligibility,",
  "AI 2x2 extraction, PDF result discovery, DTA harmonisation, verification, R/26 2x2 tables, AI QUADAS-2\n")
web_science_settings<-original_science
DBI::dbDisconnect(con)
