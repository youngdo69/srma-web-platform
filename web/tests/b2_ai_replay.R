# Evidence stages after screening with the AI steps answered by recorded
# responses: AI screening, full-text eligibility, result discovery, extraction
# and risk of bias, through the human steps the app requires in between.
#
#   Test-SRMA-NMA.ps1 -Tests b2_ai_replay                     replay (no network, no cost)
#   Test-SRMA-NMA.ps1 -Tests "b2_ai_replay --live"            live AI check: every request goes
#        to the real API (paid; OPENAI_API_KEY is read from the repository .env by the
#        replay server only) and is recorded in a new temporary folder
#   Test-SRMA-NMA.ps1 -Tests "b2_ai_replay --live --update"   live check that replaces the
#        saved recordings; use after changing an AI prompt or schema
# Synthetic review and synthetic PDFs in web/tests/fixtures/ai_replay.
source("web/load.R");source("web/tests/fixture.R")
fixture<-normalizePath("web/tests/fixtures/ai_replay")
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
x<-context();print(vapply(x$tables$AI_Screening,function(r)paste(r$screening_id,r$decision %||b2% r$agent_decision %||b2% ""),character(1)))
stopifnot(identical(vapply(x$tables$AI_Screening,function(r)as.character(r$decision),character(1)),
  c("Include","Include","Unclear","Exclude")))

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
pdf_of<-c(SCR_000001="SYN_A.pdf",SCR_000002="SYN_B.pdf",SCR_000003="SYN_C.pdf")
x<-context();rows<-x$tables$Author_Final_Review;stopifnot(length(rows)==3L)
for(i in seq_along(rows)){id<-rows[[i]]$screening_id;p<-file.path(upload_root,paste0(id,".pdf"));file.copy(file.path(fixture,"pdfs",pdf_of[[id]]),p,overwrite=TRUE)
 x<-context();v<-web_b2_upload(con,s,actor,v$project_id,v$version_id,x$tables$Author_Final_Review[[i]]$.row_id,
  data.frame(name=paste0(id,".pdf"),datapath=p,size=file.info(p)$size),upload_root)}
step("register_fulltext")
step("recommend_eligibility")
x<-context();ai<-x$tables$AI_Eligibility
ai_decision<-setNames(vapply(ai,function(r)as.character(r$agent_decision),character(1)),vapply(ai,`[[`,character(1),"screening_id"))
# The synthetic PDFs say they are test documents, so the AI may exclude them as
# an ineligible publication format; the human final decision below decides.
stopifnot(setequal(names(ai_decision),c("SCR_000001","SCR_000002","SCR_000003")),identical(ai_decision[["SCR_000003"]],"Exclude"))
x<-context();rows<-x$tables$Author_Final_Review
for(i in seq_along(rows)){id<-rows[[i]]$screening_id;inc<-id!="SCR_000003"
 edit("Author_Final_Review",i,list(author_final_decision=if(inc)"Include" else "Exclude",
  author_final_exclusion_reason=if(inc)"" else "No eligible blood ferritin measurement",
  author_notes="Synthetic full-text review",study_id=c(SCR_000001="Example 2020",SCR_000002="Placeholder 2021",SCR_000003="Fictional 2019")[[id]]))}
step("finalize_included_studies");stopifnot(length(context()$included_reports)==2L)

# ---- extraction: AI extraction and PDF result discovery ---------------------
step("prepare_extraction")
step("recommend_extraction")
x<-context();ao<-x$tables$AI_outcome_data
num<-function(v)suppressWarnings(as.numeric(as.character(v %||% NA)))
got<-vapply(ao,function(r)paste(r$screening_id,r$data_type,num(r$effect_estimate),num(r$intervention_n),
  trimws(as.character(r$source_group_index %||% ""))),character(1))
cat("AI outcome rows:\n");print(got)
want<-c("SCR_000001 correlation 0.58 40 1","SCR_000001 correlation 0.31 30 2","SCR_000002 correlation 0.66 52 1")
# Replay must reproduce the recorded rows exactly. A live run may add rows
# (the AI is not deterministic), but every result in the PDFs must be found
# with its own group and n, and nothing may come from the PDF without a ferritin result.
if(live){stopifnot(all(want %in% got),!any(grepl("^SCR_000003 ",got)))}else stopifnot(setequal(got,want))
# Final Study Selection (the researcher confirms both full-text studies).
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__FINAL_STUDY_SELECTION__","__FINAL_STUDIES__",
  list(study_ids_json=as.character(jsonlite::toJSON(c("Example 2020","Placeholder 2021")))))
step("discover_pdf_results")
x<-context();print(length(x$pdf_result_discovery$results))

# ---- extraction: choose and harmonise the analysed results ------------------
x<-context();groups<-web_b2_result_group_lookup(x)
label<-function(g)paste(g$reported_name,g$reported_definition)
print(vapply(groups,function(g)paste(g$screening_id,"|",label(g)),character(1)))
pick<-Filter(function(g)identical(g$screening_id,"SCR_000002")||
  (identical(g$screening_id,"SCR_000001")&&grepl("healthy",label(g),ignore.case=TRUE)),groups)
stopifnot(length(pick)==2L)
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__RESULT_INVENTORY_SELECTION__","__RESULT_GROUPS__",
  list(result_group_ids_json=as.character(jsonlite::toJSON(unname(vapply(pick,`[[`,character(1),"id"))))))
x<-context();chosen<-web_b2_result_selected_groups(x)
mappings<-lapply(names(chosen),function(id){g<-chosen[[id]]
  # The healthy-adult (group 1) correlation of each study, as in the pilot. A live
  # AI run may add other rows for the same group (for example a descriptive one).
  src<-Filter(function(r)identical(as.character(r$source_group_index),"1")&&identical(as.character(r$data_type),"correlation"),g$sources)
  stopifnot(length(src)==1L)
  list(group_id=id,source_row_id=src[[1]]$.row_id,final_name="Correlation between salivary and serum ferritin",
    final_definition="Pearson correlation coefficient between salivary and serum ferritin",
    analysis_window="Single paired sampling",effect_measure="COR",meta_analysis_role="Primary",parent_analysis_group="")})
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__HUMAN_OUTCOME_HARMONIZATION__","__HARMONIZATION__",
  list(mappings_json=as.character(jsonlite::toJSON(mappings,auto_unbox=TRUE))))
x<-context();hm<-Filter(function(r)isTRUE(r$.web_harmonized_result),x$tables$Target_Outcome_Verification)
print(vapply(hm,function(r)paste(r$screening_id,r$effect_estimate,r$intervention_n,r$data_type,r$human_include_in_planned_analysis),character(1)))
stopifnot(setequal(vapply(hm,function(r)paste(r$screening_id,r$effect_estimate,r$intervention_n,r$source_group_index),character(1)),
  c("SCR_000001 0.58 40 1","SCR_000002 0.66 52 1")))

# ---- extraction: independent verification against the PDF ------------------
x<-context()
for(i in seq_along(x$tables$Target_Study_Verification)){
 r<-x$tables$Target_Study_Verification[[i]];if(!r$screening_id %in% x$included_reports)next
 edit("Target_Study_Verification",i,list(study_design="cross-sectional",source_location="Methods",source_evidence="Synthetic PDF methods section"))
 x<-context();v<-web_b2_verify(con,s,"second",v$project_id,v$version_id,"Target_Study_Verification",x$tables$Target_Study_Verification[[i]]$.row_id,TRUE,"Independent synthetic verification")}
x<-context();rows<-x$tables$Target_Outcome_Verification
for(i in which(vapply(rows,function(r)isTRUE(r$.web_harmonized_result),logical(1)))){
 x<-context();v<-web_b2_verify(con,s,"second",v$project_id,v$version_id,"Target_Outcome_Verification",x$tables$Target_Outcome_Verification[[i]]$.row_id,TRUE,"Independent synthetic verification")}
# Step 4: pool the harmonised outcome, then generate the synthesis outputs.
x<-context();strata<-do.call(base::c,lapply(web_b2_synthesis_catalog(x),function(z)unname(z$strata)))
stopifnot(length(strata)==1L,isTRUE(strata[[1]]$quantitative_candidate))
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__SYNTHESIS_PLAN__","__SYNTHESIS__",
  list(decisions_json=as.character(jsonlite::toJSON(lapply(strata,function(z)list(analysis_group=z$id,mode="QUANTITATIVE_CANDIDATE")),auto_unbox=TRUE))))
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__SYNTHESIS_EXECUTION__","__EXECUTE__",list())
step("finalize_extraction")
x<-context();stopifnot(identical(x$stage,"VERIFIED"))

# ---- risk of bias: AI proposals accepted by the researcher -----------------
step("prepare_risk_of_bias")
step("recommend_risk_of_bias")
x<-context();print(table(vapply(x$tables$Overall_Review %||b2% list(),function(r)as.character(r$rob_tool %||b2% ""),character(1))))
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__ROB_ACCEPT_AI__","__ALL_PENDING__",list(confirm="yes"))
step("finalize_evidence");stopifnot(identical(context()$stage,"READY"))
x<-context()
stopifnot(all(vapply(x$tables$Overall_Review,function(r)nzchar(as.character(r$author_final_overall_judgement %||b2% "")),logical(1))))
unmatched<-file.path(recordings,"unmatched")
stopifnot(!dir.exists(unmatched)||!length(list.files(unmatched)))
if(live){u<-lapply(list.files(file.path(recordings,"responses"),full.names=TRUE),function(f)
  jsonlite::fromJSON(jsonlite::read_json(f)$body)$usage)
 cat("Live AI check: ",length(u)," calls, ",sum(vapply(u,function(z)z$input_tokens,numeric(1)))," input and ",
  sum(vapply(u,function(z)z$output_tokens,numeric(1)))," output tokens; recordings in ",recordings,"\n",sep="")}
cat("PASS: B2 evidence stages with",if(live)"live" else "replayed","AI responses: AI screening, Human Reviewer 2 Excel, AI full-text eligibility,",
  "AI extraction with group links, PDF result discovery, harmonisation, independent verification, AI risk of bias\n")
web_science_settings<-original_science
DBI::dbDisconnect(con)
