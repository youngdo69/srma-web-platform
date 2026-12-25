# Prognostic factor evidence stages where one study gives overall survival only
# as a Kaplan-Meier curve with numbers at risk. The AI steps are answered by
# recorded responses: AI screening, full-text eligibility, AI extraction that
# reads the curve points and the risk table (or copies a reported hazard
# ratio), PDF result discovery, harmonisation to HR, independent verification
# (the curve is checked before it can be verified), and R/26 rebuilding the
# hazard ratio from the curve (Guyot 2012 + Cox model).
#
#   Test-SRMA-NMA.ps1 -Tests b2_ai_replay_km                     replay (no network, no cost)
#   Test-SRMA-NMA.ps1 -Tests "b2_ai_replay_km --live"            live AI check (paid)
#   Test-SRMA-NMA.ps1 -Tests "b2_ai_replay_km --live --update"   replace the recordings
# Synthetic review and PDFs in web/tests/fixtures/ai_replay_km (make_pdfs.R).
source("web/load.R");source("web/tests/fixture.R")
fixture<-normalizePath("web/tests/fixtures/ai_replay_km")
flags<-commandArgs(TRUE);live<-"--live" %in% flags;update<-"--update" %in% flags
stopifnot(!update||live)
mode<-if(live)"record" else "replay"
recordings<-if(live && !update)tempfile("ai-live-") else file.path(fixture,"recordings")
if(update)unlink(recordings,recursive=TRUE)

# ---- local AI stand-in ----------------------------------------------------
source("web/tests/ai_replay_start.R");replay<-ai_replay_start(recordings,mode)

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
# The two SYN-1 survival cohorts are kept; the hip surgery trial is excluded.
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
pdf_of<-c(SCR_000001="SYN_K1.pdf",SCR_000002="SYN_K2.pdf",SCR_000003="SYN_K3.pdf")
study_of<-c(SCR_000001="Curvewright 2021",SCR_000002="Hazardson 2022",SCR_000003="Crossley 2020")
x<-context();rows<-x$tables$Author_Final_Review
fulltext<-vapply(rows,function(r)as.character(r$screening_id),character(1))
stopifnot(all(c("SCR_000001","SCR_000002") %in% fulltext),all(fulltext %in% names(pdf_of)))
for(i in seq_along(rows)){id<-rows[[i]]$screening_id;p<-file.path(upload_root,paste0(id,".pdf"));file.copy(file.path(fixture,"pdfs",pdf_of[[id]]),p,overwrite=TRUE)
 x<-context();v<-web_b2_upload(con,s,actor,v$project_id,v$version_id,x$tables$Author_Final_Review[[i]]$.row_id,
  data.frame(name=paste0(id,".pdf"),datapath=p,size=file.info(p)$size),upload_root)}
step("register_fulltext")
step("recommend_eligibility")
x<-context();ai<-x$tables$AI_Eligibility
ai_decision<-setNames(vapply(ai,function(r)as.character(r$agent_decision),character(1)),vapply(ai,`[[`,character(1),"screening_id"))
print(ai_decision)
# SYN_K3 is cross-sectional with no follow-up.
stopifnot(setequal(names(ai_decision),fulltext),
  !"SCR_000003" %in% fulltext||identical(ai_decision[["SCR_000003"]],"Exclude"))
x<-context();rows<-x$tables$Author_Final_Review
for(i in seq_along(rows)){id<-rows[[i]]$screening_id;inc<-id!="SCR_000003"
 edit("Author_Final_Review",i,list(author_final_decision=if(inc)"Include" else "Exclude",
  author_final_exclusion_reason=if(inc)"" else "No follow-up for survival",
  author_notes="Synthetic full-text review",study_id=study_of[[id]]))}
step("finalize_included_studies");stopifnot(length(context()$included_reports)==2L)

# ---- extraction: AI reads the curve or copies the hazard ratio -------------
step("prepare_extraction")
step("recommend_extraction")
x<-context();ao<-x$tables$AI_outcome_data
val<-function(r,k)trimws(as.character(r[[k]] %||% ""))
pnum<-function(v){z<-suppressWarnings(as.numeric(gsub("[^0-9.]","",v)));if(length(z)==1L&&is.finite(z))format(z) else "NA"}
km_keys<-c("km_intervention_points","km_comparator_points","km_intervention_at_risk","km_comparator_at_risk")
for(r in ao)cat(val(r,"screening_id"),"|",val(r,"data_type"),"|",val(r,"effect_measure"),val(r,"effect_estimate"),
  val(r,"lower_ci"),val(r,"upper_ci"),"| adjusted:",val(r,"adjusted"),"| time:",val(r,"km_time_unit"),"\n",
  paste0("   ",km_keys,": ",vapply(km_keys,function(k)val(r,k),character(1)),collapse="\n"),"\n")
k1<-Filter(function(r)val(r,"screening_id")=="SCR_000001"&&val(r,"data_type")=="km_curve",ao)
k2<-Filter(function(r)val(r,"screening_id")=="SCR_000002"&&toupper(val(r,"effect_measure"))=="HR",ao)
# SYN_K1: the curve points and the risk table are read (no estimate is
# invented); SYN_K2: the reported unadjusted HR is copied.
stopifnot(length(k1)>=1L,all(nzchar(vapply(km_keys,function(k)val(k1[[1]],k),character(1)))),
  !nzchar(val(k1[[1]],"effect_estimate")),
  length(k2)>=1L,identical(pnum(val(k2[[1]],"effect_estimate")),"1.62"),
  identical(pnum(val(k2[[1]],"lower_ci")),"1.05"),identical(pnum(val(k2[[1]],"upper_ci")),"2.49"),
  !any(grepl("^SCR_000003",vapply(ao,val,character(1),"screening_id"))))
kme<-new.env();sys.source("R/utils/km_reconstruction.R",envir=kme)
risk<-kme$km_parse_pairs(val(k1[[1]],"km_intervention_at_risk"))
print(risk);stopifnot(nrow(risk)>=5L)
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__FINAL_STUDY_SELECTION__","__FINAL_STUDIES__",
  list(study_ids_json=as.character(jsonlite::toJSON(unname(study_of[1:2])))))
step("discover_pdf_results")

# ---- extraction: choose and harmonise the analysed results ------------------
x<-context();groups<-web_b2_result_group_lookup(x)
hr_src<-function(g)Filter(function(r)identical(tolower(val(r,"data_type")),"km_curve")||
  (toupper(val(r,"effect_measure"))=="HR"&&nzchar(val(r,"effect_estimate"))),g$sources)
print(vapply(groups,function(g)paste(g$screening_id,"|",g$result_kind %||% "","|",g$reported_name,"|",length(hr_src(g))),character(1)))
# One overall survival result per study, each with a hazard ratio source.
# Survival results first; a Kaplan-Meier row may also sit in a result the AI
# labelled "binary" (deaths), which still takes HR.
pick<-Filter(function(g)length(hr_src(g))>=1L,groups)
pick<-pick[order(!vapply(pick,function(g)identical(g$result_kind,"time_to_event"),logical(1)))]
pick<-pick[!duplicated(vapply(pick,`[[`,character(1),"screening_id"))]
stopifnot(length(pick)==2L,setequal(vapply(pick,`[[`,character(1),"screening_id"),c("SCR_000001","SCR_000002")))
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__RESULT_INVENTORY_SELECTION__","__RESULT_GROUPS__",
  list(result_group_ids_json=as.character(jsonlite::toJSON(unname(vapply(pick,`[[`,character(1),"id"))))))
x<-context();chosen<-web_b2_result_selected_groups(x)
measure<-vapply(chosen,function(g)web_b2_resolve_effect_measure(g,hr_src(g)[[1]]$.row_id)$measure,character(1))
print(measure);stopifnot(all(measure=="HR"))
mappings<-lapply(names(chosen),function(id){g<-chosen[[id]];src<-hr_src(g)
  list(group_id=id,source_row_id=src[[1]]$.row_id,final_name="Overall survival",
    final_definition="Death from any cause, high versus low preoperative plasma SYN-1",
    analysis_window="Up to 36 months",effect_measure="HR",meta_analysis_role="Primary",parent_analysis_group="")})
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__HUMAN_OUTCOME_HARMONIZATION__","__HARMONIZATION__",
  list(mappings_json=as.character(jsonlite::toJSON(mappings,auto_unbox=TRUE))))
x<-context();hm<-Filter(function(r)isTRUE(r$.web_harmonized_result),x$tables$Target_Outcome_Verification)
print(vapply(hm,function(r)paste(r$screening_id,r$data_type,r$effect_measure %||% "",r$effect_estimate %||% "",r$value_status),character(1)))
h1<-Filter(function(r)r$screening_id=="SCR_000001",hm);h2<-Filter(function(r)r$screening_id=="SCR_000002",hm)
stopifnot(length(hm)==2L,identical(h1[[1]]$data_type,"km_curve"),nzchar(val(h1[[1]],"km_intervention_points")),
  identical(pnum(val(h2[[1]],"effect_estimate")),"1.62"))

# ---- extraction: independent verification against the PDF ------------------
x<-context()
for(i in seq_along(x$tables$Target_Study_Verification)){
 r<-x$tables$Target_Study_Verification[[i]];if(!r$screening_id %in% x$included_reports)next
 edit("Target_Study_Verification",i,list(study_design="cohort",source_location="Methods",source_evidence="Synthetic PDF methods section"))
 x<-context();v<-web_b2_verify(con,s,"second",v$project_id,v$version_id,"Target_Study_Verification",x$tables$Target_Study_Verification[[i]]$.row_id,TRUE,"Independent synthetic verification")}
# The curve is checked (overlay and risk table) before it can be verified.
x<-context();h1<-Filter(function(r)isTRUE(r$.web_harmonized_result)&&r$screening_id=="SCR_000001",x$tables$Target_Outcome_Verification)[[1]]
chk<-web_b2_km_check(h1,getwd());cat("KM check:",chk$status,"-",chk$message,"\n");stopifnot(isTRUE(chk$ok))
rows<-x$tables$Target_Outcome_Verification
for(i in which(vapply(rows,function(r)isTRUE(r$.web_harmonized_result),logical(1)))){
 x<-context();v<-web_b2_verify(con,s,"second",v$project_id,v$version_id,"Target_Outcome_Verification",x$tables$Target_Outcome_Verification[[i]]$.row_id,TRUE,"Independent synthetic verification")}
x<-context();hm<-Filter(function(r)isTRUE(r$.web_harmonized_result),x$tables$Target_Outcome_Verification)
summ<-vapply(hm,web_b2_verified_numerical_summary,character(1));print(summ)
stopifnot(any(grepl("Kaplan-Meier curve with numbers at risk",summ,fixed=TRUE)))
x<-context();strata<-do.call(base::c,lapply(web_b2_synthesis_catalog(x),function(z)unname(z$strata)))
stopifnot(length(strata)==1L,isTRUE(strata[[1]]$quantitative_candidate))
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__SYNTHESIS_PLAN__","__SYNTHESIS__",
  list(decisions_json=as.character(jsonlite::toJSON(lapply(strata,function(z)list(analysis_group=z$id,mode="QUANTITATIVE_CANDIDATE")),auto_unbox=TRUE))))
v<-web_b2_edit(con,s,actor,v$project_id,v$version_id,"__SYNTHESIS_EXECUTION__","__EXECUTE__",list())
step("finalize_extraction")
x<-context();stopifnot(identical(x$stage,"VERIFIED"))
# R/26 rebuilt the SYN_K1 hazard ratio from the read curve; it is close to the
# hazard ratio of the simulated individual data behind the figure.
ready<-list.files(web_b2_context(con,s,actor,v$project_id,v$version_id)$version$root,
  "^meta_analysis_ready_.*[.]csv$",recursive=TRUE,full.names=TRUE)
stopifnot(length(ready)==1L)
rd<-utils::read.csv(ready,stringsAsFactors=FALSE);rd<-rd[order(rd$screening_id),]
print(rd[,intersect(c("screening_id","meta_input_type","final_effect_measure","final_effect_estimate","final_lower_ci",
  "final_upper_ci","effect_source","km_status"),names(rd))])
truth<-utils::read.csv(file.path(fixture,"k1_truth.csv"),stringsAsFactors=FALSE)
true_hr<-exp(unname(stats::coef(survival::coxph(survival::Surv(time,event)~I(group=="high"),data=truth))))
cat(sprintf("SYN_K1 rebuilt HR %.3f; HR of the simulated data %.3f\n",rd$final_effect_estimate[1],true_hr))
stopifnot(all(rd$final_effect_measure=="HR"),identical(rd$effect_source[1],"KM_RECONSTRUCTED"),
  rd$km_status[1] %in% c("PASS","WARN"),abs(log(rd$final_effect_estimate[1]/true_hr))<log(1.2),
  rd$final_lower_ci[1]<true_hr,rd$final_upper_ci[1]>true_hr,
  is.na(rd$effect_source[2])||!nzchar(rd$effect_source[2]),isTRUE(all.equal(rd$final_effect_estimate[2],1.62)))
unmatched<-file.path(recordings,"unmatched")
stopifnot(!dir.exists(unmatched)||!length(list.files(unmatched)))
if(live){u<-lapply(list.files(file.path(recordings,"responses"),full.names=TRUE),function(f)
  jsonlite::fromJSON(jsonlite::read_json(f)$body)$usage)
 cat("Live AI check: ",length(u)," calls, ",sum(vapply(u,function(z)z$input_tokens,numeric(1)))," input and ",
  sum(vapply(u,function(z)z$output_tokens,numeric(1)))," output tokens; recordings in ",recordings,"\n",sep="")}
cat("PASS: Kaplan-Meier evidence stages with",if(live)"live" else "replayed","AI responses: AI screening, AI full-text eligibility,",
  "AI curve and risk table reading, PDF result discovery, HR harmonisation, curve check and verification, R/26 rebuilt HR\n")
web_science_settings<-original_science
replay$stop()
DBI::dbDisconnect(con)
