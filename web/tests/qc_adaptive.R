source("web/load.R")
source("web/qc/runtime.R",encoding="UTF-8")

local({
  srma_qc_ai<-function(...)stop("Unexpected AI call")
  sha<-strrep("a",64L)
  verified_row<-list(outcome_row_id="row",data_type="dichotomous",outcome_definition="New event",
    timepoint="6 months",verification_status="Verified",.verified_by="second reviewer")
  review<-list(status="HUMAN_CONFIRMED",study_ids=list("study"))
  plan<-list(outcome="Event",timepoint="6 months",definition="New event",population="Eligible participants",
    row_ids=list("row"),effect_measure="RR")
  a<-list(stage="APPROVED",evidence_version="e",plan=plan,
    result=list(contract="web-analysis-v1",status="PASS",included_rows=list("row"),
      summary=list(effect_measure="RR"),consistency=list(status="PASS"),
      job_id="job",project_version="plan",evidence_version="e"),
    result_review=list(gate_id="gate"))
  n<-list(common_variable="Recovery",analysis_group="q",timepoint="12 months",route="NARRATIVE")
  e<-list(final_study_selection=review,.synthesis_execution_fresh=TRUE,
    synthesis_plan=list(status="HUMAN_CONFIRMED",actor="author",at="saved",
      decisions=list(list(analysis_group="q",mode="NARRATIVE"))),
    synthesis_execution=list(sets=list(n)),tables=list(
      Author_Final_Review=list(list(study_id="study",screening_id="paper",.pdf_sha256=sha,.pdf_relative="paper.pdf")),
      Target_Study_Verification=list(list(study_id="study",screening_id="paper",source_location="p. 2",
        .pdf_sha256=sha,verification_status="Verified",.verified_by="second reviewer",study_design="NRSI")),
      Target_Outcome_Verification=list(verified_row),
      Overall_Review=list(list(screening_id="paper",.actor="reviewer",
        author_final_overall_judgement="Moderate",author_final_overall_rationale="Source informed judgment",
        rob_tool="ROBINS-I (2016)"))))
  links<-list(rob=list(approval="APPROVED",stage="VERIFIED_SOURCE"))
  cfg<-list(eligibility=list(study_designs=list(include=list("RCT","NRSI"))),
    risk_of_bias=list(randomized_trials="RoB 2",nonrandomized_studies="ROBINS-I"),
    certainty_of_evidence=list(framework="GRADE"))
  x<-list(evidence_version="e",source=list(route="QUANTITATIVE",project_version="e",analyses=list(result=a),
    research_question=list(outcomes=list(primary=list("Event")))))
  bind<-function()x$source_sha256<<-web_c2_hash(x$source)
  adapt<-function(ids="result",inspected=list(),manifest=list(paper.pdf=sha)) {
    bind()
    srma_qc_adaptive_context(x,e,cfg,manifest,TRUE,TRUE,TRUE,links,
      TRUE,TRUE,ids,inspected,NULL)
  }
  run<-adapt()
  stopifnot(setequal(unlist(run$profiles),c("CORE","PAIRWISE_META","NARRATIVE_SWIM")),
    identical(run$methods[[1L]]$validation$status,"PASS"),
    identical(run$rob$studies[[1L]]$tool,"ROBINS_I"),
    identical(run$rob$studies[[1L]]$approval,"APPROVED"),
    identical(run$reporting$SWiM$coverage$grouping$status,"PASS"),
    identical(run$reporting$SWiM$status,"NOT_ASSESSED"),
    identical(run$reporting[["PRISMA-NMA"]]$status,"NOT_APPLICABLE"),
    isTRUE(run$certainty_required),!length(run$blockers),
    identical(web_c2_hash(run),web_c2_hash(web_parse(as.character(web_json(run))))))
  unbound<-adapt(character(),manifest=list(paper.pdf=strrep("b",64L)))
  stopifnot(identical(unbound$methods[[1L]]$validation$status,"NOT_ASSESSED"),
    identical(unbound$rob$studies[[1L]]$status,"NOT_ASSESSED"))
  cfg$risk_of_bias$nonrandomized_studies<-"RoB 2"
  stopifnot("ADAPTIVE_STUDY_DESIGN_OR_ROB_CONFLICT" %in% unlist(adapt()$blockers))
  cfg$risk_of_bias$nonrandomized_studies<-"ROBINS-I"
  e$tables$Overall_Review[[1L]]$rob_tool<-"RoB 2"
  stopifnot("ADAPTIVE_STUDY_DESIGN_OR_ROB_CONFLICT" %in% unlist(adapt()$blockers))
  e$tables$Target_Study_Verification[[1L]]$study_design<-"RCT"
  stopifnot(identical(adapt()$rob$studies[[1L]]$tool,"ROB2"))
  e$tables$Target_Study_Verification[[1L]]$study_design<-"cluster randomized trial"
  cfg$eligibility$study_designs$include<-list("cluster randomized trial")
  stopifnot(identical(adapt()$rob$studies[[1L]]$tool,"ROB2_CLUSTER"),
    "ADAPTIVE_ROB_VALIDATOR_UNAVAILABLE" %in% unlist(adapt()$blockers))
  e$tables$Target_Outcome_Verification[[1L]]$data_type<-"continuous"
  stopifnot("ADAPTIVE_OUTCOME_CONFLICT" %in% unlist(adapt()$blockers))
  e$tables$Target_Outcome_Verification[[1L]]<-verified_row
  x$source$route<-"QUANTITATIVE"
  x$source$analyses$result$result$analysis_profile<-"NMA"
  net<-adapt(inspected=list(list(family="r40",status="PASS")))
  stopifnot(!"PAIRWISE_META" %in% unlist(net$profiles),
    "ADAPTIVE_METHOD_VALIDATOR_UNAVAILABLE" %in% unlist(net$blockers),
    identical(net$reporting[["PRISMA-NMA"]]$status,"NOT_ASSESSED"),
    identical(net$r40$status,"NOT_ASSESSED"),isTRUE(net$r40$registered_generic_proof))
  x$source$route<-"IPD"
  x$source$analyses$result$result$analysis_profile<-"IPD_SURVIVAL"
  x$source$analyses$result$result$ipd_origin<-"reconstructed KM"
  ipd<-adapt()
  stopifnot(identical(ipd$reporting[["PRISMA-IPD original data access"]]$status,"NOT_APPLICABLE"),
    identical(ipd$r40$execution_path,"NO_APPROVED_SPECIALIZED_WORKER_ROUTE"))
  x$source$protocol<-list(risk_of_bias=list(applicable=FALSE,rationale="Approved review scope"))
  stopifnot(identical(adapt()$rob$overall$status,"NOT_APPLICABLE"))

  q<-list(status="BLOCKED",checks=list(srma_qc_issue("C03","BLOCKED","Saved finding")),
    ai=list(checks=list(srma_qc_issue("C05","NOT_ASSESSED","R/40 evidence missing"))))
  preserved<-web_c2_hash(q)
  result<-srma_qc_submission_evaluate(x,q,list(links=links,meta=list(),adaptive=adapt()))
  stopifnot(all(c("C03","R40_REQUIRED_RESULT_PENDING","ADAPTIVE_METHOD_VALIDATOR_UNAVAILABLE") %in%
    unlist(result$blockers)),identical(web_c2_hash(q),preserved))

  con<-DBI::dbConnect(RSQLite::SQLite(),":memory:")
  on.exit(DBI::dbDisconnect(con),add=TRUE)
  for(sql in c(
    "CREATE TABLE analysis_versions(version_id,project_id,evidence_version_id,parent_version_id,source_job_id,stage,plan_sha256)",
    "CREATE TABLE jobs(id,version_id,project_id,state)",
    "CREATE TABLE gates(id,version_id,project_id,gate_type,status,decision,reviewer_id,decided_at)",
    "INSERT INTO jobs VALUES('job','plan','p','COMPLETE')",
    "INSERT INTO gates VALUES('gate','registered','p','analysis_results','APPROVED','APPROVED','reviewer','now')"))
    DBI::dbExecute(con,sql)
  web_exec(con,"INSERT INTO analysis_versions VALUES('result','p','e','registered','job','APPROVED',?h),
    ('registered','p','e','plan','job','RESULT',?h),('foreign','q','e','registered','job','APPROVED',?h)",
    h=web_c1_hash(plan))
  x$source$analyses<-list(result=a,foreign=a)
  stopifnot(identical(srma_qc_adaptive_analysis_ids(con,"p",x),"result"))
  x$source$analyses$result$result$project_version<-"unrelated"
  stopifnot(!length(srma_qc_adaptive_analysis_ids(con,"p",x)))
  cat("Adaptive methods, reporting, RoB, outcome checks and protected submission PASS\n")
})
