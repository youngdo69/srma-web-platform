# QUIPS in the Web steps (2026-12-25): judgement choices, finalization exports,
# Final QC design-tool check, the Methods sentence and GRADE starting at High
# for prognostic factor reviews. Project-neutral fixture.
if (dir.exists("web/.library")) .libPaths(c(normalizePath("web/.library"), .libPaths()))
source("web/load.R")
source("web/qc/runtime.R", encoding = "UTF-8")
stopifnot(identical(web_b2_rob_vocabulary("QUIPS (2013)"), c("Low", "Moderate", "High")),
  identical(web_b2_rob_vocabulary("ROBINS-I (2016)"), c("Low", "Moderate", "Serious", "Critical", "No information")),
  identical(web_b2_rob_vocabulary("RoB 2 (2019)"), c("Low", "Some concerns", "High")))
ui <- paste(readLines("web/ui/evidence.R", warn = FALSE), collapse = "\n")
stopifnot(grepl('if(grepl("^QUIPS",as.character(a$rob_tool %||b2% ""),ignore.case=TRUE))\n     c("Low","Moderate","High") else', ui, fixed = TRUE))
ad <- paste(readLines("web/adapter/evidence.R", warn = FALSE), collapse = "\n")
stopifnot(grepl('"quadas_domains","quips_domains")', ad, fixed = TRUE),
  grepl('e$validate_tool_domains(final,"QUIPS",e$quips_domains)', ad, fixed = TRUE))

# Configured tool sentences and design mapping.
quips_text <- "Quality In Prognosis Studies (QUIPS) tool, with particular attention to confounding and attrition."
stopifnot(identical(srma_qc_adaptive_tool(quips_text), "QUIPS"), identical(srma_qc_adaptive_tool("QUIPS"), "QUIPS"),
  identical(srma_qc_adaptive_tool("ROBINS-I"), "ROBINS_I"))
rob_cfg <- list(randomized_trials = "Cochrane Risk of Bias 2 tool", nonrandomized_studies = quips_text)
stopifnot(identical(srma_qc_adaptive_prognostic(c("NRSI", "OTHER_DESIGN", "RCT", "DTA", ""), rob_cfg),
    c("PROGNOSTIC", "PROGNOSTIC", "RCT", "DTA", "")),
  identical(srma_qc_adaptive_prognostic(c("NRSI", "RCT"), list(randomized_trials = "QUIPS", nonrandomized_studies = "QUIPS")),
    c("PROGNOSTIC", "PROGNOSTIC")),
  identical(srma_qc_adaptive_prognostic(c("NRSI", "OTHER_DESIGN"), list(nonrandomized_studies = "ROBINS-I")),
    c("NRSI", "OTHER_DESIGN")))

# Final QC: a verified cohort assessed with QUIPS passes; ROBINS-I conflicts.
local({
  srma_qc_ai <- function(...) stop("Unexpected AI call")
  sha <- strrep("a", 64L)
  verified_row <- list(outcome_row_id = "row", data_type = "time_to_event", outcome_definition = "Death from any cause",
    timepoint = "5 years", verification_status = "Verified", .verified_by = "second reviewer")
  plan <- list(outcome = "Mortality", timepoint = "5 years", definition = "Death from any cause",
    population = "Eligible participants", row_ids = list("row"), effect_measure = "HR")
  a <- list(stage = "APPROVED", evidence_version = "e", plan = plan,
    result = list(contract = "web-analysis-v1", status = "PASS", included_rows = list("row"),
      summary = list(effect_measure = "HR"), consistency = list(status = "PASS"),
      job_id = "job", project_version = "plan", evidence_version = "e"),
    result_review = list(gate_id = "gate"))
  e <- list(final_study_selection = list(status = "HUMAN_CONFIRMED", study_ids = list("study")), tables = list(
    Author_Final_Review = list(list(study_id = "study", screening_id = "paper", .pdf_sha256 = sha, .pdf_relative = "paper.pdf")),
    Target_Study_Verification = list(list(study_id = "study", screening_id = "paper", source_location = "p. 2",
      .pdf_sha256 = sha, verification_status = "Verified", .verified_by = "second reviewer",
      study_design = "Retrospective cohort study")),
    Target_Outcome_Verification = list(verified_row),
    Overall_Review = list(list(screening_id = "paper", .actor = "reviewer", author_final_overall_judgement = "Moderate",
      author_final_overall_rationale = "Source informed judgment", rob_tool = "QUIPS (2013)"))))
  links <- list(rob = list(approval = "APPROVED", stage = "VERIFIED_SOURCE"))
  cfg <- list(eligibility = list(study_designs = list(include = list("Retrospective cohort study", "Multicentre registry"))),
    risk_of_bias = rob_cfg, certainty_of_evidence = list(framework = "GRADE adapted for prognostic factor evidence."))
  x <- list(evidence_version = "e", source = list(route = "QUANTITATIVE", project_version = "e", analyses = list(result = a),
    research_question = list(outcomes = list(primary = list("Mortality")))))
  adapt <- function() {
    x$source_sha256 <- web_c2_hash(x$source)
    srma_qc_adaptive_context(x, e, cfg, list(paper.pdf = sha), TRUE, TRUE, TRUE, links, TRUE, TRUE, "result", list(), NULL)
  }
  rob_blockers <- function(r) grep("ROB", unlist(r$blockers), value = TRUE)
  for (review_type in list(NULL, "prognostic")) {
    cfg$review_type <- review_type
    run <- adapt()
    s <- run$rob$studies[[1L]]
    stopifnot(identical(s$design, "PROGNOSTIC"), identical(s$tool, "QUIPS"), identical(s$status, "PASS"),
      !length(rob_blockers(run)))
  }
  e$tables$Overall_Review[[1L]]$rob_tool <- "ROBINS-I (2016)"
  stopifnot("ADAPTIVE_STUDY_DESIGN_OR_ROB_CONFLICT" %in% unlist(adapt()$blockers))
  e$tables$Overall_Review[[1L]]$rob_tool <- "QUIPS (2013)"
  cfg$risk_of_bias$nonrandomized_studies <- "ROBINS-I"
  stopifnot(!identical(adapt()$rob$studies[[1L]]$design, "PROGNOSTIC"))
})

# Methods sentence.
g <- list(analyses = list(), evidence = list(tables = list(Overall_Review = list(list(rob_tool = "QUIPS (2013)")))))
stopifnot(grepl(paste0("Risk of bias was assessed with QUIPS (2013) for the association between the prognostic factor and each outcome, ",
  "in six domains (study participation, study attrition, prognostic factor measurement, outcome measurement, study confounding, ",
  "and statistical analysis and reporting);"), web_c2_9b_rob_certainty_methods(g), fixed = TRUE))

# GRADE for prognostic factors starts High.
stopifnot(web_pc_prognostic_review(list(research_question = list(framework = "PICOTS for prognostic factor reviews"))),
  web_pc_prognostic_review(list(risk_of_bias = list(nonrandomized_studies = quips_text))),
  !web_pc_prognostic_review(list(research_question = list(framework = "PICO"), risk_of_bias = list(nonrandomized_studies = "ROBINS-I"))),
  !web_pc_prognostic_review(NULL))
pc <- paste(readLines("web/R/protocol_certainty.R", warn = FALSE), collapse = "\n")
stopifnot(grepl("start = if (prognostic || as.character(s$effect_measure)", pc, fixed = TRUE),
  grepl("certainty = web_certainty_latest(con, project_id, version_id), prognostic = prognostic)", pc, fixed = TRUE))
note <- "This is a prognostic factor review: the association of the prognostic factor with each outcome starts High, also from cohort studies (GRADE for prognostic factors)."
pcu <- paste(readLines("web/ui/protocol_certainty.R", warn = FALSE), collapse = "\n")
ko <- jsonlite::fromJSON("web/ui/i18n_ko.json", simplifyVector = FALSE)$exact
stopifnot(grepl(note, pcu, fixed = TRUE), note %in% names(ko))
cat("quips_web: PASS\n")
