# Synthetic network fixture project for the NMA service test and the demo app
# (web/tests/fixtures/nma_demo_app.R). Synthetic numbers; not clinical data.
#
# Labelled test seam (one function only): web_c1_evidence normally proves that
# the study data came through the full screening/extraction/risk-of-bias
# workflow, which now needs the AI screening provider. Here it returns a fixed
# context for this real imported project version, recorded as READY.
# Everything after it is real. Never sourced by the app itself.
nma_fixture_project <- function(con, s, actor, timepoints = "8 weeks") {
  f <- web_fixture(tempfile("nma-source-"), "nma-synthetic")
  put <- function(d, rel) { p <- file.path(f, rel); dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(d, p, row.names = FALSE, na = "") }
  # Four studies; STUDY_4 has three arms reported as two rows sharing one placebo arm.
  rows <- data.frame(outcome_row_id = paste0("R", 1:5), study_id = c("STUDY_1", "STUDY_2", "STUDY_3", "STUDY_4", "STUDY_4"),
    screening_id = c("S1", "S2", "S3", "S4", "S4"), meta_input_type = "raw_dichotomous", final_effect_measure = "OR",
    final_intervention_events = c(12, 15, 14, 11, 16), final_intervention_total = 50,
    final_comparator_events = c(8, 9, 12, 7, 7), final_comparator_total = 50,
    final_intervention_mean = "", final_intervention_sd = "", final_intervention_n = "", final_comparator_mean = "",
    final_comparator_sd = "", final_comparator_n = "", final_effect_estimate = "", final_lower_ci = "", final_upper_ci = "",
    final_source_location = "Synthetic table 2", outcome_name = "Synthetic response", final_timepoint = timepoints,
    harmonized_analysis_window = if (length(unique(timepoints)) == 1L) timepoints[[1]] else "", design_class = "randomized trial", stringsAsFactors = FALSE)
  put(rows, "data/processed/meta_analysis_ready/meta_analysis_ready_response.csv")
  put(data.frame(analysis_group = "response", dataset_file = "meta_analysis_ready_response.csv", effect_measure = "OR",
    meta_analysis_role = "primary", study_count = 4, outcome = "Synthetic response", timepoint = "8 weeks"),
    "data/processed/meta_analysis_ready/meta_analysis_manifest.csv")
  put(data.frame(screening_id = paste0("S", 1:4), intervention_or_exposure = c("Drug A", "Drug B", "Drug A", "Drug A"),
    comparator = c("Placebo", "Placebo", "Drug B", "Placebo"), study_design = "randomized trial",
    analysis_population = "Synthetic adults", follow_up = "8 weeks", country = "Synthetic"),
    "data/processed/extraction/study_characteristics_agent.csv")
  put(data.frame(screening_id = paste0("S", 1:4), overall = "Low"), "results/risk_of_bias/rob_final_combined.csv")
  v <- web_import_project(con, s, actor, "local-workspace", f, configuration_only = TRUE)
  web_exec(con, "INSERT INTO evidence_versions VALUES(?v,?p,?v,'READY',NULL,?a,?t)", v = v$version_id, p = v$project_id, a = actor, t = web_now())
  verified <- lapply(seq_len(nrow(rows)), function(i) list(outcome_row_id = rows$outcome_row_id[i], screening_id = rows$screening_id[i],
    study_id = rows$study_id[i], .verified_by = "second", verification_status = "Verified", human_include_in_planned_analysis = "Yes"))
  web_c1_evidence <- function(con, settings, actor, project_id, version_id, current = TRUE) {
    web_assert(identical(version_id, v$version_id), "Use the exact Human-approved analysis-ready evidence version.", "USER_ACTION_REQUIRED")
    if (current) web_c1_current(con, project_id, version_id)
    list(version = web_version_root(con, settings, actor, project_id, version_id), row = list(stage = "READY"),
      packet = list(tables = list(Target_Outcome_Verification = verified), included_reports = as.list(paste0("S", 1:4))))
  }
  assign("web_c1_evidence", web_c1_evidence, envir = globalenv())
  list(v = v, rows = rows)
}
