# Correlation-coefficient (COR) meta-analysis through the canonical engine
# (R/26 helpers, R/27, R/28, R/28B, R/36). Run with the scientific runtime.
#
# The study rows are test fixtures, not published data. What is checked:
# 1. R/26 recognises the data type and the measure aliases.
# 2. R/27 equals metafor run directly: Fisher's z ("ZCOR"), REML,
#    Knapp-Hartung, back-transformed with tanh; no P value.
# 3. Invalid rows (|r| >= 1, N < 4) stop the analysis instead of being pooled.
# 4. Leave-one-out is on the r scale; Egger's test is applicable (the z SE
#    depends only on N); studies get the Hoy tool for their single estimate.
.libPaths(c(file.path(getwd(), "renv/library/windows/R-4.6/x86_64-w64-mingw32"), .libPaths()))
suppressPackageStartupMessages(library(metafor))
engine <- getwd()

# 1. R/26 vocabulary.
exprs <- parse("R/26_finalize_human_verified_extraction.R", keep.source = FALSE)
r26 <- new.env()
for (e in exprs) {
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && is.name(e[[2]]) &&
      as.character(e[[2]]) %in% c("clean_text", "safe_chr", "normalize_effect_measure", "normalize_data_type"))
    eval(e, r26)
}
stopifnot(
  identical(r26$normalize_data_type(c("correlation", "Correlation coefficient", "Pearson correlation",
    "single_mean", "continuous")),
    c("correlation", "correlation", "correlation", "single_mean", "continuous")),
  identical(unname(vapply(c("COR", "ZCOR", "r", "Correlation", "Pearson r", "MD"),
    r26$normalize_effect_measure, character(1))), c("COR", "COR", "COR", "COR", "COR", "MD")))

source("web/R/core.R")
source("web/tests/fixture.R")
root <- web_fixture(tempfile("cor-"))
dir.create(file.path(root, "R/utils"), recursive = TRUE)
file.copy(list.files(file.path(engine, "R/utils"), full.names = TRUE), file.path(root, "R/utils"))
ready <- file.path(root, "data/processed/meta_analysis_ready")
dir.create(ready, recursive = TRUE)

cors <- data.frame(study = paste("Correlation study", LETTERS[1:6]),
  r = c(-0.32, -0.18, -0.41, 0.05, -0.27, -0.22), n = c(120, 85, 240, 60, 150, 98),
  stringsAsFactors = FALSE)
bad <- data.frame(study = c("Bad A", "Bad B"), r = c(0.4, 1), n = c(50, 40), stringsAsFactors = FALSE)

base <- function(prefix, n, outcome) data.frame(
  outcome_row_id = paste0(prefix, seq_len(n)), screening_id = paste0(prefix, "S", seq_len(n)),
  outcome_name = outcome, meta_analysis_role = "primary", final_study_design = "Cross-sectional",
  final_data_type = "correlation", meta_input_type = "raw_correlation", final_effect_measure = "COR",
  stringsAsFactors = FALSE)
rows <- function(d, prefix, outcome) cbind(base(prefix, nrow(d), outcome),
  study_id = d$study, study_label = d$study, final_effect_estimate = d$r, final_intervention_n = d$n)
files <- c("meta_analysis_ready_cor.csv", "meta_analysis_ready_bad.csv")
utils::write.csv(rows(cors, "c", "Vitamin D and HbA1c"), file.path(ready, files[1]), row.names = FALSE)
utils::write.csv(rows(bad, "b", "Invalid r"), file.path(ready, files[2]), row.names = FALSE)
utils::write.csv(data.frame(
  analysis_group = c("primary__Vitamin D and HbA1c", "primary__Invalid r"),
  meta_analysis_role = "primary", study_count = c(6, 2), effect_measure = "COR",
  dataset_file = normalizePath(file.path(ready, files))),
  file.path(ready, "meta_analysis_manifest.csv"), row.names = FALSE)

old <- setwd(root)
run <- function(script) sys.source(file.path(engine, "R", script), new.env(parent = globalenv()))
quiet <- function(script) invisible(utils::capture.output(run(script)))
quiet("27_run_universal_meta_analysis.R")
close <- function(a, b) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-10))

# 2. Exact agreement with metafor on Fisher's z, back-transformed to r.
s <- utils::read.csv("results/meta_analysis/primary_vitamin_d_and_hba1c/meta_analysis_summary.csv",
  stringsAsFactors = FALSE)
ref <- rma(measure = "ZCOR", ri = r, ni = n, data = cors, method = "REML", test = "knha")
pr <- predict(ref)
stopifnot(s$status == "PASS", s$effect_measure == "COR", s$studies == 6, is.na(s$p_value),
  close(s$pooled_effect, tanh(ref$b)), close(s$lower_ci, tanh(ref$ci.lb)),
  close(s$upper_ci, tanh(ref$ci.ub)), close(s$tau2, ref$tau2), close(s$i2, ref$I2),
  close(s$q, ref$QE), close(s$prediction_lower, tanh(pr$pi.lb)),
  close(s$prediction_upper, tanh(pr$pi.ub)))
st <- utils::read.csv("results/meta_analysis/primary_vitamin_d_and_hba1c/study_effects_used.csv")
stopifnot(close(st$study_effect, cors$r))
stopifnot(file.exists("results/meta_analysis/primary_vitamin_d_and_hba1c/forest_plot.png"))

# 3. r = 1 is not a valid correlation input; nothing is pooled.
ex <- utils::read.csv("results/meta_analysis/meta_analysis_execution_summary.csv", stringsAsFactors = FALSE)
b <- ex[ex$analysis_group == "primary__Invalid r", ]
stopifnot(nrow(b) == 1L, b$status == "FAIL")

# 4. Diagnostics and risk of bias.
quiet("28_run_meta_analysis_diagnostics.R")
loo <- utils::read.csv("results/meta_analysis_diagnostics/primary_vitamin_d_and_hba1c/leave_one_out.csv")
stopifnot(nrow(loo) == 6, all(loo$pooled_effect > -0.5 & loo$pooled_effect < 0))
quiet("28B_generate_universal_exploratory_diagnostics.R")
eg <- utils::read.csv("results/meta_analysis_exploratory_diagnostics/primary_vitamin_d_and_hba1c/egger_test.csv")
stopifnot(eg$status != "NOT_APPLICABLE")
Sys.setenv(SRMA_ROB_AGENT_RUN = "false")
quiet("36_generate_risk_of_bias.R")
man <- utils::read.csv("results/risk_of_bias/rob_study_result_manifest.csv", stringsAsFactors = FALSE)
stopifnot(nrow(man) == 8, all(man$study_design_class == "PREVALENCE"),
  all(man$rob_tool == "Hoy prevalence (2012)"))
setwd(old)
cat(sprintf("correlation_engine: PASS (r %.3f, 95%% CI %.3f to %.3f)\n",
  s$pooled_effect, s$lower_ci, s$upper_ci))
