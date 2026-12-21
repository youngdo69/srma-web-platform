# Single-group mean (MEAN) and incidence-rate (IR) meta-analysis through the
# canonical engine (R/26 helpers, R/27, R/28, R/28B, R/36). Run with the
# scientific runtime.
#
# The study rows are test fixtures, not published data. What is checked:
# 1. R/26 recognises the data types and measures (and keeps IRR, a
#    two-group ratio, apart from IR).
# 2. R/27 equals metafor run directly: means on the raw scale ("MN"), rates
#    on the log scale ("IRLN"); REML, Knapp-Hartung; no P value.
# 3. Rates are reported per 100/1,000/10,000/100,000 units of person-time
#    (the smallest multiplier giving a crude rate of at least 1), with the
#    unit; 0.5 is added only to studies with no events.
# 4. Studies with different units are not pooled.
# 5. Leave-one-out is on the reported scale; Egger's test runs for means
#    and is not applicable for rates; single-group studies get the Hoy tool.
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
  identical(r26$normalize_data_type(c("single_mean", "Single-group mean", "incidence_rate",
    "Incidence rate", "person-time", "continuous", "dichotomous", "proportion")),
    c("single_mean", "single_mean", "incidence_rate", "incidence_rate", "incidence_rate",
      "continuous", "dichotomous", "proportion")),
  identical(unname(vapply(c("MEAN", "Single mean", "IR", "Incidence rate", "IRLN", "IRR", "MD"),
    r26$normalize_effect_measure, character(1))), c("MEAN", "MEAN", "IR", "IR", "IR", NA, "MD")))

source("web/R/core.R")
source("web/tests/fixture.R")
root <- web_fixture(tempfile("sg-"))
dir.create(file.path(root, "R/utils"), recursive = TRUE)
file.copy(list.files(file.path(engine, "R/utils"), full.names = TRUE), file.path(root, "R/utils"))
ready <- file.path(root, "data/processed/meta_analysis_ready")
dir.create(ready, recursive = TRUE)

means <- data.frame(study = paste("Mean study", LETTERS[1:6]),
  m = c(7.9, 8.4, 7.2, 8.8, 7.6, 8.1), sd = c(1.2, 1.6, 0.9, 1.8, 1.1, 1.4),
  n = c(120, 85, 240, 60, 150, 98), unit = "%", stringsAsFactors = FALSE)
rates <- data.frame(study = paste("Rate study", LETTERS[1:5]),
  x = c(12, 30, 0, 21, 9), t = c(1850, 4200, 610, 2900, 1300), unit = "person-years",
  stringsAsFactors = FALSE)
mixed <- data.frame(study = c("Unit A", "Unit B"), x = c(4, 6), t = c(800, 30000),
  unit = c("person-years", "person-days"), stringsAsFactors = FALSE)

base <- function(prefix, n, outcome, dt, type, measure) data.frame(
  outcome_row_id = paste0(prefix, seq_len(n)), screening_id = paste0(prefix, "S", seq_len(n)),
  outcome_name = outcome, meta_analysis_role = "primary", final_study_design = "Prospective cohort",
  final_data_type = dt, meta_input_type = type, final_effect_measure = measure, stringsAsFactors = FALSE)
mean_rows <- cbind(base("m", 6, "HbA1c", "single_mean", "raw_single_mean", "MEAN"),
  study_id = means$study, study_label = means$study, final_intervention_mean = means$m,
  final_intervention_sd = means$sd, final_intervention_n = means$n, final_unit = means$unit)
rate_rows <- function(d, prefix, outcome) cbind(
  base(prefix, nrow(d), outcome, "incidence_rate", "raw_incidence_rate", "IR"),
  study_id = d$study, study_label = d$study, final_intervention_events = d$x,
  final_intervention_person_time = d$t, final_unit = d$unit)
files <- c("meta_analysis_ready_mean.csv", "meta_analysis_ready_rate.csv", "meta_analysis_ready_mixed.csv")
utils::write.csv(mean_rows, file.path(ready, files[1]), row.names = FALSE)
utils::write.csv(rate_rows(rates, "r", "Stroke"), file.path(ready, files[2]), row.names = FALSE)
utils::write.csv(rate_rows(mixed, "u", "Mixed units"), file.path(ready, files[3]), row.names = FALSE)
utils::write.csv(data.frame(
  analysis_group = c("primary__HbA1c", "primary__Stroke", "primary__Mixed units"),
  meta_analysis_role = "primary", study_count = c(6, 5, 2), effect_measure = c("MEAN", "IR", "IR"),
  dataset_file = normalizePath(file.path(ready, files))),
  file.path(ready, "meta_analysis_manifest.csv"), row.names = FALSE)

old <- setwd(root)
run <- function(script) sys.source(file.path(engine, "R", script), new.env(parent = globalenv()))
quiet <- function(script) invisible(utils::capture.output(run(script)))
quiet("27_run_universal_meta_analysis.R")
summary_of <- function(slug) utils::read.csv(file.path("results/meta_analysis", slug, "meta_analysis_summary.csv"),
  stringsAsFactors = FALSE)
close <- function(a, b) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-10))

# 2. Mean: exact agreement with metafor on the raw scale.
s <- summary_of("primary_hba1c")
ref <- rma(measure = "MN", mi = m, sdi = sd, ni = n, data = means, method = "REML", test = "knha")
pr <- predict(ref)
stopifnot(s$status == "PASS", s$effect_measure == "MEAN", s$studies == 6, is.na(s$p_value),
  identical(s$effect_unit, "%"),
  close(s$pooled_effect, ref$b), close(s$lower_ci, ref$ci.lb), close(s$upper_ci, ref$ci.ub),
  close(s$tau2, ref$tau2), close(s$i2, ref$I2), close(s$q, ref$QE),
  close(s$prediction_lower, pr$pi.lb), close(s$prediction_upper, pr$pi.ub))
st <- utils::read.csv("results/meta_analysis/primary_hba1c/study_effects_used.csv")
stopifnot(close(st$study_effect, means$m))

# 2-3. Rate: log scale, per 1,000 person-years (crude 72/10860 = 6.6 per
# 1,000), 0.5 added to the zero-event study only.
r <- summary_of("primary_stroke")
ref_r <- rma(measure = "IRLN", xi = x, ti = t / 1000, data = rates, method = "REML", test = "knha",
  add = 0.5, to = "only0")
pr_r <- predict(ref_r)
stopifnot(r$status == "PASS", r$effect_measure == "IR", r$studies == 5, is.na(r$p_value),
  identical(r$effect_unit, "per 1,000 person-years"),
  close(r$pooled_effect, exp(ref_r$b)), close(r$lower_ci, exp(ref_r$ci.lb)),
  close(r$upper_ci, exp(ref_r$ci.ub)), close(r$tau2, ref_r$tau2), close(r$i2, ref_r$I2),
  close(r$prediction_lower, exp(pr_r$pi.lb)), close(r$prediction_upper, exp(pr_r$pi.ub)))
st_r <- utils::read.csv("results/meta_analysis/primary_stroke/study_effects_used.csv")
stopifnot(close(st_r$study_effect[rates$x > 0], 1000 * rates$x[rates$x > 0] / rates$t[rates$x > 0]),
  close(st_r$study_effect[rates$x == 0], 1000 * 0.5 / 610))
for (e in parse(file.path(engine, "R/27_run_universal_meta_analysis.R"), keep.source = FALSE))
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && identical(as.character(e[[2]]), "incidence_rate_multiplier"))
    mult <- eval(e[[3]])
stopifnot(mult(5, 100) == 100, mult(5, 1000) == 1000, mult(1, 5e5) == 1e5)
# Units that differ only in letter case are one unit; real differences stop.
ue <- new.env()
for (e in parse(file.path(engine, "R/27_run_universal_meta_analysis.R"), keep.source = FALSE))
  if (is.call(e) && identical(as.character(e[[1]]), "<-") &&
      as.character(e[[2]]) %in% c("clean_text", "first_existing_column", "value_from_candidates", "single_group_unit"))
    eval(e, ue)
stopifnot(identical(ue$single_group_unit(data.frame(final_unit = c("Person-years", "person-years ", NA)), "IR"), "Person-years"),
  inherits(try(ue$single_group_unit(data.frame(final_unit = c("person-years", "person-months")), "IR"), silent = TRUE), "try-error"))

# 4. Different person-time units are never pooled.
ex <- utils::read.csv("results/meta_analysis/meta_analysis_execution_summary.csv", stringsAsFactors = FALSE)
u <- ex[ex$analysis_group == "primary__Mixed units", ]
stopifnot(nrow(u) == 1L, u$status == "FAIL", grepl("different units", u$reason))
stopifnot(file.exists("results/meta_analysis/primary_hba1c/forest_plot.png"),
  file.exists("results/meta_analysis/primary_stroke/forest_plot.png"))

# 5. Diagnostics and risk of bias.
quiet("28_run_meta_analysis_diagnostics.R")
loo <- utils::read.csv("results/meta_analysis_diagnostics/primary_stroke/leave_one_out.csv")
stopifnot(nrow(loo) == 5, all(loo$pooled_effect > 1 & loo$pooled_effect < 20))
loo_m <- utils::read.csv("results/meta_analysis_diagnostics/primary_hba1c/leave_one_out.csv")
stopifnot(nrow(loo_m) == 6, all(loo_m$pooled_effect > 7 & loo_m$pooled_effect < 9))
quiet("28B_generate_universal_exploratory_diagnostics.R")
eg <- utils::read.csv("results/meta_analysis_exploratory_diagnostics/primary_stroke/egger_test.csv")
stopifnot(eg$status == "NOT_APPLICABLE", grepl("incidence rates", eg$interpretation))
eg_m <- utils::read.csv("results/meta_analysis_exploratory_diagnostics/primary_hba1c/egger_test.csv")
stopifnot(eg_m$status != "NOT_APPLICABLE")
Sys.setenv(SRMA_ROB_AGENT_RUN = "false")
quiet("36_generate_risk_of_bias.R")
man <- utils::read.csv("results/risk_of_bias/rob_study_result_manifest.csv", stringsAsFactors = FALSE)
# Every prepared row is listed (also the two whose analysis failed).
stopifnot(nrow(man) == 13, all(man$study_design_class == "PREVALENCE"),
  all(man$rob_tool == "Hoy prevalence (2012)"))
setwd(old)
cat(sprintf("single_group_engine: PASS (mean %.2f %s; rate %.2f %s)\n",
  s$pooled_effect, s$effect_unit, r$pooled_effect, r$effect_unit))
