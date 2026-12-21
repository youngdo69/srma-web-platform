# Single-group proportion meta-analysis through the canonical engine
# (R/27, R/28, R/28B, R/33, R/36, R/37). Run with the scientific runtime.
#
# Benchmark: Wondmeneh TG, Mohammed JA. Sci Rep 2024;14:28266
# (doi:10.1038/s41598-024-78596-9), Table 1: 22 studies of diabetic
# retinopathy prevalence in Ethiopia, cases/sample size as published.
# 1. Exact: R/27 equals metafor run directly (logit, REML, Knapp-Hartung).
# 2. Published: the paper's 24.35% (18.88-29.83), I2 98.18% came from
#    untransformed proportions with DerSimonian-Laird; the same rows give
#    exactly that, which confirms the study data.
# 3. Studies with 0% or 100% are analysed (0.5 added to those studies only).
# 4. Egger's test is not run for proportions; leave-one-out is on the
#    proportion scale; prevalence studies get the Hoy 2012 tool in R/36/R/37.
.libPaths(c(file.path(getwd(), "renv/library/windows/R-4.6/x86_64-w64-mingw32"), .libPaths()))
suppressPackageStartupMessages(library(metafor))
engine <- getwd()
source("web/R/core.R")
source("web/tests/fixture.R")

root <- web_fixture(tempfile("prop-"))
dir.create(file.path(root, "R/utils"), recursive = TRUE)
file.copy(list.files(file.path(engine, "R/utils"), full.names = TRUE), file.path(root, "R/utils"))
ready <- file.path(root, "data/processed/meta_analysis_ready")
dir.create(ready, recursive = TRUE)

bench <- data.frame(
  study = c("Zegeye 2023", "Yirdaw 2023", "Sahiledengle 2022", "Woyessa 2020", "Abera 2021",
    "Debele 2021", "Alemu Mersha 2022", "Gelcho 2022", "Tilahun 2020", "Takele 2022", "Kebede 2022",
    "Azeze 2018", "Ejigu 2021", "Tsegaw 2021", "Shibru 2019", "Tassew 2023", "Chisha 2017",
    "Barata 2024", "Bedada 2024", "Alemayehu 2024", "Abuhay 2024", "Shumye 2024"),
  n = c(496, 191, 256, 111, 210, 402, 331, 373, 302, 494, 466, 377, 223, 739, 191, 400, 270, 376,
    428, 391, 462, 1134),
  cases = c(180, 98, 51, 24, 58, 81, 113, 154, 57, 142, 80, 70, 95, 108, 98, 78, 36, 96, 53, 42, 54, 35),
  stringsAsFactors = FALSE)
stopifnot(sum(bench$n) == 8623, sum(bench$cases) == 1803)  # as published
edge <- data.frame(study = c("Edge A", "Edge B", "Edge C"), n = c(40, 40, 50), cases = c(0, 40, 10))

rows <- function(d, prefix, outcome) data.frame(
  outcome_row_id = paste0(prefix, seq_len(nrow(d))), screening_id = paste0(prefix, "S", seq_len(nrow(d))),
  study_id = d$study, study_label = d$study, outcome_name = outcome, meta_analysis_role = "primary",
  final_study_design = "Cross-sectional", final_data_type = "proportion", meta_input_type = "raw_proportion",
  final_effect_measure = "PROP", final_intervention_events = d$cases, final_intervention_total = d$n,
  stringsAsFactors = FALSE)
utils::write.csv(rows(bench, "b", "Diabetic retinopathy"), file.path(ready, "meta_analysis_ready_dr.csv"), row.names = FALSE)
utils::write.csv(rows(edge, "e", "Edge outcome"), file.path(ready, "meta_analysis_ready_edge.csv"), row.names = FALSE)
utils::write.csv(data.frame(
  analysis_group = c("primary__Diabetic retinopathy", "primary__Edge outcome"), meta_analysis_role = "primary",
  study_count = c(22, 3), effect_measure = "PROP",
  dataset_file = normalizePath(file.path(ready, c("meta_analysis_ready_dr.csv", "meta_analysis_ready_edge.csv")))),
  file.path(ready, "meta_analysis_manifest.csv"), row.names = FALSE)

old <- setwd(root)
run <- function(script) sys.source(file.path(engine, "R", script), new.env(parent = globalenv()))
quiet <- function(script) invisible(utils::capture.output(run(script)))
quiet("27_run_universal_meta_analysis.R")

summary_of <- function(slug) utils::read.csv(file.path("results/meta_analysis", slug, "meta_analysis_summary.csv"),
  stringsAsFactors = FALSE)
s <- summary_of("primary_diabetic_retinopathy")
stopifnot(s$status == "PASS", s$effect_measure == "PROP", s$studies == 22, is.na(s$p_value))

# 1. Exact agreement with metafor on the logit scale.
ref <- rma(measure = "PLO", xi = cases, ni = n, data = bench, method = "REML", test = "knha")
pr <- predict(ref)
close <- function(a, b) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-10))
stopifnot(close(s$pooled_effect, plogis(ref$b)), close(s$lower_ci, plogis(ref$ci.lb)),
  close(s$upper_ci, plogis(ref$ci.ub)), close(s$tau2, ref$tau2), close(s$i2, ref$I2),
  close(s$prediction_lower, plogis(pr$pi.lb)), close(s$prediction_upper, plogis(pr$pi.ub)))
st <- utils::read.csv("results/meta_analysis/primary_diabetic_retinopathy/study_effects_used.csv")
stopifnot(close(st$study_effect, bench$cases / bench$n))

# 2. The published estimate is reproduced from the same rows.
pub <- rma(measure = "PR", xi = cases, ni = n, data = bench, method = "DL")
stopifnot(abs(100 * pub$b - 24.35) < 0.005, abs(100 * pub$ci.lb - 18.88) < 0.005,
  abs(100 * pub$ci.ub - 29.83) < 0.005, abs(pub$I2 - 98.18) < 0.005)

# 3. 0% and 100% studies: 0.5 added to those studies only.
e <- summary_of("primary_edge_outcome")
ref_e <- rma(measure = "PLO", xi = cases, ni = n, data = edge, method = "REML", test = "knha",
  add = 0.5, to = "only0")
stopifnot(e$status == "PASS", e$studies == 3, close(e$pooled_effect, plogis(ref_e$b)))
stopifnot(file.exists("results/meta_analysis/primary_diabetic_retinopathy/forest_plot.png"))

# 4. Diagnostics, tables and risk of bias.
quiet("28_run_meta_analysis_diagnostics.R")
loo <- utils::read.csv("results/meta_analysis_diagnostics/primary_diabetic_retinopathy/leave_one_out.csv")
stopifnot(nrow(loo) == 22, all(loo$pooled_effect > 0 & loo$pooled_effect < 1))
quiet("28B_generate_universal_exploratory_diagnostics.R")
eg <- utils::read.csv("results/meta_analysis_exploratory_diagnostics/primary_diabetic_retinopathy/egger_test.csv")
stopifnot(eg$status == "NOT_APPLICABLE", is.na(eg$p_value))
quiet("33_generate_forest_plots_and_editable_tables.R")
tab <- utils::read.csv("results/meta_analysis/tables/meta_analysis_summary.csv", stringsAsFactors = FALSE)
stopifnot(close(tab$pooled_effect[tab$analysis_group == "primary__Diabetic retinopathy"], s$pooled_effect))

Sys.setenv(SRMA_ROB_AGENT_RUN = "false")
quiet("36_generate_risk_of_bias.R")
man <- utils::read.csv("results/risk_of_bias/rob_study_result_manifest.csv", stringsAsFactors = FALSE)
stopifnot(nrow(man) == 25, all(man$study_design_class == "PREVALENCE"), all(man$rob_tool == "Hoy prevalence (2012)"))
tasks <- utils::read.csv("results/risk_of_bias/rob_agent_tasks.csv", stringsAsFactors = FALSE)
stopifnot(nrow(tasks) == 25 * 10)
book <- "results/risk_of_bias/risk_of_bias_author_editable.xlsx"
wb <- openxlsx::loadWorkbook(book)
d <- openxlsx::read.xlsx(book, "Domain_Review")
d$author_domain_judgement <- ifelse(seq_len(nrow(d)) %% 3 == 0, "High", "Low")
d$author_domain_rationale <- "Fixture judgement"
openxlsx::writeData(wb, "Domain_Review", d)
o <- openxlsx::read.xlsx(book, "Overall_Review")
o$author_final_overall_judgement <- rep(c("Low", "Moderate", "High"), length.out = nrow(o))
o$author_final_overall_rationale <- "Fixture judgement"
o$author_reviewer <- "fixture"
o$author_reviewed_at <- "2026-12-21"
openxlsx::writeData(wb, "Overall_Review", o)
openxlsx::saveWorkbook(wb, book, overwrite = TRUE)
quiet("37_finalize_risk_of_bias_and_generate_figures.R")
fin <- utils::read.csv("results/risk_of_bias/prevalence_rob_final.csv", stringsAsFactors = FALSE)
stopifnot(nrow(fin) == 25 * 11, all(fin$rob_tool == "Hoy prevalence"),
  setequal(unique(fin$judgement), c("Low", "Moderate", "High")),
  file.exists("results/risk_of_bias/figures/prevalence_rob_traffic_light_and_summary.png"))
setwd(old)
cat(sprintf("proportion_engine: PASS (pooled %.2f%%, 95%% CI %.2f-%.2f)\n",
  100 * s$pooled_effect, 100 * s$lower_ci, 100 * s$upper_ci))
