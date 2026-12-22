# Diagnostic test accuracy (DTA) meta-analysis through the canonical engine
# (R/26 helpers, R/utils/dta_engine.R, R/27). Run with the scientific runtime.
#
# What is checked:
# 1. R/26 recognises the data type and measure, and settles each 2x2 table
#    from reported numbers only: reported, completed from a group size, or
#    rebuilt from reported sensitivity/specificity; non-integer counts and
#    contradictions are refused.
# 2. The Reitsma model reproduces the published benchmark (Vera-Ponce et al.
#    2026, Prev Chronic Dis 23:E83; ADA risk test, score >= 5): undiagnosed
#    diabetes k = 7, and prediabetes k = 3 with the reduced model.
# 3. The primary GLMM equals lme4::glmer fitted directly.
# 4. R/27 writes the sensitivity/specificity pair, the joint summary and the
#    study table; applies the fallback rule; refuses invalid counts.
# 5. R/28, R/28B and R/33 handle the pair.
# 6. R/36 and R/37 assess the studies with QUADAS-2.
.libPaths(c(file.path(getwd(), "renv/library/windows/R-4.6/x86_64-w64-mingw32"), .libPaths()))
suppressPackageStartupMessages({library(metafor); library(lme4)})
engine <- getwd()
close <- function(a, b, tol = 1e-8) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = tol))
r3 <- function(x) round(as.numeric(x), 3)

# 1. R/26 vocabulary and 2x2 rules.
exprs <- parse("R/26_finalize_human_verified_extraction.R", keep.source = FALSE)
r26 <- new.env()
for (e in exprs) {
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && is.name(e[[2]]) &&
      as.character(e[[2]]) %in% c("clean_text", "safe_chr", "normalize_effect_measure", "normalize_data_type",
                                  "dta_parse_number", "dta_parse_fraction", "dta_resolve_table"))
    eval(e, r26)
}
stopifnot(
  identical(r26$normalize_data_type(c("diagnostic_accuracy", "Diagnostic test accuracy", "2x2 table",
    "dichotomous", "proportion")),
    c("diagnostic_accuracy", "diagnostic_accuracy", "diagnostic_accuracy", "dichotomous", "proportion")),
  identical(unname(vapply(c("DTA", "Diagnostic accuracy", "Sensitivity and specificity", "OR"),
    r26$normalize_effect_measure, character(1))), c("DTA", "DTA", "DTA", "OR")))
tab <- function(tp = NA, fp = NA, fn = NA, tn = NA, se = NA, sp = NA, nd = NA, nn = NA)
  r26$dta_resolve_table(tp, fp, fn, tn, se, sp, nd, nn)
x <- tab("76", "571", "19", "749", nd = "95", nn = "1320")
stopifnot(x$ok, x$source == "reported", x$tp == 76, x$fp == 571, x$fn == 19, x$tn == 749)
x <- tab("48", tn = "154", nd = "49", nn = "349")
stopifnot(x$ok, x$source == "completed_from_group_sizes", x$fn == 1, x$fp == 195)
x <- tab(se = "83%", sp = "57%", nd = "657", nn = "8734")
stopifnot(x$ok, x$source == "rebuilt_from_sensitivity_specificity", x$tp == 545, x$fn == 112,
  x$tn == 4978, x$fp == 3756)
x <- tab(se = "0.83", sp = "57", nd = "657", nn = "8734")
stopifnot(x$ok, x$tp == 545, x$tn == 4978)
# 81.4% cannot be made from 69 people: nearest whole number, stated in the note.
x <- tab(se = "81.4", sp = "70.2", nd = "69", nn = "664")
stopifnot(x$ok, x$tp == 56, x$tn == 466, grepl("No whole number of the 69", x$note))
# Refusals: weighted counts, contradictions, missing groups, impossible values.
stopifnot(!tab("71.724", nd = "139", nn = "3319")$ok,
  grepl("whole numbers", tab("71.724", nd = "139", nn = "3319")$note),
  !tab("76", "571", "19", "749", se = "90%")$ok,
  !tab("76", fn = "19")$ok,
  !tab("76", "571", "19", "749", nd = "100")$ok,
  !tab(se = "120%", sp = "50%", nd = "10", nn = "10")$ok,
  !tab("12", nd = "10", sp = "50%", nn = "10")$ok)

# 2. Benchmark reproduction (Reitsma model, metafor).
source("R/utils/dta_engine.R")
diabetes <- data.frame(study = c("Tentolouris 2013", "Woo 2017", "Doddamani 2021", "Abdelmoniem 2024",
  "Poltavskiy 2016", "Meng 2022", "Asgari 2020"),
  tp = c(48, 76, 7, 194, 545, 360, 71.724), fn = c(1, 19, 12, 26, 112, 68, 67.276),
  tn = c(154, 749, 116, 228, 4978, 4505, 2734.856), fp = c(195, 571, 25, 132, 3756, 3995, 584.144),
  table_source = NA_character_, stringsAsFactors = FALSE)
rm <- dta_fit_reitsma(diabetes, correlated = TRUE)
sm <- dta_summaries(rm)
stopifnot(rm$ok,
  identical(r3(sm$sensitivity[c("est", "lower", "upper")]), c(0.783, 0.626, 0.886)),
  identical(r3(sm$specificity[c("est", "lower", "upper")]), c(0.639, 0.511, 0.750)),
  identical(round(as.numeric(sm$dor), 2), c(6.39, 4.54, 9.00)),
  identical(round(as.numeric(sm$lr_positive[["est"]]), 2), 2.17),
  identical(round(as.numeric(sm$lr_negative[["est"]]), 2), 0.34),
  identical(r3(rm$tau2), c(1.007, 0.495)), r3(rm$rho) == -0.959)
prediabetes <- data.frame(study = c("Tentolouris 2013", "Scanlan 2018", "Gamston 2020"),
  tp = c(124, 112, 56), fn = c(41, 32, 13), tn = c(113, 25, 466), fp = c(71, 35, 198),
  table_source = NA_character_, stringsAsFactors = FALSE)
pm <- dta_fit_with_fallback(prediabetes, dta_fit_reitsma)
sp <- dta_summaries(pm)
stopifnot(pm$ok, pm$structure == "reduced", grepl("Fewer than 4 studies", pm$fallback_reason),
  identical(r3(sp$sensitivity[c("est", "lower", "upper")]), c(0.772, 0.727, 0.811)),
  identical(r3(sp$specificity[c("est", "lower", "upper")]), c(0.590, 0.425, 0.737)),
  identical(round(as.numeric(sp$dor), 2), c(4.86, 2.40, 9.87)))

# 3. Primary GLMM equals glmer fitted directly (integer counts).
dm <- diabetes; dm[, c("tp", "fn", "tn", "fp")] <- round(dm[, c("tp", "fn", "tn", "fp")])
g <- dta_fit_glmm(dm, correlated = TRUE)
long <- rbind(data.frame(study = dm$study, sens = 1, spec = 0, pos = dm$tp, n = dm$tp + dm$fn),
              data.frame(study = dm$study, sens = 0, spec = 1, pos = dm$tn, n = dm$tn + dm$fp))
ref <- glmer(cbind(pos, n - pos) ~ 0 + sens + spec + (0 + sens + spec | study), family = binomial,
  data = long, control = glmerControl(optimizer = "bobyqa"))
vc <- VarCorr(ref)$study
stopifnot(g$ok, g$structure == "full", close(g$mu, fixef(ref)), close(g$V, as.matrix(vcov(ref))),
  close(g$tau2, diag(vc)), close(g$rho, attr(vc, "correlation")[1, 2]))
gs <- dta_summaries(g)
stopifnot(close(gs$sensitivity[["est"]], plogis(fixef(ref)[["sens"]])),
  close(gs$sensitivity[["lower"]], plogis(fixef(ref)[["sens"]] - qnorm(.975) * sqrt(vcov(ref)[1, 1]))),
  close(gs$dor[["est"]], exp(sum(fixef(ref)))))

# Fallback at a boundary: near-identical studies give rho = +/-1 in the full model.
homog <- data.frame(study = LETTERS[1:6], tp = c(45, 60, 28, 90, 33, 52), fn = c(5, 12, 7, 10, 0, 9),
  tn = c(180, 150, 95, 260, 70, 140), fp = c(20, 35, 15, 40, 18, 22), table_source = NA_character_)
hb <- dta_fit_with_fallback(homog, dta_fit_glmm)
stopifnot(hb$ok, hb$structure == "reduced", hb$rho == 0, grepl("reached a boundary", hb$fallback_reason))

# Deeks' test: weighted regression of ln DOR on 1/sqrt(ESS), checked by hand;
# not done below 10 studies.
set.seed(20261222)
k12 <- data.frame(study = paste("D", 1:12), tp = sample(20:90, 12), fn = sample(3:25, 12),
  tn = sample(60:200, 12), fp = sample(5:60, 12), table_source = NA_character_)
k12$fn[[3]] <- 0
dk <- dta_deeks(k12)
cc <- ifelse(k12$fn == 0, 0.5, 0)
n1 <- k12$tp + k12$fn; n0 <- k12$fp + k12$tn; ess <- 4 * n1 * n0 / (n1 + n0)
y <- log(((k12$tp + cc) * (k12$tn + cc)) / ((k12$fp + cc) * (k12$fn + cc)))
x <- 1 / sqrt(ess); w <- ess
xb <- sum(w * x) / sum(w); yb <- sum(w * y) / sum(w)
slope <- sum(w * (x - xb) * (y - yb)) / sum(w * (x - xb)^2)
res <- y - (yb - slope * xb) - slope * x
se <- sqrt(sum(w * res^2) / (12 - 2) / sum(w * (x - xb)^2))
stopifnot(dk$status == "DONE", close(dk$slope, slope), close(dk$se, se),
  close(dk$p_value, 2 * pt(-abs(slope / se), 10)),
  dta_deeks(k12[1:9, ])$status == "NOT_DONE", grepl("Fewer than 10", dta_deeks(k12[1:9, ])$reason))

# 4. R/27 end to end.
source("web/R/core.R")
source("web/tests/fixture.R")
root <- web_fixture(tempfile("dta-"))
dir.create(file.path(root, "R/utils"), recursive = TRUE)
invisible(file.copy(list.files(file.path(engine, "R/utils"), full.names = TRUE), file.path(root, "R/utils")))
ready <- file.path(root, "data/processed/meta_analysis_ready")
dir.create(ready, recursive = TRUE)
rows <- function(d, prefix, outcome) data.frame(
  outcome_row_id = paste0(prefix, seq_len(nrow(d))), screening_id = paste0(prefix, "S", seq_len(nrow(d))),
  outcome_name = outcome, meta_analysis_role = "primary", final_study_design = "Cross-sectional",
  final_data_type = "diagnostic_accuracy", meta_input_type = "raw_diagnostic_2x2",
  final_effect_measure = "DTA", study_id = d$study, study_label = d$study,
  final_true_positive = d$tp, final_false_positive = d$fp, final_false_negative = d$fn,
  final_true_negative = d$tn, dta_table_source = d$table_source, stringsAsFactors = FALSE)
# Project-neutral fixture with a zero cell (study E has no false negatives).
synthetic <- data.frame(study = paste("Accuracy study", LETTERS[1:6]),
  tp = c(45, 40, 28, 90, 33, 52), fn = c(5, 25, 7, 10, 0, 20),
  tn = c(180, 110, 95, 200, 70, 140), fp = c(20, 15, 45, 100, 18, 10),
  table_source = c("reported", "reported", "rebuilt_from_sensitivity_specificity", "reported",
                   "completed_from_group_sizes", "reported"), stringsAsFactors = FALSE)
bad <- synthetic[1:2, ]; bad$tp[[1]] <- 44.5
files <- c("meta_analysis_ready_syn.csv", "meta_analysis_ready_pre.csv", "meta_analysis_ready_bad.csv")
utils::write.csv(rows(synthetic, "s", "Test A for condition X"), file.path(ready, files[1]), row.names = FALSE)
utils::write.csv(rows(prediabetes, "p", "Risk test for condition Y"), file.path(ready, files[2]), row.names = FALSE)
utils::write.csv(rows(bad, "b", "Invalid counts"), file.path(ready, files[3]), row.names = FALSE)
utils::write.csv(data.frame(
  analysis_group = c("primary__Test A for condition X", "primary__Risk test for condition Y", "primary__Invalid counts"),
  meta_analysis_role = "primary", study_count = c(6, 3, 2), effect_measure = "DTA",
  dataset_file = normalizePath(file.path(ready, files))),
  file.path(ready, "meta_analysis_manifest.csv"), row.names = FALSE)
old <- setwd(root)
invisible(utils::capture.output(sys.source(file.path(engine, "R", "27_run_universal_meta_analysis.R"),
  new.env(parent = globalenv()))))
ex <- utils::read.csv("results/meta_analysis/meta_analysis_execution_summary.csv", stringsAsFactors = FALSE)
a <- ex[ex$analysis_group == "primary__Test A for condition X", ]
stopifnot(nrow(a) == 2L, all(a$status == "PASS"), identical(a$dta_component, c("sensitivity", "specificity")),
  identical(a$effect_measure, c("SENS", "SPEC")), all(is.na(a$p_value)), all(is.na(a$i2)))
dir_a <- "results/meta_analysis/primary_test_a_for_condition_x"
s <- utils::read.csv(file.path(dir_a, "meta_analysis_summary.csv"), stringsAsFactors = FALSE)
j <- utils::read.csv(file.path(dir_a, "dta_joint_summary.csv"), stringsAsFactors = FALSE)
st <- utils::read.csv(file.path(dir_a, "study_effects_used.csv"), stringsAsFactors = FALSE)
ga <- dta_fit_with_fallback(synthetic, dta_fit_glmm)
ra <- dta_fit_with_fallback(synthetic, dta_fit_reitsma)
stopifnot(ga$structure == "full", j$model_structure == "full", is.na(j$fallback_reason),
  grepl("correlated random effects", j$model_name), !grepl("uncorrelated", j$model_name),
  close(s$pooled_effect, plogis(ga$mu)), close(j$rho, ga$rho), close(j$dor, dta_summaries(ga)$dor[["est"]]),
  close(j$sa_sensitivity, dta_summaries(ra)$sensitivity[["est"]]),
  j$zero_cell_studies == 1, j$rebuilt_tables == 1, j$completed_tables == 1, j$studies == 6,
  j$total_n == sum(synthetic[, c("tp", "fn", "tn", "fp")]),
  grepl("1 study with a zero cell", j$sa_zero_cell_correction),
  nrow(st) == 6, close(st$sensitivity, synthetic$tp / (synthetic$tp + synthetic$fn)),
  close(st$sensitivity_lower[[1]], binom.test(45, 50)$conf.int[[1]]),
  all(s$prediction_lower <= s$lower_ci), all(s$prediction_upper >= s$upper_ci))
p27 <- ex[ex$analysis_group == "primary__Risk test for condition Y", ]
jp <- utils::read.csv("results/meta_analysis/primary_risk_test_for_condition_y/dta_joint_summary.csv",
  stringsAsFactors = FALSE)
stopifnot(all(p27$status == "PASS"), jp$model_structure == "reduced", jp$rho == 0,
  grepl("Fewer than 4 studies", jp$fallback_reason), grepl("uncorrelated", jp$model_name),
  round(jp$sa_dor, 2) == 4.86)
b27 <- ex[ex$analysis_group == "primary__Invalid counts", ]
stopifnot(nrow(b27) == 1L, b27$status == "FAIL", grepl("whole numbers", b27$reason))
# Figures and the Deeks status written by R/27.
stopifnot(all(file.exists(file.path(dir_a, c("forest_plot.pdf", "forest_plot.png", "sroc_plot.pdf", "sroc_plot.png")))),
  all(s$forest_plot == j$forest_plot), j$deeks_status == "NOT_DONE", grepl("k = 6", j$deeks_note))
# The SROC curve passes through the summary point.
curve <- dta_sroc_curve(j, 1 - j$specificity)
stopifnot(close(curve$sens, j$sensitivity))

# 5. R/28, R/28B and R/33 handle the pair (no univariate diagnostics; both
# estimates and the SROC plot carried to the publication tables).
quiet <- function(script) invisible(utils::capture.output(sys.source(file.path(engine, "R", script),
  new.env(parent = globalenv()))))
quiet("28_run_meta_analysis_diagnostics.R")
d28 <- utils::read.csv("results/meta_analysis_diagnostics/meta_analysis_diagnostics_summary.csv", stringsAsFactors = FALSE)
stopifnot(all(d28$diagnostic_status[grepl("condition", d28$analysis_group)] == "NOT_APPLICABLE"))
quiet("28B_generate_universal_exploratory_diagnostics.R")
d28b <- utils::read.csv("results/meta_analysis_exploratory_diagnostics/exploratory_diagnostics_summary.csv",
  stringsAsFactors = FALSE)
stopifnot(nrow(d28b) == 2L, all(d28b$egger_status == "NOT_APPLICABLE"), all(grepl("Deeks", d28b$message)))
quiet("33_generate_forest_plots_and_editable_tables.R")
t33 <- utils::read.csv("results/meta_analysis/tables/meta_analysis_summary.csv", stringsAsFactors = FALSE)
f33 <- utils::read.csv("results/meta_analysis/tables/figure_manifest.csv", stringsAsFactors = FALSE)
ta <- t33[t33$analysis_group == "primary__Test A for condition X", ]
stopifnot(identical(ta$summary_measure, c("SENS", "SPEC")), close(ta$pooled_effect, s$pooled_effect),
  sum(f33$figure_source == "R/27_CANONICAL_SROC") == 2L, all(file.exists(f33$pdf_file)))

# 6. Risk of bias: QUADAS-2 (four risk-of-bias domains, three applicability
# domains) is chosen for diagnostic accuracy studies, finalized by R/37 with
# Low / High / Unclear and drawn as traffic-light and summary plots.
Sys.setenv(SRMA_ROB_AGENT_RUN = "false")
quiet("36_generate_risk_of_bias.R")
man <- utils::read.csv("results/risk_of_bias/rob_study_result_manifest.csv", stringsAsFactors = FALSE)
k_rob <- nrow(synthetic) + nrow(prediabetes) + nrow(bad)
stopifnot(nrow(man) == k_rob, all(man$study_design_class == "DTA"), all(man$rob_tool == "QUADAS-2 (2011)"))
tasks <- utils::read.csv("results/risk_of_bias/rob_agent_tasks.csv", stringsAsFactors = FALSE)
stopifnot(nrow(tasks) == k_rob * 14, setequal(unique(tasks$domain_id), c(paste0("D", 1:4), paste0("A", 1:3))))
book <- "results/risk_of_bias/risk_of_bias_author_editable.xlsx"
wb <- openxlsx::loadWorkbook(book)
dr <- openxlsx::read.xlsx(book, "Domain_Review")
dr$author_domain_judgement <- rep(c("Low", "High", "Unclear"), length.out = nrow(dr))
dr$author_domain_rationale <- "Fixture judgement"
openxlsx::writeData(wb, "Domain_Review", dr)
ov <- openxlsx::read.xlsx(book, "Overall_Review")
ov$author_final_overall_judgement <- rep(c("Low", "High", "Unclear"), length.out = nrow(ov))
ov$author_final_overall_rationale <- "Fixture judgement"
ov$author_reviewer <- "fixture"
ov$author_reviewed_at <- "2026-12-22"
openxlsx::writeData(wb, "Overall_Review", ov)
openxlsx::saveWorkbook(wb, book, overwrite = TRUE)
quiet("37_finalize_risk_of_bias_and_generate_figures.R")
qf <- utils::read.csv("results/risk_of_bias/quadas2_rob_final.csv", stringsAsFactors = FALSE)
stopifnot(nrow(qf) == k_rob * 8, all(qf$rob_tool == "QUADAS-2"), setequal(unique(qf$judgement), c("Low", "High", "Unclear")),
  all(file.exists(file.path("results/risk_of_bias/figures",
    paste0("quadas2_rob_", c("traffic_light_and_summary", "traffic_light", "summary"), ".png")))))
# A judgement outside the tool's vocabulary is refused.
dr$author_domain_judgement[[1]] <- "Some concerns"
openxlsx::writeData(wb, "Domain_Review", dr); openxlsx::saveWorkbook(wb, book, overwrite = TRUE)
refused <- tryCatch({quiet("37_finalize_risk_of_bias_and_generate_figures.R"); FALSE}, error = function(e) TRUE)
stopifnot(refused)
setwd(old)
cat(sprintf("dta_engine: PASS (benchmark diabetes sens %.3f spec %.3f; fixture GLMM sens %.3f spec %.3f)\n",
  sm$sensitivity[["est"]], sm$specificity[["est"]], s$pooled_effect[[1]], s$pooled_effect[[2]]))
