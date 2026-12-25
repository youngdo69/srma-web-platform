# Kaplan-Meier rows through the canonical engine: R/26 rebuilds the hazard
# ratio from verified read points and numbers at risk, and R/27 pools it with
# reported hazard ratios. Run with the scientific runtime. All values are
# synthetic (simulated in this file), not published data. What is checked:
# 1. R/26 recognises the km_curve data type; the row becomes a reported HR
#    marked KM_RECONSTRUCTED, with the rebuild status, method and notes, and
#    the HR equals km_row_hr() on the same text.
# 2. R/27 pools it with three reported HRs (4 studies).
# 3. A curve that cannot be rebuilt (rising numbers at risk) stops R/26 with
#    a plain message naming the study.
.libPaths(c(file.path(getwd(), "renv/library/windows/R-4.6/x86_64-w64-mingw32"), .libPaths()))
engine <- getwd()
source("R/utils/km_reconstruction.R")
exprs <- parse("R/26_finalize_human_verified_extraction.R", keep.source = FALSE)
r26 <- new.env()
for (e in exprs) if (is.call(e) && identical(as.character(e[[1]]), "<-") && is.name(e[[2]]) &&
  as.character(e[[2]]) %in% c("clean_text", "normalize_data_type")) eval(e, r26)
stopifnot(identical(r26$normalize_data_type(c("km_curve", "Kaplan-Meier curve", "KM", "survival curve", "time_to_event", "reported_effect")),
  c("km_curve", "km_curve", "km_curve", "km_curve", "dichotomous", "reported_effect")))

source("web/R/core.R")
source("web/tests/fixture.R")
root <- web_fixture(tempfile("km-"))
dir.create(file.path(root, "R/utils"), recursive = TRUE)
file.copy(list.files(file.path(engine, "R/utils"), full.names = TRUE), file.path(root, "R/utils"))

# Simulated two-group study shown only as a Kaplan-Meier curve.
sim <- function(n, rate, seed) {
  set.seed(seed)
  te <- stats::rexp(n, rate); tc <- pmin(stats::runif(n, 4, 24), 15)
  data.frame(time = round(pmin(te, tc), 3), event = as.integer(te <= tc))
}
corner_text <- function(ipd) {
  fit <- survival::survfit(survival::Surv(time, event) ~ 1, data = ipd)
  ev <- fit$n.event > 0
  t <- fit$time[ev]; s <- fit$surv[ev]
  km_format_pairs(c(0, rep(t, each = 2), max(ipd$time)),
    round(c(1, as.vector(rbind(c(1, s[-length(s)]), s)), utils::tail(fit$surv, 1)), 4))
}
risk_text <- function(ipd, times = seq(0, 15, 3)) km_format_pairs(times, vapply(times, function(t) sum(ipd$time >= t), numeric(1)))
ei <- sim(150, 0.05, 11); ci <- sim(150, 0.09, 12)
km <- list(ip = corner_text(ei), cp = corner_text(ci), ir = risk_text(ei), cr = risk_text(ci))
direct <- km_row_hr(km$ip, km$cp, km$ir, km$cr, "Survival probability")

blank <- function(n) rep("", n)
row_frame <- function(id, study, dt, measure, est, lo, hi, ip = "", cp = "", ir = "", cr = "") data.frame(
  screening_id = id, outcome_row_id = paste0("row-", id), study_id = study, study_label = study,
  outcome_name = "Overall survival", analysis_group = "primary__Overall survival", meta_analysis_role = "primary",
  verification_status = "Verified", human_include_in_planned_analysis = "Yes",
  human_verified_study_design = "Retrospective cohort study", human_verified_timepoint = "15 months",
  human_verified_data_type = dt, human_verified_effect_measure = measure,
  human_verified_effect_estimate = est, human_verified_lower_ci = lo, human_verified_upper_ci = hi,
  human_verified_adjusted = "No", human_verified_km_time_unit = if (dt == "km_curve") "months" else "",
  human_verified_km_y_scale = if (dt == "km_curve") "Survival probability" else "",
  human_verified_km_intervention_points = ip, human_verified_km_comparator_points = cp,
  human_verified_km_intervention_at_risk = ir, human_verified_km_comparator_at_risk = cr,
  stringsAsFactors = FALSE)
rows <- rbind(
  row_frame("S1", "Reported study A", "reported_effect", "HR", "0.62", "0.45", "0.85"),
  row_frame("S2", "Reported study B", "reported_effect", "HR", "0.71", "0.50", "1.01"),
  row_frame("S3", "Reported study C", "reported_effect", "HR", "0.55", "0.38", "0.80"),
  row_frame("S4", "Curve study D", "km_curve", "", "", "", "", km$ip, km$cp, km$ir, km$cr))
write_book <- function(d) {
  dir <- file.path(root, "results/extraction/targeted_human_verification")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Target_Outcome_Verification")
  openxlsx::writeData(wb, "Target_Outcome_Verification", "Targeted Human Verification (synthetic test)", startRow = 1)
  openxlsx::writeData(wb, "Target_Outcome_Verification", d, startRow = 3)
  openxlsx::saveWorkbook(wb, file.path(dir, "targeted_human_verification.xlsx"), overwrite = TRUE)
}
old <- setwd(root)
run <- function(script) sys.source(file.path(engine, "R", script), new.env(parent = globalenv()))
quiet <- function(script) invisible(utils::capture.output(run(script)))
write_book(rows)
quiet("26_finalize_human_verified_extraction.R")
ready <- "data/processed/meta_analysis_ready"
all <- utils::read.csv(file.path(ready, "human_verified_planned_analysis_outcomes.csv"), stringsAsFactors = FALSE)
k <- all[all$screening_id == "S4", ]
stopifnot(nrow(k) == 1L, k$final_data_type == "reported_effect", k$meta_input_type == "reported_effect",
  k$final_effect_measure == "HR", k$effect_source == "KM_RECONSTRUCTED", k$km_status %in% c("PASS", "WARN"),
  grepl("Guyot 2012", k$km_method), grepl("largest gap", k$km_note),
  abs(as.numeric(k$final_effect_estimate) - direct$hr) < 1e-4,
  abs(as.numeric(k$final_lower_ci) - direct$lower) < 1e-4, abs(as.numeric(k$final_upper_ci) - direct$upper) < 1e-4,
  all(is.na(all$effect_source[all$screening_id != "S4"]) | all$effect_source[all$screening_id != "S4"] == ""))
cat(sprintf("ok - R/26 rebuilt HR %.3f (%.3f-%.3f), status %s\n", direct$hr, direct$lower, direct$upper, k$km_status))

quiet("27_run_universal_meta_analysis.R")
ex <- utils::read.csv("results/meta_analysis/meta_analysis_execution_summary.csv", stringsAsFactors = FALSE)
s <- utils::read.csv(list.files("results/meta_analysis", "meta_analysis_summary.csv", recursive = TRUE, full.names = TRUE)[1], stringsAsFactors = FALSE)
stopifnot(all(ex$status == "PASS"), s$studies == 4, s$effect_measure == "HR", s$pooled_effect > 0.4, s$pooled_effect < 0.9)
cat(sprintf("ok - R/27 pooled 4 studies: HR %.3f (%.3f-%.3f)\n", s$pooled_effect, s$lower_ci, s$upper_ci))
se <- utils::read.csv(list.files("results/meta_analysis", "study_effects_used.csv", recursive = TRUE, full.names = TRUE)[1], stringsAsFactors = FALSE)
print(names(se))
stopifnot("effect_source" %in% names(se), identical(se$effect_source[se$screening_id == "S4"], "KM_RECONSTRUCTED"),
  all(is.na(se$effect_source[se$screening_id != "S4"]) | se$effect_source[se$screening_id != "S4"] == ""))
cat("ok - the study effects used by R/27 keep the KM_RECONSTRUCTED marker\n")

# 3. A rising risk table cannot be rebuilt.
bad <- rows
bad$human_verified_km_intervention_at_risk[4] <- "0,150; 3,160; 6,120"
write_book(bad)
msg <- tryCatch({ quiet("26_finalize_human_verified_extraction.R"); "" }, error = conditionMessage)
stopifnot(grepl("Kaplan-Meier curve cannot be rebuilt", msg), grepl("numbers at risk increase", msg), grepl("S4", msg))
cat("ok - a rising risk table stops R/26 with a plain message\n")
setwd(old)
cat("km_r26_r27: PASS\n")
