# R/27N, continuous outcomes.
#  - Arm data (mean, SD, n): netmeta example Franchini2012 (MD and SMD).
#  - Reported comparisons (effect with CI): netmeta example Senn2013 (MD),
#    including one three-arm study reported as three comparisons.
source("web/tests/fixtures/nma_fixture.R")

data(Franchini2012)
f <- Franchini2012
arms <- nma_wide_to_arms(f, "Study", c("Treatment1", "Treatment2", "Treatment3"),
  list(n = c("n1", "n2", "n3"), mean = c("y1", "y2", "y3"), sd = c("sd1", "sd2", "sd3")))
for (sm in c("MD", "SMD")) {
  r <- nma_run(nma_spec(outcome_type = "CONTINUOUS", effect_measure = sm, reference_treatment = "Placebo",
    small_values = "GOOD", zero_event_increment = NULL), arms)
  stopifnot(identical(r$status$status, "PASS"))
  p <- pairwise(list(Treatment1, Treatment2, Treatment3), n = list(n1, n2, n3), mean = list(y1, y2, y3),
    sd = list(sd1, sd2, sd3), studlab = Study, data = f, sm = sm)
  nm <- netmeta(p, reference.group = "Placebo", small.values = "desirable", method.tau = "REML", warn = FALSE)
  nma_check_exact(r, nm, "Placebo")
  est <- nma_table(r, "estimates_vs_reference")
  stopifnot(isTRUE(all.equal(est$effect, est$te_analysis_scale)))  # no back-transformation for MD/SMD
  stopifnot(identical(web_nma_numeric_contract(r$root)$status, "PASS"))
}

data(Senn2013)
z <- qnorm(0.975)
con <- data.frame(study_id = Senn2013$studlab, treatment_1 = Senn2013$treat1.long, treatment_2 = Senn2013$treat2.long,
  effect = Senn2013$TE, lower_ci = Senn2013$TE - z * Senn2013$seTE, upper_ci = Senn2013$TE + z * Senn2013$seTE,
  ci_level = 0.95, stringsAsFactors = FALSE)
r <- nma_run(nma_spec(outcome_type = "CONTINUOUS", effect_measure = "MD", reference_treatment = "Placebo",
  small_values = "GOOD", zero_event_increment = NULL), contrasts = con)
stopifnot(identical(r$status$status, "PASS"))
nm <- netmeta(TE, seTE, treat1.long, treat2.long, studlab, data = Senn2013, sm = "MD", reference.group = "Placebo",
  small.values = "desirable", method.tau = "REML", warn = FALSE)
nma_check_exact(r, nm, "Placebo", tol = 1e-8)  # SE rebuilt from the CI: rounding-level differences only
het <- nma_table(r, "heterogeneity_consistency")
ns <- nma_table(r, "network_structure")
st <- nma_table(r, "studies")
stopifnot(het$studies == 26, het$treatments == 10, het$multi_arm_studies == 1,
  all(ns$participants_from_arm_data == 0), all(ns$studies_without_arm_counts == ns$direct_studies),
  all(st$data_source == "comparison"), all(st$used))
# REML with a multi-arm study given as comparisons: the limitation is stated.
stopifnot(length(r$summary$warnings) == 1, grepl("without their within-study correlation", r$summary$warnings))
stopifnot(identical(web_nma_numeric_contract(r$root)$status, "PASS"))

# Hazard ratios are accepted as reported comparisons (log scale inside).
hr <- con; hr$effect <- exp(con$effect / 4); hr$lower_ci <- exp(con$lower_ci / 4); hr$upper_ci <- exp(con$upper_ci / 4)
r <- nma_run(nma_spec(outcome_type = "TIME_TO_EVENT", effect_measure = "HR", reference_treatment = "Placebo",
  small_values = "GOOD", zero_event_increment = NULL), contrasts = hr)
stopifnot(identical(r$status$status, "PASS"))
est <- nma_table(r, "estimates_vs_reference")
stopifnot(isTRUE(all.equal(log(est$effect), est$te_analysis_scale)))

cat("nma_engine_continuous: PASS\n")
