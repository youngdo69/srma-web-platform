# Benchmark 1 (docs/NMA_IMPLEMENTATION_PLAN.md section 12.3):
# Cipriani A, et al. Lancet 2018;391:1357-66. Public arm-level data (CC BY 4.0,
# see web/tests/fixtures/cipriani2018_SOURCE.md): 522 studies, 1199 arms.
#
# Decisions made here, as a researcher would record them:
#  1. Treatments are drugs (the paper analysed 21 drugs and placebo): every
#     reported label maps to its drug name, all doses together.
#  2. Several dose arms of one drug in one study are combined by adding their
#     participants and events (Cochrane Handbook approach for binary data).
#     A study left with one drug only (dose comparisons) is left out.
#  3. Six responder counts in the file are not whole numbers (counts worked
#     back from reported percentages, e.g. 19.012). R/27N stops on them
#     (checked below); they are rounded to the nearest whole number.
#  4. For acceptability, one study lacks dropouts for some arms; R/27N
#     stops on it (checked below), so it is left out of that analysis.
# Checks:
#  - Exact: R/27N equals netmeta run directly on the same data (DL, 1e-10).
#  - Published (Figure 3, Bayesian, 432 and 422 trials; this file gives 473
#    and 462 analysable studies): every R/27N estimate lies inside the
#    published 95% credible interval and within 0.10 on the log-OR scale.
#  - REML does not converge for efficacy: R/27N reports NOT_ESTIMABLE.
source("web/tests/fixtures/nma_fixture.R")
x <- utils::read.csv("web/tests/fixtures/cipriani2018_arms.csv", colClasses = "character", na.strings = "")
stopifnot(nrow(x) == 1199, length(unique(x$study_id)) == 522)
x$drug <- tolower(sub(" .*$", "", trimws(x$reported_treatment)))
stopifnot(length(unique(x$drug)) == 22)

arms_for <- function(col) {
  d <- data.frame(study_id = x$study_id, treatment = x$drug, n = as.numeric(x$n_randomised),
    events = as.numeric(x[[col]]), stringsAsFactors = FALSE)
  # Only complete arms are combined; a study with any incomplete arm keeps it
  # incomplete, so the engine decides (it must stop on partial data).
  key <- paste(d$study_id, d$treatment, sep = "\r")
  out <- do.call(rbind, lapply(split(d, factor(key, levels = unique(key))), function(g)
    data.frame(study_id = g$study_id[1], treatment = g$treatment[1], n = sum(g$n), events = sum(g$events))))
  multi <- names(which(table(out$study_id) > 1L))
  out[out$study_id %in% multi, ]
}
published <- list(
  responders = data.frame(drug = c("amitriptyline", "mirtazapine", "duloxetine", "venlafaxine", "paroxetine",
    "milnacipran", "fluvoxamine", "escitalopram", "nefazodone", "sertraline", "vortioxetine", "agomelatine",
    "vilazodone", "levomilnacipran", "bupropion", "fluoxetine", "citalopram", "trazodone", "clomipramine",
    "desvenlafaxine", "reboxetine"),
    or = c(2.13, 1.89, 1.85, 1.78, 1.75, 1.74, 1.69, 1.68, 1.67, 1.67, 1.66, 1.65, 1.60, 1.59, 1.58, 1.52, 1.52, 1.51, 1.49, 1.49, 1.37),
    lower = c(1.89, 1.64, 1.66, 1.61, 1.61, 1.37, 1.41, 1.50, 1.32, 1.49, 1.45, 1.44, 1.28, 1.24, 1.35, 1.40, 1.33, 1.25, 1.21, 1.24, 1.16),
    upper = c(2.41, 2.20, 2.07, 1.96, 1.90, 2.23, 2.02, 1.87, 2.12, 1.87, 1.92, 1.88, 2.00, 2.05, 1.86, 1.66, 1.74, 1.83, 1.85, 1.79, 1.63)),
  dropouts_total = data.frame(drug = c("agomelatine", "fluoxetine", "escitalopram", "nefazodone", "citalopram",
    "amitriptyline", "paroxetine", "milnacipran", "sertraline", "bupropion", "mirtazapine", "vortioxetine",
    "venlafaxine", "desvenlafaxine", "duloxetine", "fluvoxamine", "vilazodone", "trazodone", "reboxetine",
    "levomilnacipran", "clomipramine"),
    or = c(0.84, 0.88, 0.90, 0.93, 0.94, 0.95, 0.95, 0.95, 0.96, 0.96, 0.99, 1.01, 1.04, 1.08, 1.09, 1.10, 1.14, 1.15, 1.16, 1.19, 1.30),
    lower = c(0.72, 0.80, 0.80, 0.72, 0.80, 0.83, 0.87, 0.73, 0.85, 0.81, 0.85, 0.86, 0.93, 0.88, 0.96, 0.91, 0.88, 0.93, 0.96, 0.93, 1.01),
    upper = c(0.97, 0.96, 1.02, 1.19, 1.09, 1.08, 1.03, 1.26, 1.08, 1.14, 1.15, 1.19, 1.15, 1.33, 1.23, 1.33, 1.47, 1.42, 1.40, 1.53, 1.68)))

check_published <- function(r, pub, label) {
  est <- nma_table(r, "estimates_vs_reference")
  m <- est[match(pub$drug, est$treatment), ]
  stopifnot(nrow(est) == 21, !anyNA(m$effect))
  gap <- abs(log(m$effect) - log(pub$or))
  if (any(gap > 0.10) || any(m$effect < pub$lower | m$effect > pub$upper)) {
    print(data.frame(pub, toolkit = round(m$effect, 2), log_gap = round(gap, 3)))
    stop("Cipriani 2018 benchmark (", label, "): estimates are outside the stated tolerance.")
  }
  max(gap)
}
exact <- function(r, arms) {
  p <- pairwise(treat = treatment, event = events, n = n, studlab = study_id, data = arms, sm = "OR")
  nm <- netmeta(p, reference.group = "placebo", small.values = "undesirable", method.tau = "DL", warn = FALSE)
  est <- nma_table(r, "estimates_vs_reference")
  stopifnot(isTRUE(all.equal(est$te_analysis_scale, unname(nm$TE.random[est$treatment, "placebo"]), tolerance = 1e-10)),
    isTRUE(all.equal(est$se_analysis_scale, unname(nm$seTE.random[est$treatment, "placebo"]), tolerance = 1e-10)))
  nm$k
}
spec <- nma_spec(reference_treatment = "placebo", method_tau = "DL")

# Efficacy (response). The engine first stops on the non-whole counts.
r <- nma_run(utils::modifyList(spec, list(outcome = "Response")), arms_for("responders"))
stopifnot(identical(r$status$status, "INPUT_PROBLEM"), grepl("must be a whole number", r$status$message))
v <- as.numeric(x$responders); fix <- !is.na(v) & v != round(v)
stopifnot(sum(fix) == 6)
x$responders[fix] <- as.character(round(v[fix]))
eff <- arms_for("responders")
r <- nma_run(utils::modifyList(spec, list(outcome = "Response")), eff)
stopifnot(identical(r$status$status, "PASS"))
k_eff <- exact(r, eff[!is.na(eff$events) & !is.na(eff$n), ])
gap_eff <- check_published(r, published$responders, "efficacy")
stopifnot(identical(web_nma_numeric_contract(r$root)$status, "PASS"))
r <- nma_run(utils::modifyList(spec, list(outcome = "Response", method_tau = "REML")), eff)
stopifnot(identical(r$status$status, "NOT_ESTIMABLE"), grepl("could not be estimated with REML", r$status$message))

# Acceptability (dropouts for any reason): the engine stops on the study with
# partial data; the researcher then leaves that study out.
acc <- arms_for("dropouts_total")
r <- nma_run(utils::modifyList(spec, list(outcome = "Dropouts")), acc)
stopifnot(identical(r$status$status, "INPUT_PROBLEM"), grepl("has data for some arms but not for", r$status$message))
partial <- unique(acc$study_id[is.na(acc$events)])
partial <- partial[vapply(partial, function(s) any(!is.na(acc$events[acc$study_id == s])), logical(1))]
stopifnot(length(partial) == 1)
acc <- acc[acc$study_id != partial, ]
r <- nma_run(utils::modifyList(spec, list(outcome = "Dropouts")), acc)
stopifnot(identical(r$status$status, "PASS"))
k_acc <- exact(r, acc[!is.na(acc$events) & !is.na(acc$n), ])
gap_acc <- check_published(r, published$dropouts_total, "acceptability")
stopifnot(identical(web_nma_numeric_contract(r$root)$status, "PASS"))

cat(sprintf("nma_engine_cipriani2018: PASS (studies %d and %d; largest log-OR gap %.3f efficacy, %.3f acceptability)\n",
  k_eff, k_acc, gap_eff, gap_acc))
