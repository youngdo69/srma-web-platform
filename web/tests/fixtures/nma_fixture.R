# Shared helpers for the NMA engine tests (web/tests/nma_*.R).
# Run with the scientific runtime (R 4.6.1 + project renv library) from the
# repository root. Fixtures are published example datasets shipped with
# netmeta, never project data.
.libPaths(c(file.path(getwd(), "renv/library/windows/R-4.6/x86_64-w64-mingw32"), .libPaths()))
suppressPackageStartupMessages(library(netmeta))
nma_engine_root <- getwd()
source("web/R/core.R")
source("web/adapter/nma.R")

nma_spec <- function(...) utils::modifyList(list(analysis_id = "fixture", outcome = "Outcome",
  outcome_type = "BINARY", effect_measure = "OR", reference_treatment = "A", small_values = "BAD",
  method_tau = "REML", confidence_level = 0.95, zero_event_increment = 0.5), list(...))

# Runs R/27N in a fresh project folder; returns the folder, status and summary.
nma_run <- function(spec, arms = NULL, contrasts = NULL, root = tempfile("nma-")) {
  d <- file.path(root, "data/processed/network_meta_ready")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  if (!is.null(spec))  # NULL: the input folder was already written (web layer tests)
    jsonlite::write_json(spec, file.path(d, "nma_spec.json"), auto_unbox = TRUE, digits = NA, null = "null")
  if (!is.null(arms)) utils::write.csv(arms, file.path(d, "nma_arm_data.csv"), row.names = FALSE, na = "")
  if (!is.null(contrasts)) utils::write.csv(contrasts, file.path(d, "nma_contrast_data.csv"), row.names = FALSE, na = "")
  old <- setwd(root); on.exit(setwd(old))
  sys.source(file.path(nma_engine_root, "R/27N_run_network_meta_analysis.R"), new.env(parent = globalenv()))
  out <- file.path(root, "results/network_meta_analysis")
  list(root = root, out = out,
    status = utils::read.csv(file.path(out, "nma_execution_summary.csv"), colClasses = "character"),
    summary = jsonlite::read_json(file.path(out, "nma_result_summary.json"), simplifyVector = TRUE))
}

nma_table <- function(run, name)
  utils::read.csv(file.path(run$out, "tables", paste0("nma_", name, ".csv")), check.names = FALSE,
    stringsAsFactors = FALSE, na.strings = "")

# Wide (one row per study) netmeta example data -> one row per arm.
nma_wide_to_arms <- function(d, study, treat, values) {
  k <- length(treat)
  rows <- lapply(seq_len(k), function(j) {
    x <- data.frame(study_id = as.character(d[[study]]), treatment = as.character(d[[treat[j]]]),
      stringsAsFactors = FALSE)
    for (v in names(values)) x[[v]] <- d[[values[[v]][j]]]
    x
  })
  a <- do.call(rbind, rows)
  a[!is.na(a$treatment) & nzchar(a$treatment), , drop = FALSE]
}

# Exact agreement of R/27N with netmeta run directly on the same data.
nma_check_exact <- function(run, nm, ref, tol = 1e-10) {
  est <- nma_table(run, "estimates_vs_reference")
  stopifnot(isTRUE(all.equal(est$te_analysis_scale, unname(nm$TE.random[est$treatment, ref]), tolerance = tol)),
    isTRUE(all.equal(est$se_analysis_scale, unname(nm$seTE.random[est$treatment, ref]), tolerance = tol)))
  lg <- nma_table(run, "league_table")
  stopifnot(isTRUE(all.equal(lg$te_analysis_scale, unname(nm$TE.random[cbind(lg$treatment_1, lg$treatment_2)]), tolerance = tol)),
    isTRUE(all.equal(lg$se_analysis_scale, unname(nm$seTE.random[cbind(lg$treatment_1, lg$treatment_2)]), tolerance = tol)))
  het <- nma_table(run, "heterogeneity_consistency")
  stopifnot(isTRUE(all.equal(het$tau2, nm$tau2, tolerance = tol)), het$studies == nm$k, het$treatments == nm$n,
    het$designs == nm$d)
  tr <- nma_table(run, "treatments_and_ranking")
  rk <- netrank(nm, small.values = nm$small.values)$ranking.random
  stopifnot(isTRUE(all.equal(tr$p_score, unname(rk[tr$treatment]), tolerance = tol)))
  # Study-level forest plot of the directly compared pairs (with the study data).
  figs <- file.path(run$out, "figures", paste0("nma_forest_direct.", c("pdf", "png")))
  stopifnot(all(file.exists(figs)), all(file.info(figs)$size > 0))
  invisible(TRUE)
}
