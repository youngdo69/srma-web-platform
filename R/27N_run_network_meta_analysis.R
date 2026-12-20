# ============================================================
# Universal SR-MA Agent Toolkit
# R/27N_run_network_meta_analysis.R
# Revision: 2026-12-19 NMA Phase 1 (first version)
#
# PURPOSE
# ------------------------------------------------------------
# Canonical frequentist network meta-analysis (NMA) for ONE outcome,
# using netmeta (graph-theoretical method). This script is the only
# numerical authority for NMA numbers, tables and figures. The web layer
# only displays and checks them. The pairwise engine (R/27) is untouched.
#
# INPUTS (relative to the project root = working directory)
#   data/processed/network_meta_ready/nma_spec.json          (required)
#   data/processed/network_meta_ready/nma_arm_data.csv       (optional)
#       one row per study arm:
#       BINARY:     study_id, treatment, n, events
#       CONTINUOUS: study_id, treatment, n, mean, sd
#   data/processed/network_meta_ready/nma_contrast_data.csv  (optional)
#       one row per reported comparison (treatment_1 vs treatment_2):
#       study_id, treatment_1, treatment_2, effect, lower_ci, upper_ci,
#       ci_level   (effect and CI on the natural scale, e.g. HR 0.8)
#   At least one data file is required. A study may appear in only one.
#
# nma_spec.json fields (all required; no hidden defaults):
#   analysis_id          text
#   outcome              text (label only)
#   outcome_type         BINARY | CONTINUOUS | TIME_TO_EVENT
#   effect_measure       BINARY: OR | RR; CONTINUOUS: MD | SMD;
#                        TIME_TO_EVENT: HR (comparison file only)
#   reference_treatment  a treatment in the network
#   small_values         GOOD (lower values are better) | BAD
#   method_tau           REML | DL | ML (between-study variance)
#   confidence_level     e.g. 0.95
#   zero_event_increment number >= 0 (BINARY only; null otherwise)
#
# OUTPUTS
#   results/network_meta_analysis/
#       tables/*.csv and tables/nma_outputs.xlsx (same values)
#         nma_league_table.csv: every ordered pair, treatment_1 vs treatment_2
#         nma_league_table_display.csv (netmeta layout): lower triangle =
#           network estimate of the COLUMN treatment vs the ROW treatment;
#           upper triangle = direct estimate of the ROW vs the COLUMN
#           treatment ("." when no study compared them directly)
#       figures/nma_network_graph.{pdf,png}
#       figures/nma_forest_vs_reference.{pdf,png}
#       figures/nma_forest_direct.{pdf,png}: study-level forest plot of each
#         directly compared pair, with the study data (events and totals,
#         means, SDs and totals, or the reported effect and its SE) and the
#         direct and network estimates of that pair from this model
#       nma_result_summary.json   (status, inputs, versions, file hashes)
#       nma_execution_summary.csv (status, plain message)
#   results/logs/network_meta_analysis_report.txt
#
# GOVERNANCE
# ------------------------------------------------------------
# 1. Fail closed: input problems and disconnected networks stop the
#    analysis with a plain message (status INPUT_PROBLEM / NOT_CONNECTED /
#    NOT_ESTIMABLE when REML or ML does not converge; never a silent switch).
#    No value is guessed or imputed.
# 2. A study with no data for this outcome in every arm is left out and
#    listed. A study with data for some arms only is an input problem.
# 3. Treatment grouping and the reference treatment are researcher
#    decisions made before this script; it never merges treatments.
# 4. Rankings are always reported together with estimates and intervals.
# ============================================================

local({

nma_required <- c("meta", "netmeta", "jsonlite", "readr", "openxlsx", "digest")
nma_missing <- nma_required[!vapply(nma_required, requireNamespace,
  quietly = TRUE, FUN.VALUE = logical(1))]
if (length(nma_missing))
  stop("Missing required package(s): ", paste(nma_missing, collapse = ", "),
    "\nInstall before running R/27N.", call. = FALSE)

in_dir <- "data/processed/network_meta_ready"
out_dir <- "results/network_meta_analysis"
tab_dir <- file.path(out_dir, "tables")
fig_dir <- file.path(out_dir, "figures")
log_path <- "results/logs/network_meta_analysis_report.txt"
spec_path <- file.path(in_dir, "nma_spec.json")
arm_path <- file.path(in_dir, "nma_arm_data.csv")
con_path <- file.path(in_dir, "nma_contrast_data.csv")

# Each run owns its outputs: never mix results of different runs.
unlink(out_dir, recursive = TRUE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(log_path), recursive = TRUE, showWarnings = FALSE)

sha <- function(p) digest::digest(file = p, algo = "sha256")
problem <- function(message, status = "INPUT_PROBLEM")
  stop(structure(class = c("nma_problem", "error", "condition"),
    list(message = message, call = NULL, status = status)))
txt <- function(x) { x <- trimws(as.character(x)); x[is.na(x)] <- ""; x }
is_one_text <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
is_one_num <- function(x) is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x)
read_csv_text <- function(p) {
  d <- readr::read_csv(p, col_types = readr::cols(.default = readr::col_character()),
    na = c("", "NA"), progress = FALSE, show_col_types = FALSE)
  as.data.frame(d, stringsAsFactors = FALSE)
}
num_col <- function(d, col, label, file) {
  raw <- d[[col]]
  v <- suppressWarnings(as.numeric(raw))
  bad <- !is.na(raw) & nzchar(trimws(raw)) & (is.na(v) | !is.finite(v))
  if (any(bad))
    problem(sprintf("In %s, the %s value \"%s\" (study %s) is not a number.",
      file, label, raw[which(bad)[1]], d$study_id[which(bad)[1]]))
  v
}
needs_cols <- function(d, cols, file) {
  miss <- setdiff(cols, names(d))
  if (length(miss))
    problem(sprintf("%s is missing these columns: %s.", file, paste(miss, collapse = ", ")))
}

started <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
log_lines <- c("Network meta-analysis (R/27N)", paste("Started:", started))
spec <- NULL
input_hashes <- list()

write_status <- function(status, message, extra = list()) {
  exec <- data.frame(status = status, message = message,
    analysis_id = if (is.null(spec$analysis_id)) "" else as.character(spec$analysis_id),
    stringsAsFactors = FALSE)
  readr::write_csv(exec, file.path(out_dir, "nma_execution_summary.csv"), na = "")
  log_lines <<- c(log_lines, paste("Status:", status), paste("Message:", message))
  writeLines(log_lines, log_path, useBytes = TRUE)
  summary <- c(list(contract = "nma-engine-v1", status = status, message = message,
    spec = spec, input_sha256 = input_hashes,
    R = R.version.string,
    packages = list(netmeta = as.character(utils::packageVersion("netmeta")),
      meta = as.character(utils::packageVersion("meta")))), extra)
  jsonlite::write_json(summary, file.path(out_dir, "nma_result_summary.json"),
    auto_unbox = TRUE, null = "null", pretty = TRUE, digits = NA)
  invisible(summary)
}

run <- function() {
  # ---------- 1. Specification ----------
  if (!file.exists(spec_path)) problem("The analysis settings file (nma_spec.json) is missing.")
  input_hashes[["nma_spec.json"]] <<- sha(spec_path)
  spec <<- jsonlite::read_json(spec_path, simplifyVector = TRUE)
  allowed_measure <- list(BINARY = c("OR", "RR"), CONTINUOUS = c("MD", "SMD"), TIME_TO_EVENT = "HR")
  for (f in c("analysis_id", "outcome", "outcome_type", "effect_measure",
    "reference_treatment", "small_values", "method_tau"))
    if (!is_one_text(spec[[f]])) problem(sprintf("The analysis setting \"%s\" is missing.", f))
  if (!spec$outcome_type %in% names(allowed_measure))
    problem("The outcome type must be BINARY, CONTINUOUS or TIME_TO_EVENT.")
  if (!spec$effect_measure %in% allowed_measure[[spec$outcome_type]])
    problem(sprintf("The effect measure %s cannot be used for a %s outcome.",
      spec$effect_measure, tolower(spec$outcome_type)))
  if (!spec$small_values %in% c("GOOD", "BAD"))
    problem("Say whether lower values are better (GOOD) or worse (BAD).")
  if (!spec$method_tau %in% c("REML", "DL", "ML"))
    problem("The between-study variance method must be REML, DL or ML.")
  if (!is_one_num(spec$confidence_level) || spec$confidence_level <= .5 || spec$confidence_level >= 1)
    problem("The confidence level must be a number between 0.5 and 1, for example 0.95.")
  binary <- spec$outcome_type == "BINARY"
  if (binary && (!is_one_num(spec$zero_event_increment) || spec$zero_event_increment < 0))
    problem("Set the value added to studies with zero events (for example 0.5).")
  ratio <- spec$effect_measure %in% c("OR", "RR", "HR")
  ref <- trimws(spec$reference_treatment)
  level <- spec$confidence_level

  have_arm <- file.exists(arm_path); have_con <- file.exists(con_path)
  if (!have_arm && !have_con) problem("No study data were provided for this analysis.")
  if (have_arm && spec$outcome_type == "TIME_TO_EVENT")
    problem("Time-to-event outcomes need reported comparisons (for example HR with CI), not arm data.")

  studies <- data.frame(study_id = character(), data_source = character(), treatments = character(),
    used = logical(), reason = character(), stringsAsFactors = FALSE)
  add_study <- function(id, source, trts, used, reason)
    studies <<- rbind(studies, data.frame(study_id = id, data_source = source,
      treatments = paste(trts, collapse = "; "), used = used, reason = reason, stringsAsFactors = FALSE))
  check_names <- function(x, file) {
    if (any(!nzchar(x))) problem(sprintf("%s has a row without a treatment name.", file))
    if (any(grepl(":", x, fixed = TRUE)))
      problem(sprintf("Treatment names cannot contain \":\" (found \"%s\").", x[grepl(":", x, fixed = TRUE)][1]))
  }
  arm_n <- data.frame(study_id = character(), treatment = character(), n = numeric(), stringsAsFactors = FALSE)
  arm_values <- NULL
  pieces <- list()
  arm_pairwise <- NULL
  warnings <- character()

  # ---------- 2. Arm-level data ----------
  if (have_arm) {
    input_hashes[["nma_arm_data.csv"]] <<- sha(arm_path)
    a <- read_csv_text(arm_path); file <- "The arm data file"
    vals <- if (binary) c("n", "events") else c("n", "mean", "sd")
    needs_cols(a, c("study_id", "treatment", vals), file)
    if (!nrow(a)) problem("The arm data file has no rows.")
    a$study_id <- txt(a$study_id); a$treatment <- txt(a$treatment)
    if (any(!nzchar(a$study_id))) problem("The arm data file has a row without a study ID.")
    check_names(a$treatment, file)
    for (v in vals) a[[v]] <- num_col(a, v, v, "the arm data file")
    dup <- duplicated(a[c("study_id", "treatment")])
    if (any(dup))
      problem(sprintf("Study %s has two arms with the same treatment (%s). Merge or rename them in the treatment step.",
        a$study_id[dup][1], a$treatment[dup][1]))
    has <- stats::complete.cases(a[vals])
    for (id in unique(a$study_id)) {
      rows <- a$study_id == id
      if (!any(has[rows])) { add_study(id, "arm", a$treatment[rows], FALSE, "No data for this outcome"); next }
      if (!all(has[rows]))
        problem(sprintf("Study %s has data for some arms but not for %s. Add the missing values or remove that arm in the treatment step.",
          id, paste(a$treatment[rows & !has], collapse = ", ")))
      if (sum(rows) < 2L) problem(sprintf("Study %s has only one treatment arm.", id))
    }
    a <- a[has, , drop = FALSE]
    if (nrow(a)) {
      first_bad <- function(bad, what) if (any(bad)) { i <- which(bad)[1]
        problem(sprintf("Study %s, arm %s: %s (found %s).", a$study_id[i], a$treatment[i], what,
          format(if (what == "the standard deviation must be above 0") a$sd[i] else if (grepl("events", what)) a$events[i] else a$n[i], digits = 15)))
      }
      first_bad(a$n <= 0 | a$n != round(a$n), "the number of participants must be a whole number above 0")
      if (binary) first_bad(a$events < 0 | a$events > a$n | a$events != round(a$events),
        "the number of events must be a whole number between 0 and the number of participants")
      if (!binary) first_bad(a$sd <= 0, "the standard deviation must be above 0")
      arm_n <- a[c("study_id", "treatment", "n")]
      arm_values <- a[c("study_id", "treatment", vals)]
      ids <- unique(a$study_id)
      split_arms <- split(a, factor(a$study_id, levels = ids))
      k <- max(vapply(split_arms, nrow, integer(1)))
      # Wide layout (one row per study), the standard input of pairwise().
      wide <- data.frame(.studlab = ids, stringsAsFactors = FALSE)
      vars <- c("treatment", vals)
      for (v in vars) for (j in seq_len(k)) {
        empty <- if (v == "treatment") NA_character_ else NA_real_
        wide[[paste0(".", v, j)]] <- unname(vapply(split_arms, function(s) if (j <= nrow(s)) s[[v]][j] else empty, empty))
      }
      lst <- function(v) as.call(c(as.name("list"), lapply(paste0(".", v, seq_len(k)), as.name)))
      cl <- list(quote(meta::pairwise), treat = lst("treatment"), n = lst("n"), studlab = quote(.studlab),
        data = quote(wide), sm = spec$effect_measure)
      if (binary) { cl$event <- lst("events"); cl$incr <- spec$zero_event_increment
      } else { cl$mean <- lst("mean"); cl$sd <- lst("sd") }
      pw <- suppressWarnings(eval(as.call(cl)))
      # Kept whole: netmeta uses the arm counts to build the correct
      # within-study covariance of multi-arm studies for REML/ML.
      arm_pairwise <- pw
      pw <- data.frame(studlab = as.character(pw$studlab), treat1 = as.character(pw$treat1),
        treat2 = as.character(pw$treat2), TE = pw$TE, seTE = pw$seTE, stringsAsFactors = FALSE)
      ok <- is.finite(pw$TE) & is.finite(pw$seTE) & pw$seTE > 0
      for (id in ids) {
        r <- pw$studlab == id
        if (!any(ok[r])) { add_study(id, "arm", split_arms[[id]]$treatment, FALSE,
          "No effect can be estimated (for example, no events in any arm)"); next }
        if (!all(ok[r]))
          problem(sprintf("For study %s, some comparisons cannot be estimated (for example, two arms without events). Check the values.", id))
        add_study(id, "arm", split_arms[[id]]$treatment, TRUE, "")
      }
      pieces$arm <- pw[ok, , drop = FALSE]
    }
  }

  # ---------- 3. Reported comparisons ----------
  if (have_con) {
    input_hashes[["nma_contrast_data.csv"]] <<- sha(con_path)
    cdat <- read_csv_text(con_path); file <- "The comparison data file"
    needs_cols(cdat, c("study_id", "treatment_1", "treatment_2", "effect", "lower_ci", "upper_ci", "ci_level"), file)
    if (!nrow(cdat)) problem("The comparison data file has no rows.")
    cdat$study_id <- txt(cdat$study_id)
    if (any(!nzchar(cdat$study_id))) problem("The comparison data file has a row without a study ID.")
    cdat$treatment_1 <- txt(cdat$treatment_1); cdat$treatment_2 <- txt(cdat$treatment_2)
    check_names(c(cdat$treatment_1, cdat$treatment_2), file)
    if (any(cdat$treatment_1 == cdat$treatment_2)) problem("A comparison has the same treatment on both sides.")
    both <- intersect(cdat$study_id, studies$study_id)
    if (length(both)) problem(sprintf("Study %s appears in both the arm data and the comparison data. Use one of them.", both[1]))
    vals <- c("effect", "lower_ci", "upper_ci", "ci_level")
    for (v in vals) cdat[[v]] <- num_col(cdat, v, v, "the comparison data file")
    has <- stats::complete.cases(cdat[vals])
    for (id in unique(cdat$study_id)) {
      r <- cdat$study_id == id
      tr <- unique(c(cdat$treatment_1[r], cdat$treatment_2[r]))
      if (!any(has[r])) { add_study(id, "comparison", tr, FALSE, "No data for this outcome"); next }
      if (!all(has[r])) problem(sprintf("Study %s has values for some comparisons but not for others.", id))
      pairs <- paste(pmin(cdat$treatment_1[r], cdat$treatment_2[r]), pmax(cdat$treatment_1[r], cdat$treatment_2[r]))
      if (anyDuplicated(pairs)) problem(sprintf("Study %s reports the same comparison twice.", id))
      need <- choose(length(tr), 2)
      if (length(tr) > 2L && sum(r) != need)
        problem(sprintf("Study %s compares %d treatments, so all %d comparisons between them are needed.", id, length(tr), need))
      add_study(id, "comparison", tr, TRUE, "")
    }
    cdat <- cdat[has, , drop = FALSE]
    if (nrow(cdat)) {
      if (any(cdat$ci_level <= .5 | cdat$ci_level >= 1)) problem("Each comparison's confidence level must be between 0.5 and 1.")
      bad <- cdat$lower_ci > cdat$effect | cdat$upper_ci < cdat$effect | cdat$lower_ci >= cdat$upper_ci
      if (any(bad)) problem(sprintf("For study %s, the effect is not inside its confidence interval.", cdat$study_id[which(bad)[1]]))
      if (ratio && any(cdat$lower_ci <= 0)) problem(sprintf("A %s and its confidence interval must be above 0.", spec$effect_measure))
      tf <- if (ratio) log else identity
      z <- stats::qnorm(1 - (1 - cdat$ci_level) / 2)
      pieces$con <- data.frame(studlab = cdat$study_id, treat1 = cdat$treatment_1, treat2 = cdat$treatment_2,
        TE = tf(cdat$effect), seTE = (tf(cdat$upper_ci) - tf(cdat$lower_ci)) / (2 * z), stringsAsFactors = FALSE)
    }
  }

  # ---------- 4. Network checks ----------
  pw <- do.call(rbind, unname(pieces))
  if (is.null(pw) || !nrow(pw)) problem("No study has usable data for this outcome.")
  rownames(pw) <- NULL
  trts <- sort(unique(c(pw$treat1, pw$treat2)))
  if (length(trts) < 3L)
    problem("A network needs at least three treatments. For two treatments, use \"Compare two treatments\".")
  if (!ref %in% trts)
    problem(sprintf("The reference treatment \"%s\" is not in the network. Choose one of: %s.", ref, paste(trts, collapse = ", ")))
  cn <- netmeta::netconnection(pw$treat1, pw$treat2, pw$studlab)
  if (cn$n.subnets > 1L) {
    parts <- vapply(sort(unique(cn$subnet)), function(g) paste(sort(unique(c(cn$treat1[cn$subnet == g],
      cn$treat2[cn$subnet == g]))), collapse = ", "), character(1))
    problem(paste0("The treatments do not form one connected network. Separate parts: ",
      paste(sprintf("(%d) %s", seq_along(parts), parts), collapse = "; "),
      ". Analyse the parts separately, or add studies that link them."), status = "NOT_CONNECTED")
  }

  # ---------- 5. Analysis ----------
  sv <- if (spec$small_values == "GOOD") "desirable" else "undesirable"
  multi_arm <- sum(table(pw$studlab) > 1L)
  arm_only <- is.null(pieces$con)
  if (!arm_only && multi_arm > 0L && spec$method_tau != "DL")
    warnings <- c(warnings, paste("Some data are reported comparisons. For studies with more than two treatments,",
      "the between-study variance was estimated without their within-study correlation."))
  fit <- function() if (arm_only)
    netmeta::netmeta(arm_pairwise, sm = spec$effect_measure, common = TRUE, random = TRUE,
      reference.group = ref, small.values = sv, method.tau = spec$method_tau,
      level = level, level.ma = level, warn = FALSE)
  else
    netmeta::netmeta(TE = pw$TE, seTE = pw$seTE, treat1 = pw$treat1, treat2 = pw$treat2,
      studlab = pw$studlab, sm = spec$effect_measure, common = TRUE, random = TRUE,
      reference.group = ref, small.values = sv, method.tau = spec$method_tau,
      level = level, level.ma = level, warn = FALSE)
  nm <- tryCatch(fit(),
    error = function(e) {
      if (grepl("multi-arm", conditionMessage(e), ignore.case = TRUE))
        problem(paste("The comparisons reported for a study with more than two treatments do not fit together. Check the values.",
          conditionMessage(e)))
      # Iterative estimators (REML, ML) can fail to converge in large or
      # sparse networks. Report it; never switch method silently.
      if (spec$method_tau != "DL" && grepl("converge", conditionMessage(e), ignore.case = TRUE))
        problem(sprintf(paste("The between-study variance could not be estimated with %s for this network (the calculation did not converge).",
          "Choose another method (for example DL) as a recorded decision, or check the data."), spec$method_tau),
          status = "NOT_ESTIMABLE")
      stop(e)
    })
  bt <- if (ratio) exp else identity
  ns <- netmeta::netsplit(nm)
  dd <- netmeta::decomp.design(nm)
  rk <- netmeta::netrank(nm, small.values = sv)
  trts <- nm$trts

  # Estimates vs the reference treatment (row treatment vs reference).
  others <- setdiff(trts, ref)
  est <- data.frame(treatment = others, reference = ref, effect_measure = spec$effect_measure,
    effect = bt(nm$TE.random[others, ref]), lower_ci = bt(nm$lower.random[others, ref]),
    upper_ci = bt(nm$upper.random[others, ref]), p_value = nm$pval.random[others, ref],
    te_analysis_scale = nm$TE.random[others, ref], se_analysis_scale = nm$seTE.random[others, ref],
    common_effect = bt(nm$TE.common[others, ref]), common_lower_ci = bt(nm$lower.common[others, ref]),
    common_upper_ci = bt(nm$upper.common[others, ref]),
    direct_studies = nm$A.matrix[others, ref], stringsAsFactors = FALSE)
  rownames(est) <- NULL

  # All pairs (league table, long format): treatment_1 vs treatment_2.
  g <- expand.grid(i = seq_along(trts), j = seq_along(trts)); g <- g[g$i != g$j, ]
  t1 <- trts[g$i]; t2 <- trts[g$j]
  m <- function(M) M[cbind(t1, t2)]
  league <- data.frame(treatment_1 = t1, treatment_2 = t2, effect_measure = spec$effect_measure,
    effect = bt(m(nm$TE.random)), lower_ci = bt(m(nm$lower.random)), upper_ci = bt(m(nm$upper.random)),
    p_value = m(nm$pval.random), te_analysis_scale = m(nm$TE.random), se_analysis_scale = m(nm$seTE.random),
    direct_studies = m(nm$A.matrix), direct_effect = bt(m(nm$TE.direct.random)),
    direct_lower_ci = bt(m(nm$lower.direct.random)), direct_upper_ci = bt(m(nm$upper.direct.random)),
    stringsAsFactors = FALSE)
  rownames(league) <- NULL
  league_display <- as.data.frame(netmeta::netleague(nm, common = FALSE, random = TRUE,
    digits = 2, bracket = "(", separator = " to ", seq = trts)$random, stringsAsFactors = FALSE)
  names(league_display) <- trts

  # Direct comparisons in the network.
  dc <- which(upper.tri(nm$A.matrix) & nm$A.matrix > 0, arr.ind = TRUE)
  used_ids <- studies$study_id[studies$used]
  in_pair <- function(x, y) unique(pw$studlab[(pw$treat1 == x & pw$treat2 == y) | (pw$treat1 == y & pw$treat2 == x)])
  part_n <- function(x, y) { s <- in_pair(x, y); sum(arm_n$n[arm_n$study_id %in% s & arm_n$treatment %in% c(x, y)]) }
  cmp_n <- function(x, y) sum(!in_pair(x, y) %in% arm_n$study_id)
  structure_tab <- data.frame(treatment_1 = rownames(nm$A.matrix)[dc[, 1]], treatment_2 = colnames(nm$A.matrix)[dc[, 2]],
    direct_studies = nm$A.matrix[dc], stringsAsFactors = FALSE)
  structure_tab$participants_from_arm_data <- unname(mapply(part_n, structure_tab$treatment_1, structure_tab$treatment_2))
  structure_tab$studies_without_arm_counts <- unname(mapply(cmp_n, structure_tab$treatment_1, structure_tab$treatment_2))
  structure_tab <- structure_tab[order(structure_tab$treatment_1, structure_tab$treatment_2), ]
  rownames(structure_tab) <- NULL

  # Treatments: size and ranking (P-scores, always with the estimates).
  st <- studies[studies$used, ]
  in_study <- function(t) sum(vapply(strsplit(st$treatments, "; ", fixed = TRUE), function(z) t %in% z, logical(1)))
  treat_tab <- data.frame(treatment = trts, is_reference = trts == ref,
    studies = unname(vapply(trts, in_study, numeric(1))),
    participants_from_arm_data = unname(vapply(trts, function(t) sum(arm_n$n[arm_n$treatment == t & arm_n$study_id %in% used_ids]), numeric(1))),
    p_score = unname(rk$ranking.random[trts]), stringsAsFactors = FALSE)
  treat_tab$p_score_rank <- rank(-treat_tab$p_score, ties.method = "min")

  # Heterogeneity and consistency.
  qd <- dd$Q.decomp; qr <- dd$Q.inc.random
  het <- data.frame(studies = nm$k, treatments = nm$n, pairwise_comparisons = nm$m, designs = nm$d,
    multi_arm_studies = multi_arm,
    model = "random effects", method_tau = spec$method_tau,
    tau2 = nm$tau2, tau = nm$tau, i2 = nm$I2, i2_lower = nm$lower.I2, i2_upper = nm$upper.I2,
    q_total = qd["Total", "Q"], q_total_df = qd["Total", "df"], q_total_p = qd["Total", "pval"],
    q_within_designs = qd["Within designs", "Q"], q_within_designs_df = qd["Within designs", "df"],
    q_within_designs_p = qd["Within designs", "pval"],
    q_between_designs = qd["Between designs", "Q"], q_between_designs_df = qd["Between designs", "df"],
    q_between_designs_p = qd["Between designs", "pval"],
    design_by_treatment_q = qr[1, "Q"], design_by_treatment_df = qr[1, "df"],
    design_by_treatment_p = qr[1, "pval"], stringsAsFactors = FALSE)
  rownames(het) <- NULL

  # Direct vs indirect evidence (back-calculation split per comparison).
  sp <- data.frame(comparison = ns$comparison, direct_studies = ns$k, proportion_direct = ns$prop.random,
    network_effect = bt(ns$random$TE), network_lower_ci = bt(ns$random$lower), network_upper_ci = bt(ns$random$upper),
    direct_effect = bt(ns$direct.random$TE), direct_lower_ci = bt(ns$direct.random$lower), direct_upper_ci = bt(ns$direct.random$upper),
    indirect_effect = bt(ns$indirect.random$TE), indirect_lower_ci = bt(ns$indirect.random$lower), indirect_upper_ci = bt(ns$indirect.random$upper),
    difference = bt(ns$compare.random$TE), difference_lower_ci = bt(ns$compare.random$lower), difference_upper_ci = bt(ns$compare.random$upper),
    difference_p = ns$compare.random$p, stringsAsFactors = FALSE)
  sp <- sp[is.finite(sp$direct_studies) & sp$direct_studies > 0, , drop = FALSE]
  rownames(sp) <- NULL

  studies <- studies[order(!studies$used, studies$study_id), ]; rownames(studies) <- NULL

  # ---------- 6. Write tables (CSV and workbook with the same values) ----------
  tabs <- list(estimates_vs_reference = est, league_table = league, league_table_display = league_display,
    network_structure = structure_tab, treatments_and_ranking = treat_tab,
    heterogeneity_consistency = het, direct_indirect = sp, studies = studies)
  wb <- openxlsx::createWorkbook()
  for (nmz in names(tabs)) {
    readr::write_csv(tabs[[nmz]], file.path(tab_dir, paste0("nma_", nmz, ".csv")), na = "")
    sheet <- substr(nmz, 1, 31); openxlsx::addWorksheet(wb, sheet)
    openxlsx::writeData(wb, sheet, tabs[[nmz]])
  }
  openxlsx::saveWorkbook(wb, file.path(tab_dir, "nma_outputs.xlsx"), overwrite = TRUE)

  # ---------- 7. Figures ----------
  draw <- function(base, w, h, f) {
    grDevices::pdf(paste0(base, ".pdf"), width = w, height = h); f(); grDevices::dev.off()
    grDevices::png(paste0(base, ".png"), width = w, height = h, units = "in", res = 200); f(); grDevices::dev.off()
  }
  draw(file.path(fig_dir, "nma_network_graph"), 7, 7, function()
    netmeta::netgraph(nm, plastic = FALSE, thickness = "number.of.studies", number.of.studies = TRUE,
      pos.number.of.studies = 0.3, points = FALSE, multiarm = FALSE, col = "grey30"))
  draw(file.path(fig_dir, "nma_forest_vs_reference"), 8, max(2.5, 1 + .35 * nm$n), function()
    meta::forest(nm, pooled = "random", reference.group = ref, drop.reference.group = TRUE,
      smlab = sprintf("Random effects, vs %s", ref)))
  # Study-level forest plot of each directly compared pair "A vs B" (netsplit
  # order). Study rows show the study data and the study effect of A vs B; the
  # two summary rows are this model's direct and network estimates of A vs B.
  # No pairwise pooling: nothing here is a number the tables do not hold.
  pairs <- ns$comparison[is.finite(ns$k) & ns$k > 0]
  cols <- if (!is.null(pieces$con) || is.null(arm_values)) "effect" else if (binary) "binary" else "continuous"
  arm_cell <- function(id, t, v) { r <- arm_values$study_id == id & arm_values$treatment == t
    if (any(r)) arm_values[[v]][r][1] else NA_real_ }
  rows <- list()
  for (cmp in pairs) {
    ab <- strsplit(cmp, ":", fixed = TRUE)[[1]]; A <- ab[1]; B <- ab[2]
    st_rows <- pw[(pw$treat1 == A & pw$treat2 == B) | (pw$treat1 == B & pw$treat2 == A), , drop = FALSE]
    st_rows <- st_rows[order(st_rows$studlab), , drop = FALSE]; sgn <- ifelse(st_rows$treat1 == A, 1, -1)
    i <- match(cmp, ns$comparison)
    blk <- data.frame(block = paste0(A, " (1) vs ", B, " (2)"), label = st_rows$studlab, TE = sgn * st_rows$TE,
      seTE = st_rows$seTE, kind = "square", stringsAsFactors = FALSE)
    for (v in setdiff(names(arm_values), c("study_id", "treatment"))) {
      blk[[paste0(v, "_1")]] <- vapply(st_rows$studlab, arm_cell, numeric(1), t = A, v = v)
      blk[[paste0(v, "_2")]] <- vapply(st_rows$studlab, arm_cell, numeric(1), t = B, v = v)
    }
    summ <- data.frame(block = blk$block[1], label = c("Direct estimate (network model)", "Network estimate"),
      TE = c(ns$direct.random$TE[i], ns$random$TE[i]), seTE = c(ns$direct.random$seTE[i], ns$random$seTE[i]),
      kind = "diamond", stringsAsFactors = FALSE)
    for (v in setdiff(names(blk), names(summ))) summ[[v]] <- NA_real_
    rows[[length(rows) + 1L]] <- rbind(blk, summ[names(blk)])
  }
  fd <- do.call(rbind, rows); rownames(fd) <- NULL
  te_lab <- if (ratio) paste0("log", spec$effect_measure) else spec$effect_measure
  lay <- switch(cols,
    binary = list(c("studlab", "events_1", "n_1", "events_2", "n_2"), c("Study", "Events (1)", "Total (1)", "Events (2)", "Total (2)")),
    continuous = list(c("studlab", "mean_1", "sd_1", "n_1", "mean_2", "sd_2", "n_2"),
      c("Study", "Mean (1)", "SD (1)", "Total (1)", "Mean (2)", "SD (2)", "Total (2)")),
    effect = list(c("studlab", "TE", "seTE"), c("Study", te_lab, paste0("SE(", te_lab, ")"))))
  fm <- suppressWarnings(meta::metagen(TE = fd$TE, seTE = fd$seTE, studlab = fd$label, data = fd, sm = spec$effect_measure,
    subgroup = fd$block, common = FALSE, random = FALSE, overall = FALSE, overall.hetstat = FALSE,
    test.subgroup = FALSE, print.subgroup.name = FALSE, level = level))
  # Which side favours treatment (1) follows the recorded outcome direction.
  fav <- if (spec$small_values == "GOOD") c("Favours (1)", "Favours (2)") else c("Favours (2)", "Favours (1)")
  colour <- ifelse(fd$kind == "square", "#F4A6B4", ifelse(fd$label == "Network estimate", "#2BB34A", "grey75"))
  draw(file.path(fig_dir, "nma_forest_direct"), max(10, 6.5 + 0.9 * length(lay[[1]])), 1.4 + .3 * (nrow(fd) + 2 * length(pairs)), function()
    meta::forest(fm, leftcols = lay[[1]], leftlabs = lay[[2]], rightcols = c("effect", "ci"),
      rightlabs = c(spec$effect_measure, sprintf("%g%%-CI", 100 * level)), type.study = fd$kind, weight.study = "same",
      col.square = colour, col.square.lines = ifelse(fd$kind == "square", "#E07A8E", "black"), col.study = "black",
      digits = 2, digits.se = 3, digits.mean = 2, digits.sd = 2, smlab = "", label.left = fav[1], label.right = fav[2],
      hetstat = FALSE, fontsize = 9, new = TRUE))

  # ---------- 8. Summary ----------
  files <- list.files(out_dir, recursive = TRUE, full.names = TRUE)
  files <- files[!basename(files) %in% c("nma_result_summary.json", "nma_execution_summary.csv")]
  rel <- substring(files, nchar(out_dir) + 2L)
  log_lines <<- c(log_lines, if (length(warnings)) paste("Note:", warnings),
    sprintf("Studies used: %d of %d; treatments: %d; comparisons: %d; designs: %d",
      sum(studies$used), nrow(studies), nm$n, nm$m, nm$d),
    sprintf("Between-study variance (%s): tau2 = %.6g; I2 = %.4g", spec$method_tau, nm$tau2, nm$I2),
    sprintf("Design-by-treatment test: Q = %.6g, df = %d, p = %.4g", het$design_by_treatment_q,
      as.integer(het$design_by_treatment_df), het$design_by_treatment_p))
  write_status("PASS", "Network meta-analysis completed.", list(
    counts = list(studies_used = sum(studies$used), studies_left_out = sum(!studies$used),
      treatments = nm$n, pairwise_comparisons = nm$m, designs = nm$d),
    key_numbers = list(tau2 = nm$tau2, i2 = nm$I2, design_by_treatment_p = het$design_by_treatment_p),
    warnings = as.list(warnings),
    output_sha256 = stats::setNames(lapply(files, sha), rel)))
}

tryCatch(run(), nma_problem = function(e) write_status(e$status, conditionMessage(e)))
invisible(NULL)
})
