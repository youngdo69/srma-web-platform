# Network meta-analysis report: Methods/Results text, Word report, supplement
# workbook, PRISMA-NMA items, reporting checklist coverage and the QC checks
# of the publication QC policy, section 6. Deterministic and offline: no AI.
#
# Every number in the text is written through a traced segment and can be
# recomputed from the R/27N tables, a plan setting or a recorded decision
# (web_nma_report_check). Literal text segments never contain digits, so a
# number cannot enter the text without a source.
# Requires web/R/core.R (web_assert, web_sha) and web/R/nma.R (network geometry). Word output needs officer and
# flextable (scientific runtime); the text and checks need base R only.

# TRUE when the outcome name already holds the time point (same rule as
# web_nma_manuscript_what in web/R/nma.R).
web_nma_tp_in_outcome <- function(p) {
  o <- as.character(p$outcome); t <- trimws(as.character(p$timepoint))
  length(o) && length(t) && nzchar(t[1]) && grepl(tolower(t[1]), tolower(o[1]), fixed = TRUE)
}
web_nma_report_table_names <- function() c("estimates_vs_reference", "league_table", "league_table_display",
  "network_structure", "treatments_and_ranking", "heterogeneity_consistency", "direct_indirect", "studies")

web_nma_report_tables <- function(root) {
  dir <- file.path(root, "results/network_meta_analysis/tables")
  stats::setNames(lapply(web_nma_report_table_names(), function(n) utils::read.csv(file.path(dir, paste0("nma_", n, ".csv")),
    check.names = FALSE, stringsAsFactors = FALSE, na.strings = "")), web_nma_report_table_names())
}

# ---- Formatting (shared by the writer and the checker) ----------------------
web_nma_fmt <- function(v, kind) {
  v <- suppressWarnings(as.numeric(v))
  if (length(v) != 1L || is.na(v)) return("not estimable")
  switch(kind,
    est = formatC(v, digits = 2, format = "f"),
    tau2 = formatC(v, digits = 3, format = "f"),
    stat = formatC(v, digits = 2, format = "f"),
    pscore = formatC(v, digits = 2, format = "f"),
    percent = paste0(formatC(100 * v, digits = 0, format = "f"), "%"),
    count = format(as.integer(round(v)), scientific = FALSE),
    level = format(as.integer(round(100 * v)), scientific = FALSE),
    plain = format(v, scientific = FALSE),
    p = if (v < 0.001) "P < 0.001" else paste0("P = ", formatC(v, digits = 3, format = "f")),
    stop("Unknown number format."))
}

# Counts the text uses, each computed from the R/27N tables only.
web_nma_report_derived <- function(tables) {
  st <- tables$studies; used <- toupper(as.character(st$used)) == "TRUE"
  di <- tables$direct_indirect; split <- is.finite(suppressWarnings(as.numeric(di$indirect_effect)))
  dp <- suppressWarnings(as.numeric(di$difference_p))
  g <- web_nma_report_geometry(tables); est <- tables$estimates_vs_reference
  ev <- web_nma_evidence_vs(g, est$treatment, est$reference[[1]])
  list(loops = g$loops, inconsistency_df = g$inconsistency_df,
    vs_mixed = sum(ev %in% "MIXED"), vs_direct = sum(ev %in% "DIRECT_ONLY"), vs_indirect = sum(ev %in% "INDIRECT_ONLY"),
    studies_used = sum(used), studies_left_out = sum(!used), treatments = nrow(tables$treatments_and_ranking),
    direct_comparisons = nrow(tables$network_structure),
    multi_arm = as.numeric(tables$heterogeneity_consistency$multi_arm_studies[[1]]),
    participants = sum(as.numeric(tables$treatments_and_ranking$participants_from_arm_data), na.rm = TRUE),
    split_comparisons = sum(split), split_disagree = sum(split & !is.na(dp) & dp < 0.05),
    studies_without_arm_counts = sum(used & st$data_source != "arm"))
}

# Network geometry of the analysed studies, with the engine's split (plan §18.1).
web_nma_report_geometry <- function(tables) web_nma_geometry(web_nma_designs_from_studies(tables$studies), tables$direct_indirect)

# Cross-references the text may use: the report's own table and figure labels.
web_nma_report_labels <- function() c(paste("Table", 1:5), paste("Figure", 1:3), paste0("Supplementary Table S", 1:6))

# The study-level forest plot of the directly compared pairs (R/27N); runs
# approved before it existed do not have it.
web_nma_direct_figure <- "results/network_meta_analysis/figures/nma_forest_direct.png"
web_nma_has_direct_figure <- function(packet) !is.null(packet$result$output_hashes[[web_nma_direct_figure]])
# Treatment grouping recorded in the plan: which treatments combine or rename
# reported arm names, and whether each of those has a recorded reason.
web_nma_grouping <- function(p) {
  d <- web_nma_ui_frame_rows(p$dictionary)
  if (!nrow(d)) return(list(any = FALSE, reasons = TRUE, dict = d))
  changed <- unique(d$treatment[trimws(d$arm_label) != trimws(d$treatment)])
  why <- vapply(changed, function(t) any(nzchar(trimws(d$rationale[d$treatment == t]))), logical(1))
  list(any = length(changed) > 0L, changed = changed, reasons = all(why), dict = d)
}
# Notes printed under the league and heterogeneity tables.
web_nma_league_note <- function(p) paste0("Below the diagonal: network estimate (", p$effect_measure,
  ", 95% CI) of the column treatment versus the row treatment. Above the diagonal: direct estimate of the row treatment versus",
  " the column treatment from the studies that compared them head to head; an empty cell means no study compared them directly.")
web_nma_hetero_note <- function() paste("The design-by-treatment test is the random-effects interaction model.",
  "Within-designs and between-designs Q are the common-effect decomposition of the total Q (total = within + between),",
  "so they are not on the same scale as the random-effects test.")

web_nma_measure_name <- function(m) c(OR = "odds ratio", RR = "risk ratio", MD = "mean difference",
  SMD = "standardised mean difference", HR = "hazard ratio")[[m]]
web_nma_method_name <- function(m) c(REML = "restricted maximum likelihood", DL = "the DerSimonian-Laird method",
  ML = "maximum likelihood")[[m]]

# ---- Text writer --------------------------------------------------------------
web_nma_writer <- function(tables, packet) {
  seg <- list()
  add <- function(type, text, src = list()) { seg[[length(seg) + 1L]] <<- c(list(type = type, text = text), src); invisible(text) }
  list(
    t = function(...) { x <- paste0(...); web_assert(!grepl("[0-9]", x), "Report text template contains an untraced number.")
      add("text", x) },
    n = function(table, column, row, kind) add("number", web_nma_fmt(tables[[table]][[column]][[row]], kind),
      list(table = table, column = column, row = row, kind = kind)),
    d = function(name, kind = "count") add("number", web_nma_fmt(web_nma_report_derived(tables)[[name]], kind),
      list(table = "derived", column = name, kind = kind)),
    p = function(field, kind) add("number", web_nma_fmt(packet$plan[[field]], kind), list(table = "plan", column = field, kind = kind)),
    s = function(text, source) add("name", as.character(text), list(source = source)),
    r = function(label) add("ref", label),
    segments = function() seg,
    text = function() paste(vapply(seg, `[[`, "", "text"), collapse = ""))
}

# Names that may appear in the text (they can contain digits, e.g. "10 mg").
web_nma_report_names <- function(packet, tables) {
  p <- packet$plan; r <- packet$result; cert <- packet$result_review$certainty
  list(treatment = unique(c(unlist(p$treatments), tables$treatments_and_ranking$treatment)),
    plan = c(p$outcome, p$timepoint, p$design, p$method_rationale, p$transitivity_note,
      if (length(p$reported_timepoints)) paste(unique(unlist(p$reported_timepoints)), collapse = ", ")),
    software = c(as.character(r$packages$netmeta %||b2% ""), as.character(r$R %||b2% "")),
    certainty = c("high", "moderate", "low", "very low", unlist(lapply(cert %||b2% list(), function(z) {
      why <- as.character(z$reason %||b2% ""); c(why, trimws(sub("[.;[:space:]]+$", "", why))) }))))
}

web_nma_report_text <- function(packet, tables) {
  p <- packet$plan; r <- packet$result; w <- web_nma_writer(tables, packet); D <- web_nma_report_derived(tables)
  G <- web_nma_report_geometry(tables)
  est <- tables$estimates_vs_reference; het <- tables$heterogeneity_consistency; rk <- tables$treatments_and_ranking
  ref <- p$reference_treatment; m <- p$effect_measure
  w$t("## Methods\n\n")
  # A time point already in the outcome name is not repeated ("Response at 6 to 8 weeks at 6 to 8 weeks").
  w$t("We performed a frequentist network meta-analysis of "); w$s(p$outcome, "plan")
  if (!web_nma_tp_in_outcome(p)) { w$t(" at "); w$s(p$timepoint, "plan") }
  if (length(p$reported_timepoints)) { w$t(" (time window; the studies reported "); w$s(paste(unique(unlist(p$reported_timepoints)), collapse = ", "), "plan"); w$t(")") }
  w$t(" with a random-effects model, using the netmeta package (version "); w$s(r$packages$netmeta, "software"); w$t(") in ")
  w$s(r$R, "software"); w$t(". The between-study variance was estimated with ", web_nma_method_name(p$method_tau),
    " and assumed to be common to all comparisons")
  if (nzchar(p$method_rationale %||b2% "")) { w$t(" (reason recorded by the review team: "); w$s(p$method_rationale, "plan"); w$t(")") }
  w$t(". Studies with more than two arms were included with the correlation between their comparisons. Effects are reported as ",
    web_nma_measure_name(m), "s with "); w$p("confidence_level", "level"); w$t("% confidence intervals")
  if (identical(p$outcome_type, "BINARY")) { w$t("; for studies with zero events in an arm, "); w$p("zero_event_increment", "plain")
    w$t(" was added to each cell of that study") }
  grp <- web_nma_grouping(p)
  if (grp$any) { w$t(". Each treatment (network node) and the reported arm names it includes are listed in "); w$r("Table 1")
    w$t("; groupings and renamings were decided by the review team", if (grp$reasons) " with a recorded reason" else "", ".")
  } else { w$t(". The treatments (network nodes) are listed in "); w$r("Table 1")
    w$t("; arm names were used as recorded in the extracted data, without further grouping or renaming.") }
  w$t(" Transitivity was assessed by comparing",
    " study characteristics across comparisons ("); w$r("Supplementary Table S1"); w$t("); the review team judged the studies ",
    if (identical(p$transitivity, "SIMILAR")) "similar enough to compare indirectly" else
      "to raise some concerns about indirect comparisons, which are therefore read with caution", " (")
  w$s(p$transitivity_note, "plan"); w$t("). The geometry of the network was described by its treatments, its directly compared pairs",
    " and whether different studies formed closed loops.")
  if (identical(G$class, "CLOSED_LOOPS")) w$t(" Global inconsistency was assessed with the design-by-treatment interaction test,",
    " and local inconsistency by separating direct and indirect evidence for each comparison (back-calculation method).") else
    w$t(" Because different studies formed no closed loops, inconsistency between direct and indirect evidence could not be assessed,",
      " and the indirect comparisons rest on the transitivity assumption.")
  w$t(
    " Treatments were ranked by P-scores, which were interpreted together with the estimates and their confidence intervals.",
    " The certainty of evidence for each comparison with "); w$s(ref, "treatment")
  w$t(" was judged by the review team.\n\n## Results\n\n")
  w$t("The network included "); w$d("studies_used"); w$t(" studies comparing "); w$d("treatments"); w$t(" treatments, with ")
  w$d("direct_comparisons"); w$t(" directly compared pairs of treatments ("); w$r("Figure 1"); w$t(")")
  if (D$multi_arm > 0) { w$t("; "); w$d("multi_arm"); w$t(if (D$multi_arm == 1) " study had" else " studies had", " more than two arms") }
  if (D$studies_left_out > 0) { w$t(". "); w$d("studies_left_out"); w$t(if (D$studies_left_out == 1) " study was" else " studies were",
    " left out because it had no usable data for this outcome") }
  if (D$participants > 0) { w$t(". Studies with arm-level data included "); w$d("participants"); w$t(" participants")
    if (D$studies_without_arm_counts > 0) w$t(" (studies that reported only effect estimates are not counted)") }
  if (web_nma_has_direct_figure(packet)) { w$t(". The study data and the direct and network estimates of each directly compared pair are shown in ")
    w$r("Figure 3") }
  w$t(". Compared with "); w$s(ref, "treatment"); w$t(" ("); w$r("Table 2"); w$t(", "); w$r("Figure 2"); w$t("):")
  for (i in seq_len(nrow(est))) {
    w$t(if (i == 1L) " " else "; "); w$s(est$treatment[[i]], "treatment"); w$t(", ", m, " ")
    w$n("estimates_vs_reference", "effect", i, "est"); w$t(" (")
    w$n("estimates_vs_reference", "lower_ci", i, "est"); w$t(" to "); w$n("estimates_vs_reference", "upper_ci", i, "est"); w$t(")")
  }
  w$t(". Between-study variance was tau² = "); w$n("heterogeneity_consistency", "tau2", 1L, "tau2"); w$t(" (I² = ")
  w$n("heterogeneity_consistency", "i2", 1L, "percent"); w$t(").")
  parts <- c(vs_mixed = " by direct and indirect evidence", vs_direct = " by direct evidence only", vs_indirect = " by indirect evidence only")
  parts <- parts[vapply(names(parts), function(k) D[[k]] > 0, logical(1))]
  if (length(parts)) { w$t(" Of the comparisons with "); w$s(ref, "treatment"); w$t(",")
    for (k in seq_along(parts)) { w$t(if (k == 1L) " " else if (k == length(parts)) " and " else ", ")
      w$d(names(parts)[k]); w$t(if (D[[names(parts)[k]]] == 1) " was informed" else " were informed", parts[[k]]) }
    w$t(".") }
  qp <- suppressWarnings(as.numeric(het$design_by_treatment_p[[1]]))
  if (identical(G$class, "NO_CLOSED_LOOPS") && identical(G$shape, "STAR")) { w$t(" The network was star-shaped: every study compared a treatment with ")
    w$s(G$centre, "treatment"); w$t(", so the other treatments were compared with each other only indirectly, and inconsistency could not be assessed because there were no closed loops.")
  } else if (identical(G$class, "NO_CLOSED_LOOPS")) w$t(" The network had no closed loops, so treatments that no study compared were compared only indirectly,",
    " and inconsistency could not be assessed.") else if (identical(G$class, "MULTI_ARM_LOOPS_ONLY"))
    w$t(" The only closed loops in the network were within studies with more than two arms, so inconsistency could not be assessed.") else if (is.na(qp))
    w$t(" The test of inconsistency could not be computed.") else {
    w$t(" The network had "); w$d("loops"); w$t(if (D$loops == 1) " independent closed loop." else " independent closed loops.")
    w$t(" The design-by-treatment test gave Q = "); w$n("heterogeneity_consistency", "design_by_treatment_q", 1L, "stat")
    w$t(" with "); w$n("heterogeneity_consistency", "design_by_treatment_df", 1L, "count"); w$t(" degrees of freedom (")
    w$n("heterogeneity_consistency", "design_by_treatment_p", 1L, "p")
    w$t(if (qp < 0.05) "), suggesting inconsistency between direct and indirect evidence" else
      "), with no clear evidence of inconsistency (this does not prove consistency)")
    w$t(". Direct and indirect estimates differed (P < "); w$s("0.05", "threshold"); w$t(") for "); w$d("split_disagree")
    w$t(" of "); w$d("split_comparisons"); w$t(" comparisons that could be split ("); w$r("Supplementary Table S3"); w$t(").")
  }
  top <- which(as.numeric(rk$p_score_rank) == 1)
  w$t(" By P-score, ")
  for (j in seq_along(top)) { if (j > 1) w$t(" and "); w$s(rk$treatment[[top[j]]], "treatment"); w$t(" (P-score ")
    w$n("treatments_and_ranking", "p_score", top[j], "pscore"); w$t(")") }
  w$t(" ranked highest; rankings are uncertain and are read together with the estimates and their confidence intervals.")
  cert <- packet$result_review$certainty
  if (length(cert)) {
    w$t(" The review team judged the certainty of evidence as")
    for (k in seq_along(cert)) { w$t(if (k == 1L) " " else "; "); w$s(tolower(cert[[k]]$rating), "certainty"); w$t(" for ")
      w$s(cert[[k]]$treatment, "treatment"); w$t(" versus "); w$s(ref, "treatment")
      # The reason the review team recorded for the rating (GRADE: say why).
      why <- trimws(sub("[.;[:space:]]+$", "", as.character(cert[[k]]$reason %||b2% "")))
      if (length(why) == 1L && nzchar(why)) { w$t(" (reason: "); w$s(why, "certainty"); w$t(")") } }
    w$t(" ("); w$r("Table 2"); w$t(").")
  }
  w$t("\n")
  list(text = w$text(), segments = w$segments())
}

# Independent check: the text is exactly its segments; every number segment is
# recomputed from its source; names are known; literal text has no digits.
web_nma_report_check <- function(text, segments, packet, tables) {
  problems <- character()
  if (!identical(paste(vapply(segments, `[[`, "", "text"), collapse = ""), text))
    problems <- c(problems, "The report text differs from its traced parts.")
  names_ok <- web_nma_report_names(packet, tables); D <- web_nma_report_derived(tables); n <- 0L
  for (s in segments) {
    if (identical(s$type, "text") && grepl("[0-9]", s$text)) problems <- c(problems, paste0("Untraced number in: ", s$text))
    if (identical(s$type, "number")) { n <- n + 1L
      v <- switch(s$table, derived = D[[s$column]], plan = packet$plan[[s$column]],
        if (!is.null(tables[[s$table]]) && s$column %in% names(tables[[s$table]]) && s$row <= nrow(tables[[s$table]]))
          tables[[s$table]][[s$column]][[s$row]] else NA)
      if (!identical(web_nma_fmt(v, s$kind), s$text))
        problems <- c(problems, sprintf("The number \"%s\" does not match %s %s.", s$text, s$table, s$column)) }
    if (identical(s$type, "ref") && !s$text %in% web_nma_report_labels())
      problems <- c(problems, sprintf("Unknown cross-reference in the text: \"%s\".", s$text))
    if (identical(s$type, "name")) {
      ok <- if (identical(s$source, "threshold")) identical(s$text, "0.05") else s$text %in% names_ok[[s$source]]
      if (!isTRUE(ok)) problems <- c(problems, sprintf("Unknown name in the text: \"%s\".", s$text)) }
  }
  list(status = if (length(problems)) "FAIL" else "PASS", numbers_checked = n, problems = as.list(unique(problems)))
}

# ---- Reporting items ------------------------------------------------------------
# NMA-specific items of PRISMA-NMA (Hutton B, et al. Ann Intern Med 2015;162:777-84),
# with short titles, and where this report covers them. Other PRISMA items are
# completed in the manuscript from the review's records.
web_nma_prisma_items <- function() data.frame(
  item = c("S1", "S2", "S3", "S4", "S5", "Methods", "Results", "Results", "Results", "Methods"),
  topic = c("Geometry of the network (methods)", "Assessment of inconsistency (methods)", "Presentation of network structure",
    "Summary of network geometry", "Exploration for inconsistency (results)", "Treatment nodes and their definitions",
    "Summary of all pairwise effects (league table)", "Treatment ranking with its uncertainty", "Certainty of evidence per comparison",
    "Handling of multi-arm studies and choice of model"),
  where = c("Methods text; Table 1; Supplementary Table S1", "Methods text", "Figure 1", "Results text; Table 1; Table 2 (evidence per comparison); Supplementary Table S2",
    "Results text; Table 4; Supplementary Table S3", "Table 1", "Table 3", "Table 5; Results text", "Table 2; Results text", "Methods text"),
  stringsAsFactors = FALSE)

# Coverage of the reporting checklist taken from the benchmark NMA (plan §12.4).
web_nma_ho_coverage <- function() data.frame(
  item = c("Node definition table", "Transitivity table by comparison", "Outcomes at several time points",
    "Continuous outcomes: SMD, change scores, median/IQR conversion", "SMD re-expressed on a familiar scale",
    "Forest plot against the reference", "League table of all pairs", "Ranking with uncertainty",
    "Global and local inconsistency", "Sensitivity analyses when inconsistency is found", "Comparison-adjusted funnel plot",
    "Risk of bias per study", "Certainty per comparison", "PRISMA-NMA items", "Registration and data availability"),
  status = c("Produced", "Produced", "Supported: one network per outcome and time point (separate plans)",
    "Partly: SMD supported; values must be as verified (no conversion or imputation in v1)", "Not in v1",
    "Produced", "Produced", "Produced (P-score with caution)", "Produced", "Supported: researcher-chosen reruns, each saved as a version",
    "Not in v1", "Produced when risk of bias is recorded (Supplementary Table S2)", "Produced (researcher judgment, v1)",
    "Produced (Supplementary Table S4)", "Not in v1: the report has no registration or data availability section; add them from the review's records"),
  stringsAsFactors = FALSE)

# ---- Publication QC policy, section 6 (network meta-analysis) -------------------
web_nma_qc_section6 <- function(packet, tables, text, check, has_characteristics, rob_studies) {
  p <- packet$plan; het <- tables$heterogeneity_consistency; st <- tables$studies
  used <- st$study_id[toupper(as.character(st$used)) == "TRUE"]
  row <- function(check_name, status, detail) data.frame(check = check_name, status = status, detail = detail, stringsAsFactors = FALSE)
  qp <- suppressWarnings(as.numeric(het$design_by_treatment_p[[1]]))
  warn <- unlist(packet$result$warnings)
  multi_warn <- any(grepl("within-study correlation", warn, fixed = TRUE))
  cert <- packet$result_review$certainty; others <- tables$estimates_vs_reference$treatment
  G <- web_nma_report_geometry(tables); edf <- suppressWarnings(as.numeric(het$design_by_treatment_df[[1]]))
  geo_ok <- identical(as.numeric(G$inconsistency_df), if (is.na(edf)) 0 else edf) && G$treatments == nrow(tables$treatments_and_ranking)
  rbind(
    row("Connected network", if (nrow(tables$treatments_and_ranking) == length(unlist(p$treatments)) && nrow(tables$estimates_vs_reference) ==
      length(unlist(p$treatments)) - 1L) "PASS" else "FAIL", "Every planned treatment has an estimate against the reference."),
    row("Direct and indirect comparisons shown", if (nrow(tables$network_structure) > 0L && nrow(tables$league_table) > 0L) "PASS" else "FAIL",
      "Network structure and league table produced."),
    row("Transitivity judgment recorded", if (p$transitivity %in% c("SIMILAR", "SOME_CONCERNS") && nzchar(p$transitivity_note %||b2% ""))
      "PASS" else "FAIL", if (identical(p$transitivity, "SOME_CONCERNS")) "Concerns recorded; indirect results read with caution." else "Recorded by the review team."),
    row("Effect modifiers compared across comparisons", if (has_characteristics) "PASS" else "NOT_ASSESSED",
      if (has_characteristics) "Study characteristics by comparison in Supplementary Table S1." else "No study characteristics were available."),
    row("Multi-arm correlation", if (multi_warn) "WARNING" else "PASS", if (multi_warn)
      "Some multi-arm studies gave only comparisons; their correlation was not used for the between-study variance." else
      "Multi-arm studies were analysed with their within-study correlation."),
    row("Network geometry agrees with the analysis", if (geo_ok) "PASS" else "FAIL", paste0(web_nma_geometry_sentence(G, after_run = TRUE),
      if (!geo_ok) " The degrees of freedom of the inconsistency test or the treatment count differ from the analysis." else "")),
    row("Consistency assessed", if (!identical(G$class, "CLOSED_LOOPS")) "NOT_APPLICABLE" else if (!is.na(qp) && nrow(tables$direct_indirect) > 0L) "PASS" else "FAIL",
      if (!identical(G$class, "CLOSED_LOOPS")) "No closed loops formed by different studies." else "Design-by-treatment test and direct/indirect split reported."),
    row("Model choice recorded", if (identical(p$method_tau, "REML") || nzchar(p$method_rationale %||b2% "")) "PASS" else "FAIL",
      paste("Random effects;", p$method_tau)),
    row("Ranking shown with uncertainty", if (grepl("rankings are uncertain", text, fixed = TRUE)) "PASS" else "FAIL",
      "P-scores are reported with the estimates and a caution."),
    row("No ranking-based recommendation", if (grepl("\\b(recommend|recommended|best treatment|should be used)\\b", text, ignore.case = TRUE))
      "FAIL" else "PASS", "The text does not recommend a treatment from its rank."),
    row("League table produced", if (nrow(tables$league_table_display) == nrow(tables$treatments_and_ranking)) "PASS" else "FAIL", "Table 3."),
    row("Risk of bias per study", if (length(used) && all(used %in% rob_studies)) "PASS" else if (length(rob_studies)) "FAIL" else "NOT_ASSESSED",
      "From the review's risk-of-bias step."),
    row("Certainty per comparison", if (length(cert) && setequal(vapply(cert, function(z) z$treatment, ""), others)) "PASS" else "FAIL",
      "Recorded by the review team when approving the results."),
    row("Every number in the text traces to the analysis", check$status, sprintf("%d numbers checked.", check$numbers_checked)),
    row("PRISMA-NMA items", "PASS", "NMA-specific items and where they are reported: Supplementary Table S4."))
}

# ---- Word report and supplement ---------------------------------------------------
web_nma_png_size <- function(path) {
  b <- readBin(path, "raw", 24L)
  int <- function(x) sum(as.integer(x) * 256^(3:0))
  c(width = int(b[17:20]), height = int(b[21:24]))
}

web_nma_report_display <- function(packet, tables, root) {
  p <- packet$plan; est <- tables$estimates_vs_reference; f2 <- function(v) vapply(v, web_nma_fmt, "", kind = "est")
  ci <- function(e, l, u) paste0(f2(e), " (", f2(l), " to ", f2(u), ")")
  grp <- web_nma_grouping(p); dict <- grp$dict; trk <- tables$treatments_and_ranking
  nodes <- data.frame(Treatment = trk$treatment,
    `Reported as` = vapply(trk$treatment, function(t) paste(dict$arm_label[dict$treatment == t], collapse = "; "), ""),
    Studies = trk$studies, `Participants (arm data)` = trk$participants_from_arm_data,
    `Reason for grouping or renaming` = vapply(trk$treatment, function(t) if (!t %in% grp$changed) "Not grouped or renamed" else
      paste(unique(dict$rationale[dict$treatment == t & nzchar(dict$rationale)]), collapse = "; "), ""),
    check.names = FALSE, stringsAsFactors = FALSE)
  # Nothing grouped or renamed: the two columns would only repeat the names.
  if (!grp$any) nodes <- nodes[c("Treatment", "Studies", "Participants (arm data)")]
  cert <- packet$result_review$certainty
  crt <- function(t, k) { h <- Filter(function(z) identical(z$treatment, t), cert); if (length(h)) as.character(h[[1]][[k]] %||b2% "") else "" }
  estimates <- data.frame(Treatment = est$treatment, `Compared with` = est$reference,
    Estimate = paste(est$effect_measure, ci(est$effect, est$lower_ci, est$upper_ci)),
    `P value` = vapply(est$p_value, function(v) sub("^P [=<] ?", "", web_nma_fmt(v, "p")), ""),
    `Studies comparing directly` = est$direct_studies,
    Evidence = web_nma_evidence_label(web_nma_evidence_vs(web_nma_report_geometry(tables), est$treatment, p$reference_treatment)),
    Certainty = vapply(est$treatment, crt, "", k = "rating"),
    `Reason for certainty` = vapply(est$treatment, crt, "", k = "reason"), check.names = FALSE, stringsAsFactors = FALSE)
  league <- tables$league_table_display; league[is.na(league)] <- ""; league <- cbind(Treatment = names(league), league)
  h <- tables$heterogeneity_consistency
  hetero <- data.frame(Measure = c("Studies", "Treatments", "Designs", "Multi-arm studies", "Between-study variance (tau²)", "I²",
    "Design-by-treatment Q (df), random effects", "Design-by-treatment P, random effects", "Within-designs Q (df), common effect",
    "Between-designs Q (df), common effect"),
    Value = c(h$studies, h$treatments, h$designs, h$multi_arm_studies, web_nma_fmt(h$tau2, "tau2"), web_nma_fmt(h$i2, "percent"),
      paste0(web_nma_fmt(h$design_by_treatment_q, "stat"), " (", h$design_by_treatment_df, ")"),
      sub("^P [=<] ?", "", web_nma_fmt(h$design_by_treatment_p, "p")),
      paste0(web_nma_fmt(h$q_within_designs, "stat"), " (", h$q_within_designs_df, ")"),
      paste0(web_nma_fmt(h$q_between_designs, "stat"), " (", h$q_between_designs_df, ")")), stringsAsFactors = FALSE)
  d <- tables$direct_indirect
  split <- data.frame(Comparison = gsub(":", " vs ", d$comparison, fixed = TRUE), `Direct studies` = d$direct_studies,
    `Proportion direct` = vapply(d$proportion_direct, web_nma_fmt, "", kind = "stat"),
    Network = ci(d$network_effect, d$network_lower_ci, d$network_upper_ci), Direct = ci(d$direct_effect, d$direct_lower_ci, d$direct_upper_ci),
    Indirect = ci(d$indirect_effect, d$indirect_lower_ci, d$indirect_upper_ci),
    `Disagreement P` = vapply(d$difference_p, function(v) sub("^P [=<] ?", "", web_nma_fmt(v, "p")), ""), check.names = FALSE, stringsAsFactors = FALSE)
  rk <- trk[order(as.numeric(trk$p_score_rank)), , drop = FALSE]
  ranking <- data.frame(Rank = rk$p_score_rank, Treatment = rk$treatment, `P-score` = vapply(rk$p_score, web_nma_fmt, "", kind = "pscore"),
    check.names = FALSE, stringsAsFactors = FALSE)
  # Supplement S1: characteristics by comparison; S2: studies with risk of bias.
  prov_path <- file.path(root, "data/processed/network_meta_ready/nma_provenance.csv")
  prov <- if (file.exists(prov_path)) utils::read.csv(prov_path, stringsAsFactors = FALSE, check.names = FALSE, na.strings = "",
    colClasses = "character") else NULL
  sc_path <- file.path(root, "data/processed/extraction/study_characteristics_agent.csv")
  sc <- if (file.exists(sc_path)) utils::read.csv(sc_path, stringsAsFactors = FALSE, colClasses = "character", na.strings = "") else NULL
  rob_path <- file.path(root, "results/risk_of_bias/rob_final_combined.csv")
  rob <- if (file.exists(rob_path)) utils::read.csv(rob_path, stringsAsFactors = FALSE, colClasses = "character", na.strings = "") else NULL
  st <- tables$studies
  report_of <- function(s) if (is.null(prov)) "" else paste(unique(prov$screening_id[prov$study_id == s]), collapse = "; ")
  s1 <- if (is.null(sc) || is.null(prov)) NULL else {
    cols <- intersect(c("study_design", "country", "analysis_population", "total_sample_size", "follow_up", "exposure_timing"), names(sc))
    ids <- unique(prov$study_id)
    rows <- lapply(ids, function(s) { r <- sc[sc$screening_id %in% prov$screening_id[prov$study_id == s], cols, drop = FALSE][1, , drop = FALSE]
      cbind(data.frame(Comparison = st$treatments[match(s, st$study_id)] %||b2% "", Study = s, stringsAsFactors = FALSE), r) })
    out <- do.call(rbind, rows); names(out) <- c("Comparison", "Study", sub("^(.)", "\\U\\1", gsub("_", " ", cols), perl = TRUE)); rownames(out) <- NULL
    out$Comparison <- gsub("; ", " vs ", out$Comparison, fixed = TRUE); out[order(out$Comparison, out$Study), , drop = FALSE] }
  # rob_final_combined.csv (R/37) is long: one row per domain; the overall judgement has domain_id "Overall".
  if (!is.null(rob) && all(c("screening_id", "domain_id", "judgement") %in% names(rob))) rob <- rob[rob$domain_id == "Overall", , drop = FALSE] else rob <- NULL
  rob_col <- if (is.null(rob)) NULL else "judgement"
  s2 <- data.frame(Study = st$study_id, Report = vapply(st$study_id, report_of, ""), Treatments = st$treatments, `Data used` = st$data_source,
    `In the network` = ifelse(toupper(st$used) == "TRUE", "Yes", "No"), `Reason if not` = ifelse(is.na(st$reason), "", st$reason),
    `Risk of bias (overall)` = if (length(rob_col)) vapply(st$study_id, function(s) paste(unique(rob[[rob_col[1]]][rob$screening_id %in%
      strsplit(report_of(s), "; ", fixed = TRUE)[[1]]]), collapse = "; "), "") else "", check.names = FALSE, stringsAsFactors = FALSE)
  rob_studies <- if (length(rob_col)) st$study_id[nzchar(s2$`Risk of bias (overall)`)] else character()
  list(nodes = nodes, estimates = estimates, league = league, hetero = hetero, split = split, ranking = ranking, s1 = s1, s2 = s2,
    rob_studies = rob_studies, notes = list(league = web_nma_league_note(p), hetero = web_nma_hetero_note()))
}
web_nma_ui_frame_rows <- function(x) {
  if (is.data.frame(x)) return(x)
  cols <- unique(unlist(lapply(x, names)))
  as.data.frame(stats::setNames(lapply(cols, function(k) vapply(x, function(r) { v <- r[[k]]; if (is.null(v)) "" else as.character(v) }, "")), cols),
    stringsAsFactors = FALSE)
}

web_nma_report_docx <- function(path, title, text, disp, prisma, coverage, qc, figures) {
  doc <- officer::read_docx()
  ft <- function(d) flextable::autofit(flextable::fontsize(flextable::theme_booktabs(flextable::flextable(d)), size = 8, part = "all"))
  para <- function(doc, x, style = "Normal") officer::body_add_par(doc, x, style = style)
  doc <- para(doc, title, "heading 1")
  doc <- para(doc, "Generated from the approved network meta-analysis. Review and edit before submission.", "Normal")
  for (block in strsplit(text, "\n\n", fixed = TRUE)[[1]]) {
    block <- trimws(block); if (!nzchar(block)) next
    doc <- if (startsWith(block, "## ")) para(doc, sub("^## ", "", block), "heading 2") else para(doc, block)
  }
  tab <- function(doc, caption, d, note = "") { doc <- para(doc, caption, "heading 3"); doc <- flextable::body_add_flextable(doc, ft(d))
    if (nzchar(note)) para(doc, note) else doc }
  doc <- para(doc, "Tables", "heading 2")
  doc <- tab(doc, "Table 1. Treatments (network nodes)", disp$nodes)
  doc <- tab(doc, "Table 2. Estimates against the reference treatment, with certainty of evidence", disp$estimates)
  doc <- tab(doc, "Table 3. League table of all treatment pairs", disp$league, disp$notes$league)
  doc <- tab(doc, "Table 4. Heterogeneity and inconsistency", disp$hetero, disp$notes$hetero)
  doc <- tab(doc, "Table 5. Ranking by P-score (read with the estimates; not the probability of being best)", disp$ranking)
  doc <- para(doc, "Figures", "heading 2")
  for (k in seq_along(figures)) {
    sz <- web_nma_png_size(figures[[k]]); w <- 6.3; h <- w * sz[["height"]] / sz[["width"]]
    doc <- para(doc, names(figures)[k], "heading 3"); doc <- officer::body_add_img(doc, figures[[k]], width = w, height = min(h, 8.5))
  }
  doc <- para(doc, "Supplementary material", "heading 2")
  if (!is.null(disp$s1)) doc <- tab(doc, "Supplementary Table S1. Study characteristics by comparison (transitivity)", disp$s1)
  doc <- tab(doc, "Supplementary Table S2. Studies, data used and risk of bias", disp$s2)
  doc <- tab(doc, "Supplementary Table S3. Direct and indirect evidence by comparison", disp$split)
  doc <- tab(doc, "Supplementary Table S4. PRISMA-NMA items (Hutton et al., Ann Intern Med 2015) and where they are reported", prisma)
  doc <- tab(doc, "Supplementary Table S5. Reporting checklist coverage", coverage)
  doc <- tab(doc, "Supplementary Table S6. Quality checks for network meta-analysis", qc)
  print(doc, target = path); invisible(path)
}

# Builds the whole report inside an approved network analysis version root.
web_nma_report_build <- function(root, packet) {
  web_assert(identical(packet$stage, "APPROVED") && identical(packet$result$status, "PASS"),
    "Build the report from approved network results.")
  for (p in names(packet$result$output_hashes)) web_assert(identical(web_sha(web_inside(file.path(root, p), root)), packet$result$output_hashes[[p]]),
    "An analysis output changed after it was approved.", "ARTIFACT_INTEGRITY_FAILED")
  tables <- web_nma_report_tables(root)
  txt <- web_nma_report_text(packet, tables)
  check <- web_nma_report_check(txt$text, txt$segments, packet, tables)
  web_assert(identical(check$status, "PASS"), paste("The report text failed its numbers check:", paste(unlist(check$problems), collapse = " ")),
    "NUMERIC_CONSISTENCY_FAILED")
  disp <- web_nma_report_display(packet, tables, root)
  qc <- web_nma_qc_section6(packet, tables, txt$text, check, !is.null(disp$s1), disp$rob_studies)
  out <- file.path(root, "results/nma_report"); unlink(out, recursive = TRUE); dir.create(out, recursive = TRUE)
  writeLines(enc2utf8(txt$text), file.path(out, "nma_report_text.md"), useBytes = TRUE)
  figures <- list("Figure 1. Network of treatments (line thickness: number of studies)" = file.path(root, "results/network_meta_analysis/figures/nma_network_graph.png"),
    "Figure 2. Estimates against the reference treatment" = file.path(root, "results/network_meta_analysis/figures/nma_forest_vs_reference.png"))
  if (web_nma_has_direct_figure(packet)) figures[["Figure 3. Study data and estimates for each directly compared pair (1) vs (2); studies with more than two arms appear in each of their pairs"]] <-
    file.path(root, web_nma_direct_figure)
  title <- paste0("Network meta-analysis: ", packet$plan$outcome, if (!web_nma_tp_in_outcome(packet$plan)) paste0(" (", packet$plan$timepoint, ")"))
  web_nma_report_docx(file.path(out, "nma_report.docx"), title, txt$text, disp, web_nma_prisma_items(), web_nma_ho_coverage(), qc, figures)
  sheets <- list(Treatments = disp$nodes, Estimates = disp$estimates, League = disp$league, Heterogeneity = disp$hetero, Ranking = disp$ranking,
    S1_Characteristics = disp$s1, S2_Studies = disp$s2, S3_Direct_indirect = disp$split, S4_PRISMA_NMA = web_nma_prisma_items(),
    S5_Checklist = web_nma_ho_coverage(), S6_QC = qc)
  openxlsx::write.xlsx(Filter(Negate(is.null), sheets), file.path(out, "nma_supplement.xlsx"))
  checks <- list(contract = "nma-report-v1", nma_id = packet$nma_id, text_sha256 = web_sha(file.path(out, "nma_report_text.md")),
    numbers = check, segments = txt$segments, qc_section6 = qc, prisma_nma = web_nma_prisma_items(), checklist = web_nma_ho_coverage())
  jsonlite::write_json(checks, file.path(out, "nma_report_checks.json"), auto_unbox = TRUE, null = "null", na = "null",
    dataframe = "rows", pretty = TRUE, digits = NA)
  list(outputs = file.path("results/nma_report", c("nma_report.docx", "nma_supplement.xlsx", "nma_report_text.md", "nma_report_checks.json")),
    qc = qc, numbers = check)
}
