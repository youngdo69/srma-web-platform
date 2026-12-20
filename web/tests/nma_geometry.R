# Network geometry (plan §18.1): networks without closed loops (star, chain),
# loops only inside multi-arm studies, and closed loops formed by different
# studies are told apart; the class drives the screens, the report text, the
# evidence label per comparison and the QC checks. The inconsistency degrees
# of freedom must equal R/27N's design-by-treatment test. Scientific runtime.
source("web/tests/fixtures/nma_fixture.R")
`%||b2%` <- function(x, y) if (is.null(x) || !length(x) || is.na(x[1])) y else x
source("web/R/nma.R")
source("web/adapter/nma_report.R")

# 1. Classification from designs only (no engine).
g <- function(...) web_nma_geometry(list(...))
star <- g(s1 = c("P", "A"), s2 = c("P", "B"), s3 = c("C", "P"), s4 = c("A", "P"))
stopifnot(star$class == "NO_CLOSED_LOOPS", star$shape == "STAR", star$centre == "P", star$loops == 0L, star$inconsistency_df == 0L,
  all(star$evidence$evidence[star$evidence$direct_studies == 0] == "INDIRECT_ONLY"),
  all(star$evidence$evidence[star$evidence$direct_studies > 0] == "DIRECT_ONLY"))
chain <- g(s1 = c("A", "B"), s2 = c("B", "C"), s3 = c("C", "D"))
stopifnot(chain$class == "NO_CLOSED_LOOPS", chain$shape == "CHAIN", is.na(chain$centre))
multi <- g(s1 = c("A", "B", "C"), s2 = c("A", "B", "C"), s3 = c("A", "D"))
stopifnot(multi$class == "MULTI_ARM_LOOPS_ONLY", multi$loops == 1L, multi$inconsistency_df == 0L,
  !any(multi$evidence$evidence == "MIXED"))
tri <- g(s1 = c("A", "B"), s2 = c("B", "C"), s3 = c("A", "C"))
stopifnot(tri$class == "CLOSED_LOOPS", tri$loops == 1L, tri$inconsistency_df == 1L,
  all(is.na(tri$evidence$evidence)))  # before the run: mixed or direct is not known yet
stopifnot(g(s1 = c("A", "B"), s2 = c("A", "B", "C"))$class == "CLOSED_LOOPS")
# The "Check the network" step carries the geometry of the plan inputs (arm and comparison rows).
net <- web_nma_network(list(treatments = c("A", "B", "C", "P"),
  arm_data = data.frame(study_id = c("s1", "s1", "s2", "s2"), treatment = c("P", "A", "P", "B"), stringsAsFactors = FALSE),
  contrast_data = data.frame(study_id = "s3", treatment_1 = "C", treatment_2 = "P", stringsAsFactors = FALSE)))
stopifnot(net$geometry$class == "NO_CLOSED_LOOPS", net$geometry$shape == "STAR", net$geometry$centre == "P")
cat("PASS: star, chain, multi-arm-only and closed-loop networks are classified from their designs\n")

# 2. Engine agreement: inconsistency df and the evidence labels.
arms_of <- function(d, seed) { set.seed(seed)
  do.call(rbind, lapply(names(d), function(s) data.frame(study_id = s, treatment = d[[s]], n = 100L,
    events = sample(10:40, length(d[[s]])), stringsAsFactors = FALSE))) }
run_net <- function(d, seed, ref) { r <- nma_run(nma_spec(reference_treatment = ref, outcome = "Outcome"), arms_of(d, seed))
  stopifnot(identical(r$status$status, "PASS")); list(run = r, tables = web_nma_report_tables(r$root)) }
nets <- list(
  star = list(d = list(s1 = c("P", "A"), s2 = c("P", "B"), s3 = c("P", "C"), s4 = c("P", "A"), s5 = c("P", "B")), ref = "P", class = "NO_CLOSED_LOOPS"),
  multi = list(d = list(s1 = c("A", "B", "C"), s2 = c("A", "B", "C"), s3 = c("A", "D"), s4 = c("A", "D")), ref = "A", class = "MULTI_ARM_LOOPS_ONLY"),
  loops = list(d = list(s1 = c("A", "B"), s2 = c("B", "C"), s3 = c("A", "C"), s4 = c("A", "B"), s5 = c("C", "D"), s6 = c("A", "D")), ref = "A", class = "CLOSED_LOOPS"),
  ab_abc = list(d = list(s1 = c("A", "B"), s2 = c("A", "B", "C"), s3 = c("A", "B"), s4 = c("A", "C")), ref = "A", class = "CLOSED_LOOPS"))
res <- lapply(names(nets), function(k) { x <- nets[[k]]; o <- run_net(x$d, 7L, x$ref)
  geo <- web_nma_report_geometry(o$tables); het <- o$tables$heterogeneity_consistency
  edf <- suppressWarnings(as.numeric(het$design_by_treatment_df)); if (is.na(edf)) edf <- 0
  stopifnot(geo$class == x$class, geo$inconsistency_df == edf, !anyNA(geo$evidence$evidence))
  # Labels agree with the engine's split: mixed exactly where 0 < proportion direct < 1.
  sp <- o$tables$direct_indirect
  if (identical(x$class, "CLOSED_LOOPS")) for (i in seq_len(nrow(sp))) {
    ab <- strsplit(sp$comparison[i], ":", fixed = TRUE)[[1]]
    h <- which(geo$evidence$treatment_1 == min(ab) & geo$evidence$treatment_2 == max(ab))
    stopifnot(identical(geo$evidence$evidence[h], if (sp$proportion_direct[i] < 1 - 1e-8) "MIXED" else "DIRECT_ONLY")) }
  c(o, list(geo = geo, ref = x$ref)) })
names(res) <- names(nets)
cat("PASS: the inconsistency degrees of freedom equal R/27N's test and the labels follow its direct/indirect split\n")

# 3. Report text, trace, evidence column and QC per class.
packet_of <- function(o) { trts <- o$tables$treatments_and_ranking$treatment; others <- setdiff(trts, o$ref)
  list(nma_id = "fixture", stage = "APPROVED",
    plan = list(outcome = "Outcome", timepoint = "12 months", design = "randomized trial", outcome_type = "BINARY",
      effect_measure = "OR", reference_treatment = o$ref, small_values = "BAD", method_tau = "REML", method_rationale = "",
      confidence_level = 0.95, zero_event_increment = 0.5, transitivity = "SIMILAR", transitivity_note = "Similar populations",
      treatments = as.list(trts), dictionary = lapply(trts, function(t) list(arm_label = t, treatment = t, rationale = ""))),
    result = list(status = "PASS", R = o$run$summary$R, packages = list(netmeta = o$run$summary$packages$netmeta), warnings = list()),
    result_review = list(certainty = lapply(others, function(t) list(treatment = t, rating = "Low", reason = "Indirect evidence"))))
}
for (k in names(res)) { o <- res[[k]]; p <- packet_of(o)
  txt <- web_nma_report_text(p, o$tables); chk <- web_nma_report_check(txt$text, txt$segments, p, o$tables)
  if (chk$status != "PASS") stop(k, ": ", paste(unlist(chk$problems), collapse = " | "))
  qc <- web_nma_qc_section6(p, o$tables, txt$text, chk, FALSE, character())
  cons <- qc$status[qc$check == "Consistency assessed"]; geo_qc <- qc$status[qc$check == "Network geometry agrees with the analysis"]
  stopifnot(geo_qc == "PASS")
  tested <- grepl("design-by-treatment test gave", txt$text, fixed = TRUE)
  if (identical(o$geo$class, "CLOSED_LOOPS")) {
    stopifnot(cons == "PASS", tested, grepl("independent closed loop", txt$text, fixed = TRUE),
      grepl("Global inconsistency was assessed", txt$text, fixed = TRUE))
  } else {
    stopifnot(cons == "NOT_APPLICABLE", !tested, grepl("inconsistency could not be assessed", txt$text, fixed = TRUE),
      grepl("rest on the transitivity assumption", txt$text, fixed = TRUE), !grepl("Global inconsistency was assessed", txt$text, fixed = TRUE))
  }
  if (k == "star") stopifnot(grepl("The network was star-shaped: every study compared a treatment with P", txt$text, fixed = TRUE),
    grepl("Of the comparisons with P, 3 were informed by direct evidence only.", txt$text, fixed = TRUE))
  if (k == "multi") stopifnot(grepl("only closed loops in the network were within studies with more than two arms", txt$text, fixed = TRUE))
  disp <- web_nma_report_display(p, o$tables, o$run$root)
  ev <- disp$estimates$Evidence
  stopifnot(length(ev) == nrow(o$tables$estimates_vs_reference), all(ev %in% c("Direct and indirect", "Direct only", "Indirect only")))
}
cat("PASS: report text, number trace, Table 2 evidence column and QC follow the geometry class\n")

# 4. A wrong class is caught: the geometry check fails when the engine's test df differs.
o <- res$loops; p <- packet_of(o); t2 <- o$tables; t2$heterogeneity_consistency$design_by_treatment_df <- 5
txt <- web_nma_report_text(p, o$tables); chk <- web_nma_report_check(txt$text, txt$segments, p, o$tables)
q <- web_nma_qc_section6(p, t2, txt$text, chk, FALSE, character())
stopifnot(q$status[q$check == "Network geometry agrees with the analysis"] == "FAIL")
cat("PASS: a geometry that disagrees with the analysis fails QC\n")

# 5. Screen sentence: plain words, no codes.
for (z in list(star, chain, multi, tri)) { s <- web_nma_geometry_sentence(z)
  stopifnot(is.character(s), nzchar(s), !grepl("NO_CLOSED|MULTI_ARM|CLOSED_LOOPS|NA", s)) }
stopifnot(!grepl("after the run", web_nma_geometry_sentence(tri, after_run = TRUE), fixed = TRUE))
stopifnot(grepl("Star-shaped network: every study compares a treatment with P", web_nma_geometry_sentence(star), fixed = TRUE))
cat("PASS: the screen sentences are plain language\n")

# 6. The results view reads the geometry from the version's engine tables, hash-checked.
o <- res$star; rel <- paste0("results/network_meta_analysis/tables/nma_", c("studies", "direct_indirect"), ".csv")
hashes <- stats::setNames(lapply(file.path(o$run$root, rel), web_sha), rel)
vg <- web_nma_result_geometry(o$run$root, list(output_hashes = hashes))
stopifnot(vg$class == "NO_CLOSED_LOOPS", vg$centre == "P")
bad <- hashes; bad[[rel[1]]] <- strrep("0", 64)
stopifnot(inherits(tryCatch(web_nma_result_geometry(o$run$root, list(output_hashes = bad)), error = function(e) e), "error"))
stopifnot(all(is.na(web_nma_evidence_vs(NULL, c("A", "B"), "P"))))
cat("PASS: the results view reads the geometry from hash-checked engine tables; a changed table is refused\n")
