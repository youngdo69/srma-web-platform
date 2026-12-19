# Private adapter: R/27N is the sole numerical/figure authority for network
# meta-analysis. This file only checks that its outputs agree with each other
# (the NMA counterpart of web_c1_numeric_contract). Requires web/R/core.R.

web_nma_tables <- function() c("estimates_vs_reference", "league_table", "league_table_display",
  "network_structure", "treatments_and_ranking", "heterogeneity_consistency", "direct_indirect", "studies")

web_nma_numeric_contract <- function(root, tolerance = 1e-12) {
  fail <- function(ok, message) web_assert(isTRUE(ok), message, "ARTIFACT_GENERATION_FAILED")
  out <- file.path(root, "results/network_meta_analysis")
  summary_path <- file.path(out, "nma_result_summary.json")
  fail(file.exists(summary_path), "The network meta-analysis result is missing.")
  s <- jsonlite::read_json(summary_path, simplifyVector = FALSE)
  fail(identical(s$contract, "nma-engine-v1") && identical(s$status, "PASS"),
    "The network meta-analysis did not finish.")
  exec <- utils::read.csv(file.path(out, "nma_execution_summary.csv"), colClasses = "character")
  fail(nrow(exec) == 1L && identical(exec$status, "PASS"), "The run status files disagree.")

  # Every output is recorded with its fingerprint; nothing extra, nothing missing.
  files <- setdiff(list.files(out, recursive = TRUE), c("nma_result_summary.json", "nma_execution_summary.csv"))
  recorded <- names(s$output_sha256)
  fail(identical(sort(files), sort(recorded)), "The analysis outputs differ from the recorded list.")
  for (p in recorded) fail(identical(web_sha(file.path(out, p)), s$output_sha256[[p]]),
    "An analysis output changed after the run.")
  figures <- paste0("figures/", c("nma_network_graph", "nma_forest_vs_reference"))
  fail(all(c(paste0(figures, ".pdf"), paste0(figures, ".png")) %in% recorded), "A network figure is missing.")

  # The CSV tables and the workbook hold the same values.
  book <- file.path(out, "tables/nma_outputs.xlsx")
  fail(identical(sort(openxlsx::getSheetNames(book)), sort(web_nma_tables())), "The workbook has unexpected sheets.")
  tabs <- list()
  for (t in web_nma_tables()) {
    csv <- utils::read.csv(file.path(out, "tables", paste0("nma_", t, ".csv")), colClasses = "character",
      check.names = FALSE, na.strings = character(), encoding = "UTF-8")
    xl <- if (nrow(csv)) openxlsx::read.xlsx(book, sheet = t, check.names = FALSE, sep.names = " ", na.strings = character())
      else csv
    fail(identical(names(csv), names(xl)) && nrow(csv) == nrow(xl), "A table differs between the CSV file and the workbook.")
    for (k in names(csv)) {
      a <- csv[[k]]; b <- xl[[k]]
      same <- if (is.numeric(b)) {
        x <- suppressWarnings(as.numeric(ifelse(a == "", NA, a)))
        identical(is.na(x), is.na(b)) && isTRUE(all.equal(x[!is.na(x)], b[!is.na(b)], tolerance = tolerance))
      } else {
        b <- as.character(b); b[is.na(b)] <- ""; identical(a, b)
      }
      fail(same, sprintf("The %s table differs between the CSV file and the workbook.", gsub("_", " ", t)))
    }
    tabs[[t]] <- csv
  }
  num <- function(x) as.numeric(ifelse(x == "", NA, x))

  # Tables agree with each other and with the summary.
  est <- tabs$estimates_vs_reference; lg <- tabs$league_table; tr <- tabs$treatments_and_ranking
  het <- tabs$heterogeneity_consistency; st <- tabs$studies
  ref <- s$spec$reference_treatment
  trts <- tr$treatment
  fail(length(trts) == s$counts$treatments && !anyDuplicated(trts) && sum(tr$is_reference == "TRUE") == 1L &&
    identical(tr$treatment[tr$is_reference == "TRUE"], ref), "The treatment list is inconsistent.")
  fail(identical(sort(est$treatment), sort(setdiff(trts, ref))) && all(est$reference == ref),
    "The estimates do not cover every treatment against the reference.")
  fail(nrow(lg) == length(trts) * (length(trts) - 1L), "The league table does not cover every pair.")
  key <- paste(lg$treatment_1, lg$treatment_2, sep = "\r")
  i <- match(paste(est$treatment, est$reference, sep = "\r"), key)
  fail(!anyNA(i) && isTRUE(all.equal(num(est$te_analysis_scale), num(lg$te_analysis_scale[i]), tolerance = tolerance)) &&
    isTRUE(all.equal(num(est$effect), num(lg$effect[i]), tolerance = tolerance)),
    "Estimates against the reference differ from the league table.")
  j <- match(paste(lg$treatment_2, lg$treatment_1, sep = "\r"), key)
  fail(!anyNA(j) && isTRUE(all.equal(num(lg$te_analysis_scale), -num(lg$te_analysis_scale[j]), tolerance = 1e-10)),
    "The league table is not symmetric.")
  p <- num(tr$p_score)
  fail(!anyNA(p) && all(p >= 0 & p <= 1), "A ranking score is outside 0 to 1.")
  fail(nrow(het) == 1L && num(het$studies) == s$counts$studies_used && num(het$treatments) == s$counts$treatments &&
    isTRUE(all.equal(num(het$tau2), s$key_numbers$tau2, tolerance = tolerance)) &&
    isTRUE(all.equal(num(het$design_by_treatment_p), s$key_numbers$design_by_treatment_p, tolerance = tolerance)),
    "Heterogeneity results differ between the table and the summary.")
  fail(sum(st$used == "TRUE") == s$counts$studies_used && sum(st$used == "FALSE") == s$counts$studies_left_out &&
    !anyDuplicated(st$study_id), "The list of studies differs from the summary.")

  list(status = "PASS", tolerance = tolerance, tables = as.list(web_nma_tables()),
    output_sha256 = s$output_sha256)
}
