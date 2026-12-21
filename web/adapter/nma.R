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
  figures <- paste0("figures/", c("nma_network_graph", "nma_forest_vs_reference", "nma_forest_direct"))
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

# Worker job: runs the approved plan. The inputs are rebuilt from the exact
# study data version and must equal the approved ones before R/27N runs.
web_nma_canonical <- function(request, config, paths, root, input_manifest) {
  if (identical(request$action, "build_nma_report")) return(web_nma_report_job(request, root, input_manifest))
  x <- web_nma_read(root); plan <- x$plan; engine <- request$engine_root
  web_assert(identical(x$stage, "PLAN"), "Run an approved network analysis plan.")
  needed <- c("meta", "netmeta", "jsonlite", "readr", "openxlsx", "digest")
  web_assert(all(vapply(needed, requireNamespace, logical(1), quietly = TRUE)),
    "The scientific processing environment needs maintenance. Ask your administrator.", "DEPENDENCY_FAILED")
  source_path <- web_inside(file.path(root, plan$dataset_path), root)
  web_assert(identical(web_sha(source_path), plan$dataset_sha256), "The study data changed after the plan was saved.")
  d <- web_c1_csv(source_path); ids <- unlist(plan$row_ids, use.names = FALSE)
  web_assert(all(ids %in% d$outcome_row_id) && !anyDuplicated(ids), "The plan's data rows are not in the study data.")
  d <- d[match(ids, d$outcome_row_id), , drop = FALSE]
  conv <- web_nma_convert(d, web_nma_rows(plan$labels, c("outcome_row_id", "intervention_label", "comparator_label")),
    plan$effect_measure, if (is.numeric(plan$reported_ci_level)) plan$reported_ci_level else NULL)
  web_assert(!nrow(conv$issues), "The study data no longer match the approved plan.")
  inputs <- web_nma_build_inputs(conv, web_nma_rows(plan$dictionary, c("arm_label", "treatment", "rationale")))
  web_assert(identical(web_nma_hash(inputs), plan$inputs_sha256), "The network inputs differ from the approved plan.")
  # Each run owns its outputs.
  for (p in c("results/network_meta_analysis", "results/web_nma", "data/processed/network_meta_ready")) unlink(file.path(root, p), recursive = TRUE)
  spec <- list(analysis_id = x$nma_id, outcome = plan$outcome, outcome_type = plan$outcome_type,
    effect_measure = plan$effect_measure, reference_treatment = plan$reference_treatment, small_values = plan$small_values,
    method_tau = plan$method_tau, confidence_level = plan$confidence_level, zero_event_increment = plan$zero_event_increment)
  input_hashes <- web_nma_write_inputs(root, inputs, spec)
  warning_text <- character()
  withCallingHandlers(sys.source(file.path(engine, "R/27N_run_network_meta_analysis.R"), new.env(parent = globalenv())),
    warning = function(w) { warning_text <<- c(warning_text, conditionMessage(w)); invokeRestart("muffleWarning") })
  out <- "results/network_meta_analysis"
  s <- jsonlite::read_json(file.path(out, "nma_result_summary.json"), simplifyVector = FALSE)
  dir.create("results/web_nma", recursive = TRUE, showWarnings = FALSE)
  registry <- list(contract = "web-nma-v1", nma_id = x$nma_id, project_version = request$version_id,
    evidence_version = x$evidence_version, evidence_manifest_sha256 = x$evidence_manifest_sha256, job_id = request$job_id,
    engine = request$engine_version, plan_sha256 = web_nma_hash(plan), dataset_sha256 = plan$dataset_sha256,
    inputs_sha256 = plan$inputs_sha256, input_files_sha256 = input_hashes, status = s$status, message = s$message,
    R = R.version.string, packages = setNames(lapply(needed, function(p) as.character(utils::packageVersion(p))), needed),
    engine_script_sha256 = web_sha(file.path(engine, "R/27N_run_network_meta_analysis.R")),
    adapter_sha256 = web_sha(file.path(engine, "web/adapter/nma.R")), created_at = web_now())
  if (identical(s$status, "PASS")) {
    registry$consistency <- web_nma_numeric_contract(root)
    registry$key_numbers <- s$key_numbers; registry$counts <- s$counts
    read <- function(name) utils::read.csv(file.path(out, "tables", paste0("nma_", name, ".csv")), check.names = FALSE,
      stringsAsFactors = FALSE, na.strings = "")
    registry$tables <- setNames(lapply(c("estimates_vs_reference", "treatments_and_ranking", "heterogeneity_consistency",
      "direct_indirect", "league_table_display", "network_structure"), read),
      c("estimates_vs_reference", "treatments_and_ranking", "heterogeneity_consistency", "direct_indirect",
        "league_table_display", "network_structure"))
    registry$figures <- list(network = file.path(out, "figures/nma_network_graph.png"), forest = file.path(out, "figures/nma_forest_vs_reference.png"),
      direct = file.path(out, "figures/nma_forest_direct.png"))
  }
  registry$warnings <- as.list(unique(c(unlist(s$warnings), warning_text,
    if (identical(plan$transitivity, "SOME_CONCERNS")) "You recorded some concerns about whether the studies are similar enough. Read indirect comparisons with caution.")))
  outputs <- c(list.files(out, recursive = TRUE, full.names = TRUE), list.files("data/processed/network_meta_ready", full.names = TRUE),
    if (file.exists("results/logs/network_meta_analysis_report.txt")) "results/logs/network_meta_analysis_report.txt")
  outputs <- outputs[!dir.exists(outputs)]
  registry$output_hashes <- setNames(lapply(outputs, web_sha), outputs)
  jsonlite::write_json(registry, "results/web_nma/result.json", auto_unbox = TRUE, null = "null", na = "null", dataframe = "rows", pretty = TRUE, digits = NA)
  outputs <- c(outputs, "results/web_nma/result.json")
  ok <- identical(s$status, "PASS")
  web_result(request$action, request$project_id, request$job_id, if (ok) "COMPLETE" else "USER_ACTION_REQUIRED",
    if (ok) "The network meta-analysis finished. Save the result to review it." else s$message, request$engine_version,
    code = if (ok) NULL else if (identical(s$status, "NOT_ESTIMABLE")) "ANALYSIS_NOT_ESTIMABLE" else "INPUT_VALIDATION_FAILED",
    artifacts = lapply(outputs, function(p) list(path = web_inside(file.path(root, p), root), logical_name = basename(p), type = "analysis")),
    provenance = list(nma_id = x$nma_id, evidence_version = x$evidence_version, plan_sha256 = registry$plan_sha256,
      R = R.version.string, input_hashes = input_manifest, result_sha256 = web_sha("results/web_nma/result.json")))
}

# Worker job: the report from an approved version (web/adapter/nma_report.R).
web_nma_report_job <- function(request, root, input_manifest) {
  source(file.path(request$engine_root, "web/adapter/nma_report.R"), local = TRUE)
  x <- web_nma_read(root)
  needed <- c("officer", "flextable", "openxlsx", "jsonlite")
  web_assert(all(vapply(needed, requireNamespace, logical(1), quietly = TRUE)),
    "The scientific processing environment needs maintenance. Ask your administrator.", "DEPENDENCY_FAILED")
  b <- web_nma_report_build(root, x)
  bad <- b$qc$check[b$qc$status == "FAIL"]
  web_result(request$action, request$project_id, request$job_id, "COMPLETE",
    if (length(bad)) paste0("The report is ready. Some quality checks need attention: ", paste(bad, collapse = "; "), ".")
    else "The report is ready. Download the Word report and the supplement.", request$engine_version,
    artifacts = lapply(b$outputs, function(p) list(path = web_inside(file.path(root, p), root), logical_name = basename(p), type = "report")),
    provenance = list(nma_id = x$nma_id, evidence_version = x$evidence_version, numbers_checked = b$numbers$numbers_checked,
      R = R.version.string, input_hashes = input_manifest))
}
