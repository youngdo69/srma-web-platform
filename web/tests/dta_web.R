# Diagnostic test accuracy (DTA) in the Web evidence and analysis steps:
# the PDF result kind and AI extraction fields, the suggested measure, the
# harmonization rules, the verified-value summary and field labels, the
# analysis plan rules, and the analysis adapter's numerical contract on a real
# R/27 -> R/33 run (two linked estimates, a 2x2 study table, forest and SROC
# figures). Project-neutral fixtures. Run with the scientific runtime.
# web/load.R pins the Web runtime (R 4.3.3); this test needs the scientific
# one, so it sources only the modules it uses.
engine <- normalizePath(".")
close <- function(a, b, tol = 1e-8) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = tol))
for (f in c("web/R/core.R", "web/R/evidence.R", "web/R/analysis.R", "web/R/protocol_certainty.R",
            "web/ui/components.R", "web/ui/evidence.R", "web/ui/protocol_certainty.R",
            "web/ui/analysis.R", "web/adapter/analysis.R")) source(f, encoding = "UTF-8")

# 1. Extraction: result kind, AI prompt rule and schema fields.
env <- new.env(); sys.source("web/adapter/pdf_results.R", envir = env)
stopifnot("diagnostic_accuracy" %in% env$web_pdf_result_kinds())
r25 <- paste(readLines("R/25_run_multimodal_data_extraction.R", warn = FALSE), collapse = "\n")
stopifnot(grepl("multimodal_data_extraction_v6", r25, fixed = TRUE),
  grepl("diagnostic_accuracy", r25, fixed = TRUE))
schema <- yaml::read_yaml("config/data_extraction_schema.yml")
flat <- unlist(schema)
for (f in c("index_test", "reference_standard", "target_condition", "threshold", "true_positive",
            "false_positive", "false_negative", "true_negative", "reported_sensitivity",
            "reported_specificity", "diseased_n", "non_diseased_n", "diagnostic_accuracy"))
  stopifnot(f %in% flat || f %in% names(flat) || any(grepl(paste0("(^|[.])", f, "$"), names(flat))))

# 2. The measure is suggested only when counts or sensitivity + specificity exist.
row <- function(...) c(list(.row_id = "R1"), list(...))
g <- function(src) list(result_kind = "diagnostic_accuracy", reported_effect_measure = "", sources = list(src))
m <- web_b2_resolve_effect_measure(g(row(true_positive = "45", false_positive = "20",
  false_negative = "5", true_negative = "180")), "R1")
stopifnot(identical(m$measure, "DTA"), identical(m$status, "ANALYSIS_CANDIDATE"))
m <- web_b2_resolve_effect_measure(g(row(reported_sensitivity = "83%", reported_specificity = "57%")), "R1")
stopifnot(identical(m$measure, "DTA"))
stopifnot(identical(web_b2_resolve_effect_measure(g(row(reported_sensitivity = "83%")), "R1")$measure, ""))

# 3. Verified values read as the 2x2 table, or as sensitivity/specificity
# with the group sizes; plain field labels for the researcher.
v <- function(...) c(list(verification_status = "Verified", .verified_by = "reviewer",
  human_verified_effect_measure = "DTA"), list(...))
stopifnot(identical(web_b2_verified_numerical_summary(v(human_verified_true_positive = "45",
  human_verified_false_positive = "20", human_verified_false_negative = "5",
  human_verified_true_negative = "180")), "TP 45, FP 20, FN 5, TN 180"))
stopifnot(identical(web_b2_verified_numerical_summary(v(human_verified_reported_sensitivity = "81.4%",
  human_verified_reported_specificity = "70.2%", human_verified_diseased_n = "69",
  human_verified_non_diseased_n = "151")),
  "Sensitivity 81.4% (with condition n=69); specificity 70.2% (without condition n=151)"))
stopifnot(identical(web_b2_field_label("human_verified_true_positive"),
  "Verified: People with the condition who tested positive (TP)"),
  identical(web_b2_field_label("reference_standard"), "Reference standard"),
  identical(web_b2_field_label("human_verified_unit"), "human verified unit"))

# 4. Harmonization and analysis plan accept DTA (source rules).
ev <- paste(readLines("web/R/evidence.R", warn = FALSE), collapse = "\n")
stopifnot(grepl('if(identical(a$effect_measure,"DTA"))row$data_type<-"diagnostic_accuracy"', ev, fixed = TRUE),
  grepl('"PROP","MEAN","IR","COR","DTA"', ev, fixed = TRUE),
  grepl('"diseased_n","non_diseased_n","km_time_unit"', ev, fixed = TRUE))
an <- paste(readLines("web/R/analysis.R", warn = FALSE), collapse = "\n")
stopifnot(grepl('"raw_correlation","raw_diagnostic_2x2"', an, fixed = TRUE),
  grepl('"IR","COR","DTA")&&identical(measures,m$effect_measure)', an, fixed = TRUE))
# Sensitivity and specificity extracted in two rows: the chosen row is completed
# from exactly one matching row of the same report, never from a different
# threshold, group or a row that already carries both values.
mk <- function(id, sens = "", spec = "", thr = ">=5", d = "95", nd = "1320", dt = "diagnostic_accuracy")
  list(.row_id = id, data_type = dt, reported_sensitivity = sens, reported_specificity = spec,
       threshold = thr, diseased_n = d, non_diseased_n = nd, timepoint = "Baseline")
sens_row <- mk("s", sens = "0.80"); spec_row <- mk("p", spec = "0.57")
cmp <- web_b2_dta_companion(sens_row, list(sens_row, spec_row, mk("q", spec = "0.30", thr = ">=6")), "DTA")
stopifnot(identical(cmp$field, "reported_specificity"), identical(cmp$row$.row_id, "p"),
  identical(web_b2_dta_companion(spec_row, list(sens_row, spec_row), "DTA")$field, "reported_sensitivity"),
  is.null(web_b2_dta_companion(sens_row, list(sens_row, spec_row, mk("p2", spec = "0.56")), "DTA")),
  is.null(web_b2_dta_companion(sens_row, list(sens_row, mk("p", spec = "0.57", nd = "1000")), "DTA")),
  is.null(web_b2_dta_companion(sens_row, list(sens_row, mk("p", sens = "0.8", spec = "0.57")), "DTA")),
  is.null(web_b2_dta_companion(sens_row, list(sens_row, mk("p", spec = "0.57", dt = "reported_effect")), "DTA")),
  is.null(web_b2_dta_companion(sens_row, list(sens_row, spec_row), "PROP")),
  is.null(web_b2_dta_companion(mk("s", sens = "0.8", d = ""), list(spec_row), "DTA")))
stopifnot(grepl("companion<-web_b2_dta_companion(src,g$sources,a$effect_measure)", ev, fixed = TRUE))
cat("PASS: DTA sensitivity/specificity companion row\n")
# A set that cannot be pooled says why, so the researcher knows what to change.
stopifnot(grepl("different operational definitions", web_b2_synthesis_pool_reason(list(study_ids = c("A", "B"),
    definitions = c("x", "y"), effect_measure = "DTA", role = "Primary", timepoint = "Baseline"))),
  grepl("only one study", web_b2_synthesis_pool_reason(list(study_ids = "A", definitions = "x"))),
  identical(web_b2_synthesis_pool_reason(list(quantitative_candidate = TRUE)), ""))

# 5. A real R/27 -> R/33 run, checked by the Web adapter's contract.
source("web/tests/fixture.R")
root <- web_fixture(tempfile("dta-web-"))
dir.create(file.path(root, "R/utils"), recursive = TRUE)
invisible(file.copy(list.files(file.path(engine, "R/utils"), full.names = TRUE), file.path(root, "R/utils")))
ready <- file.path(root, "data/processed/meta_analysis_ready")
dir.create(ready, recursive = TRUE)
d <- data.frame(study = paste("Accuracy study", LETTERS[1:6]),
  tp = c(45, 40, 28, 90, 33, 52), fn = c(5, 25, 7, 10, 0, 20),
  tn = c(180, 110, 95, 200, 70, 140), fp = c(20, 15, 45, 100, 18, 10), stringsAsFactors = FALSE)
ids <- paste0("WEB_HM_", seq_len(nrow(d)))
utils::write.csv(data.frame(outcome_row_id = ids, screening_id = paste0("S", seq_len(nrow(d))),
  outcome_name = "Test A for condition X", meta_analysis_role = "primary",
  final_study_design = "Cross-sectional", final_data_type = "diagnostic_accuracy",
  meta_input_type = "raw_diagnostic_2x2", final_effect_measure = "DTA", study_id = d$study,
  study_label = d$study, final_true_positive = d$tp, final_false_positive = d$fp,
  final_false_negative = d$fn, final_true_negative = d$tn, dta_table_source = "reported",
  stringsAsFactors = FALSE), file.path(ready, "meta_analysis_ready_a.csv"), row.names = FALSE)
utils::write.csv(data.frame(analysis_group = "primary__Test A for condition X", meta_analysis_role = "primary",
  study_count = 6, effect_measure = "DTA", dataset_file = normalizePath(file.path(ready, "meta_analysis_ready_a.csv"))),
  file.path(ready, "meta_analysis_manifest.csv"), row.names = FALSE)
old <- setwd(root)
quiet <- function(script) invisible(utils::capture.output(sys.source(file.path(engine, "R", script),
  new.env(parent = globalenv()))))
quiet("27_run_universal_meta_analysis.R")
quiet("33_generate_forest_plots_and_editable_tables.R")
setwd(old)
sp <- file.path(root, "results/meta_analysis/primary_test_a_for_condition_x/meta_analysis_summary.csv")
summary <- readr::read_csv(sp, show_col_types = FALSE); summary$summary_path <- sp
studies <- readr::read_csv(file.path(dirname(sp), "study_effects_used.csv"), show_col_types = FALSE)
stopifnot(identical(as.character(studies$outcome_row_id), ids))
k <- web_c1_dta_numeric_contract(root, summary, studies)
stopifnot(identical(k$status, "PASS"), grepl("forest_", k$figure_path), grepl("sroc_", k$sroc_path),
  "tp" %in% unlist(k$study_fields))
# A changed study value in the publication table is caught.
st <- file.path(root, "results/meta_analysis/tables/study_level_effects.csv")
t <- readr::read_csv(st, show_col_types = FALSE); t$tp[[1]] <- t$tp[[1]] + 1; readr::write_csv(t, st, na = "")
caught <- tryCatch({web_c1_dta_numeric_contract(root, summary, studies); FALSE}, error = function(e)
  grepl("Study-level values differ", conditionMessage(e)))
stopifnot(caught)

# 6. The result table shows the pair and derived measures; every label and
# the method wording have a Korean entry.
joint <- as.list(readr::read_csv(file.path(dirname(sp), "dta_joint_summary.csv"), show_col_types = FALSE)[1, ])
rt <- srma_dta_result_table(joint)
pct <- function(x) sprintf("%.1f", 100 * x)
stopifnot(identical(rt$Value[rt$Statistic == "Pooled sensitivity, % (95% CI)"],
  paste0(pct(joint$sensitivity), " (", pct(joint$sensitivity_lower), intToUtf8(8211L), pct(joint$sensitivity_upper), ")")),
  identical(rt$Value[rt$Statistic == "Number of studies"], "6"),
  !"P value" %in% rt$Statistic, !"Why the simpler model was used" %in% rt$Statistic,
  identical(rt$Value[rt$Statistic == "Deeks' funnel plot asymmetry test"], joint$deeks_note))
ko <- jsonlite::read_json("web/ui/i18n_ko.json")
missing <- setdiff(c(rt$Statistic, "Diagnostic accuracy (sensitivity and specificity)", "Summary ROC plot",
  "Verified: People with the condition who tested positive (TP)", "not available", joint$model_name,
  "Wald intervals on the logit scale"), names(ko$exact))
if (length(missing)) stop("Korean entries missing: ", paste(missing, collapse = " | "))
pats <- vapply(ko$patterns, function(p) p[[1]], character(1))
stopifnot(any(vapply(pats, function(p) grepl(p, joint$deeks_note), logical(1))))
# 7. GRADE-DTA: two ratings (sensitivity, specificity) per analysis, a start
# of High for one-gate accuracy studies and Low for case-control designs,
# and a summary of findings per 1,000 tested at the median prevalence.
st_list <- lapply(seq_len(nrow(studies)), function(i) as.list(studies[i, ]))
x <- list(plan = list(group = "g", role = "PRIMARY", outcome = "Test A for condition X", timepoint = "Single visit",
  design = "Cross-sectional", report_ids = list("S1")),
  result = list(dta = list(joint = joint, components = lapply(seq_len(nrow(summary)), function(i) as.list(summary[i, ]))),
    study_effects = st_list))
rows <- web_pc_dta_rows("V1", x)
prev <- (d$tp + d$fn) / (d$tp + d$fn + d$tn + d$fp)
stopifnot(length(rows) == 2L, identical(vapply(rows, `[[`, "", "component"), c("sensitivity", "specificity")),
  all(vapply(rows, `[[`, "", "start") == "High"), close(rows[[1]]$pooled_effect, joint$sensitivity),
  close(rows[[2]]$pooled_effect, joint$specificity), close(rows[[1]]$prevalence$median, median(prev)),
  close(rows[[1]]$prevalence$min, min(prev)), identical(web_grade_key(rows[[2]]), "V1#specificity"),
  identical(web_grade_key(list(analysis_version = "V2")), "V2"))
x$plan$design <- "Case-control"
stopifnot(identical(web_pc_dta_rows("V1", x)[[1]]$start, "Low"))
sof <- web_dta_sof(joint, 0.25)
stopifnot(identical(sof$per_1000, c(round(250 * joint$sensitivity), round(250 * (1 - joint$sensitivity)),
  round(750 * joint$specificity), round(750 * (1 - joint$specificity)))),
  identical(sof$lower[[2]], round(250 * (1 - joint$sensitivity_upper))),
  identical(sof$upper[[4]], round(750 * (1 - joint$specificity_lower))),
  inherits(tryCatch(web_dta_sof(joint, 1.2), error = identity), "error"))
html <- as.character(srma_pc_dta_sof(rows[[1]], NULL, 1L))
stopifnot(grepl("Summary of findings", html), grepl(sprintf("%.1f%%", 100 * median(prev)), html, fixed = TRUE))
# QUADAS-2 judgement vocabulary in the evidence step.
stopifnot(identical(web_b2_rob_vocabulary("QUADAS-2 (2011)"), c("Low", "High", "Unclear")),
  identical(web_b2_rob_vocabulary("Hoy prevalence (2012)"), c("Low", "Moderate", "High")))
missing <- setdiff(c("Summary of findings", "True positives", "False positives", "Unclear",
  "Prevalence for the summary of findings (%)"), names(ko$exact))
if (length(missing)) stop("Korean entries missing: ", paste(missing, collapse = " | "))

cat(sprintf("dta_web: PASS (adapter contract on R/27 -> R/33; sens %s, spec %s)\n",
  pct(joint$sensitivity), pct(joint$specificity)))
