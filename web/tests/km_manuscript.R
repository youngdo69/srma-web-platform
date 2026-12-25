# Hazard ratios rebuilt from Kaplan-Meier curves in the manuscript and the
# certainty step (docs/KM_RECONSTRUCTION_PLAN.md Phase 5). Project-neutral
# fixtures. What is checked:
# 1. The statistical methods name the reconstruction only when a rebuilt HR
#    contributes, and the sensitivity analysis only when an approved one
#    without rebuilt HRs is linked to the analysis.
# 2. Table and figure legends name the studies whose HR was rebuilt.
# 3. The certainty card lists those studies (no automatic downgrade).
source("web/load.R", encoding = "UTF-8")
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
sha <- strrep("a", 64L); figure <- strrep("b", 64L)
protocol <- list(statistical_methods = list(missing_data = "AVAILABLE_VERIFIED_INPUTS",
  significance = list(alpha = .05, sidedness = "TWO_SIDED"),
  analyses = list(g = list(effect_direction = "INTERVENTION_VS_COMPARATOR", reference_group = "factor absent"))))
plan <- function(role = "PRIMARY", parent = NULL) {
  p <- list(group = "g", outcome = "Overall survival", definition = "Death from any cause", timepoint = "1 year",
    design = "Cohort studies", population = "eligible adults", estimate_basis = "UNADJUSTED", effect_measure = "HR",
    methods = web_c1_methods(), role = role, diagnostics = FALSE, exploratory = FALSE,
    rationale = "Sensitivity analysis without hazard ratios rebuilt from Kaplan-Meier curves (Guyot 2012).")
  if (!is.null(parent)) p$parent_version <- parent
  p
}
row <- function(label, km) list(meta_input_type = "reported_effect", vi = .04, random_effect_weight_percent = 50,
  study_label = label, study_id = label, effect_source = if (km) "KM_RECONSTRUCTED" else "",
  effect_direction = "INTERVENTION_VS_COMPARATOR", reference_group = "factor absent")
analysis <- function(p, rows) list(stage = "APPROVED", evidence_version = "e", plan = p, result_review = list(gate_id = "approval"),
  result = list(status = "PASS", evidence_version = "e", plan_sha256 = web_c1_hash(p), job_id = "job",
    summary = list(effect_measure = "HR", model_name = p$methods$model, tau2_method = p$methods$estimator,
      inference_test = p$methods$inference, tau2 = 0, i2 = 0, q = 0.5, q_df = 1, q_p_value = .48),
    R = "R version 4.6.1", packages = list(metafor = "4.8-0"), canonical_scripts = list("27_run_universal_meta_analysis.R" = sha),
    study_effects = rows, consistency = list(status = "PASS", figure_sha256 = figure, figure_annotation_source_sha256 = sha),
    output_hashes = list("summary.csv" = sha, "forest.pdf" = figure)))
main <- analysis(plan(), list(row("Study A 2019", FALSE), row("Study B 2021", TRUE)))
sens <- analysis(plan("SENSITIVITY", "a"), list(row("Study A 2019", FALSE)))
ev <- list()
km_text <- function(rep) { r <- Filter(function(z) identical(z$field, "km_reconstruction"), rep$records); if (length(r)) r[[1]]$text else "" }

# 1. Methods
only_main <- web_stat_report(list(evidence_version = "e", source = list(analyses = list(a = main))), ev, "PAIRWISE_META", protocol, "a")
t1 <- km_text(only_main)
ok(grepl("reconstructed from the published Kaplan-Meier curves and numbers at risk with the Guyot algorithm", t1) &&
  grepl("Cox proportional hazards model", t1) && !grepl("sensitivity analysis", t1, ignore.case = TRUE),
  "methods name the reconstruction; no sensitivity sentence without a linked analysis")
both <- web_stat_report(list(evidence_version = "e", source = list(analyses = list(a = main, b = sens))), ev, "PAIRWISE_META", protocol, c("a", "b"))
ok(grepl("A sensitivity analysis excluded these estimates.", km_text(both), fixed = TRUE), "the linked sensitivity analysis is named")
none <- analysis(plan(), list(row("Study A 2019", FALSE), row("Study C 2020", FALSE)))
plain <- web_stat_report(list(evidence_version = "e", source = list(analyses = list(a = none))), ev, "PAIRWISE_META", protocol, "a")
ok(!nzchar(km_text(plain)) && !grepl("Kaplan-Meier", web_stat_methods_prose(plain)), "no reconstruction sentence without a rebuilt HR")
ok(grepl("Guyot algorithm", web_stat_methods_prose(both)), "the sentence reaches the methods prose")

# 2. Legends
ok(identical(web_c2_km_legend_note(main$result$study_effects), ". Hazard ratio of Study B 2021 estimated from the published Kaplan-Meier curve"),
  "legend note names the rebuilt study")
ok(identical(web_c2_km_legend_note(none$result$study_effects), ""), "no legend note without a rebuilt HR")
x <- list(source = list(artifacts = list(t1 = list(type = "table", analysis_version = "a")), analyses = list(a = main)))
ok(grepl("^Table 1 — PRIMARY Overall survival 1 year\\. Hazard ratio of Study B 2021 estimated from the published Kaplan-Meier curve$",
  web_c2_artifact_labels(x)[[1]]), "the table legend carries the note")

# 3. Certainty card
ok(identical(web_pc_km_studies(main$result$study_effects), "Study B 2021") && !length(web_pc_km_studies(none$result$study_effects)),
  "certainty rows list the studies with a rebuilt HR")
ui <- paste(readLines("web/ui/protocol_certainty.R", warn = FALSE), collapse = "\n")
ok(grepl("Consider this in the risk-of-bias and imprecision judgements.", ui, fixed = TRUE), "the certainty card shows the note")
ko <- jsonlite::fromJSON("web/ui/i18n_ko.json", simplifyVector = FALSE)
pat <- vapply(ko$patterns, function(p) p[[1]], character(1))
ok(any(vapply(pat, function(p) grepl(p, "Hazard ratio rebuilt from a published Kaplan-Meier curve: Study B 2021. Consider this in the risk-of-bias and imprecision judgements."), logical(1))),
  "Korean text for the certainty note")
cat("km_manuscript: PASS\n")
