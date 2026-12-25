# Kaplan-Meier rows in the Web evidence steps (docs/KM_RECONSTRUCTION_PLAN.md
# Phase 2): the AI extraction rule and schema fields, the PDF discovery
# wording, the suggested measure, the harmonization rule, the field copy and
# editable fields, the verified-value summary, the field labels and their
# Korean text. Project-neutral fixtures; the app runtime is enough.
for (f in c("web/R/core.R", "web/R/evidence.R", "web/ui/components.R", "web/ui/evidence.R"))
  source(f, encoding = "UTF-8")
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
km_fields <- c("km_time_unit", "km_y_scale", "km_intervention_points", "km_comparator_points",
  "km_intervention_at_risk", "km_comparator_at_risk")

# 1. Extraction: schema, R/25 rule and prompt version, discovery wording.
schema <- yaml::read_yaml("config/data_extraction_schema.yml")
ok(all(km_fields %in% schema$outcome_data$fields) && "km_curve" %in% schema$outcome_data$allowed_data_types,
  "schema has the km_curve data type and the six km fields")
r25 <- paste(readLines("R/25_run_multimodal_data_extraction.R", warn = FALSE), collapse = "\n")
ok(grepl("7h. When a two-group time-to-event comparison is shown as a Kaplan-Meier curve", r25, fixed = TRUE) &&
  grepl("never estimate a hazard ratio from the figure", r25, fixed = TRUE) &&
  grepl('prompt_version <- "multimodal_data_extraction_v6"', r25, fixed = TRUE),
  "R/25 asks for read points and the risk table, never an estimated HR (prompt v6)")
pr <- paste(readLines("web/adapter/pdf_results.R", warn = FALSE), collapse = "\n")
ok(grepl("also when it is shown only as a Kaplan-Meier curve", pr, fixed = TRUE), "PDF discovery keeps curve-only results as time_to_event")

# 2. Suggested measure from a source row with read points.
src <- list(.row_id = "r1", data_type = "km_curve", effect_measure = "HR", km_intervention_points = "0,1; 6,0.8", km_comparator_points = "0,1; 6,0.7",
  km_intervention_at_risk = "0,50; 6,40", km_comparator_at_risk = "0,50; 6,35")
g <- list(result_kind = "time_to_event", reported_effect_measure = "", sources = list(src))
m <- web_b2_resolve_effect_measure(g, "r1")
ok(identical(m$measure, "HR") && grepl("rebuilt from the Kaplan-Meier curve", m$detail), "a linked curve row suggests HR rebuilt from the curve")
src_no_type <- src; src_no_type$data_type <- ""; src_no_type$effect_measure <- ""
m2 <- web_b2_resolve_effect_measure(list(result_kind = "time_to_event", reported_effect_measure = "", sources = list(src_no_type)), "r1")
ok(identical(m2$measure, "HR") && grepl("rebuilt from the Kaplan-Meier curve", m2$detail), "read points alone also suggest the rebuilt HR")
g2 <- list(result_kind = "time_to_event", reported_effect_measure = "", sources = list(list(.row_id = "r2")))
ok(!identical(web_b2_resolve_effect_measure(g2, "")$measure, "HR"), "without read points no HR is suggested")

# 3. Source rules: harmonization, copy list, editable fields.
ev <- paste(readLines("web/R/evidence.R", warn = FALSE), collapse = "\n")
ok(grepl('if(identical(dt,"km_curve")&&nzchar(a$effect_measure))', ev, fixed = TRUE) &&
  grepl("A Kaplan-Meier curve gives a hazard ratio (HR).", ev, fixed = TRUE), "a km_curve row accepts only HR")
ok(grepl('"km_intervention_at_risk","km_comparator_at_risk"))', ev, fixed = TRUE), "harmonized rows copy the km fields")
ad <- paste(readLines("web/adapter/evidence.R", warn = FALSE), collapse = "\n")
ui <- paste(readLines("web/ui/evidence.R", warn = FALSE), collapse = "\n")
for (f in paste0("human_verified_", km_fields))
  ok(grepl(paste0('"', f, '"'), ev, fixed = TRUE) && grepl(paste0('"', f, '"'), ad, fixed = TRUE) &&
    grepl(paste0('"', f, '"'), ui, fixed = TRUE), paste(f, "is editable in verification"))

# 4. Verified-value summary and labels.
row <- list(verification_status = "Verified", .verified_by = "second", human_verified_effect_measure = "HR",
  human_verified_km_intervention_points = "0,1; 6,0.8", human_verified_km_comparator_points = "0,1; 6,0.7",
  human_verified_km_time_unit = "months")
ok(identical(web_b2_verified_numerical_summary(row),
  "Kaplan-Meier curve with numbers at risk; hazard ratio rebuilt in R/26 (time in months)"), "verified summary names the curve")
ok(identical(web_b2_field_label("human_verified_km_intervention_points"),
  "Verified: Kaplan-Meier points, intervention curve (time,value; ...)"), "plain field label")

# 5. Korean text.
ko <- jsonlite::fromJSON("web/ui/i18n_ko.json", simplifyVector = FALSE)
labels <- vapply(km_fields, function(f) web_b2_field_label(f), character(1))
for (l in c(labels, paste("Verified:", labels), "A Kaplan-Meier curve gives a hazard ratio (HR).", m$detail))
  ok(!is.null(ko$exact[[l]]), paste("Korean text for:", l))
pat <- vapply(ko$patterns, function(p) p[[1]], character(1))
ok(any(vapply(pat, function(p) grepl(p, "Kaplan-Meier curve with numbers at risk; hazard ratio rebuilt in R/26 (time in months)"), logical(1))),
  "Korean pattern for the summary")
cat("km_web: PASS\n")
