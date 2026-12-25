# Kaplan-Meier rows in the Web evidence steps (docs/KM_RECONSTRUCTION_PLAN.md
# Phase 2): the AI extraction rule and schema fields, the PDF discovery
# wording, the suggested measure, the harmonization rule, the field copy and
# editable fields, the verified-value summary, the field labels, the
# researcher CSV upload (option B) and the Korean text. Project-neutral
# fixtures; the app runtime is enough.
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
for (f in paste0("human_verified_", c(km_fields, "km_coordinate_source")))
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

# 5. Researcher-digitized CSV (option B).
csv <- tempfile(fileext = ".csv")
writeBin(charToRaw("\xef\xbb\xbfTime;Survival\r\n6;0.81\r\n0;1\r\n3;0.9\r\n\r\n"), csv)
z <- web_b2_km_csv_points(csv, "arm A.csv")
ok(identical(z$text, "0,1; 3,0.9; 6,0.81") && z$points == 3L && identical(z$name, "arm A.csv") &&
  identical(z$sha256, digest::digest(file = csv, algo = "sha256")), "CSV with BOM, header and semicolons becomes sorted points with its checksum")
writeLines(c("0,1", "x,0.9"), csv)
ok(inherits(tryCatch(web_b2_km_csv_points(csv), error = identity), "error"), "a non-numeric line after the header is refused")
writeLines(c("0,1", "-2,0.9"), csv)
ok(inherits(tryCatch(web_b2_km_csv_points(csv), error = identity), "error"), "a negative time is refused")
src_text <- web_b2_km_coordinate_source(list(Comparator = z))
ok(grepl("^Intervention curve: AI-read points; Comparator curve: researcher-digitized CSV arm A.csv \\(3 points, sha256 [0-9a-f]{64}\\)$", src_text),
  "coordinate source records the file and checksum per curve")
ok(web_b2_ui_is_km_row(list(human_verified_data_type = "km_curve")) && web_b2_ui_is_km_row(list(km_intervention_points = "0,1; 3,0.9")) &&
  !web_b2_ui_is_km_row(list(data_type = "reported_effect")), "the upload is shown only for Kaplan-Meier rows")
ok(grepl('shiny::fileInput("evidence_km_csv_intervention"', ui, fixed = TRUE) &&
  grepl('shiny::fileInput("evidence_km_csv_comparator"', ui, fixed = TRUE), "one upload per curve in the verification form")

# 6. Korean text.
ko <- jsonlite::fromJSON("web/ui/i18n_ko.json", simplifyVector = FALSE)
labels <- vapply(c(km_fields, "km_coordinate_source"), function(f) web_b2_field_label(f), character(1))
upload_text <- c("Digitized points (optional)", "Upload digitized points for the intervention curve (CSV: time, value)",
  "Upload digitized points for the comparator curve (CSV: time, value)", "Every line after the header needs two numbers: time and curve value.",
  "Upload a CSV file of at most 1 MB.", "The CSV needs between 2 and 5000 points.", "A time in the CSV is negative.")
for (l in c(labels, paste("Verified:", labels), "A Kaplan-Meier curve gives a hazard ratio (HR).", m$detail, upload_text))
  ok(!is.null(ko$exact[[l]]), paste("Korean text for:", l))
pat <- vapply(ko$patterns, function(p) p[[1]], character(1))
for (msg in c("Kaplan-Meier curve with numbers at risk; hazard ratio rebuilt in R/26 (time in months)",
  "12 digitized points loaded for the intervention curve. Check them against the figure, then save.",
  "12 digitized points loaded for the comparator curve. Check them against the figure, then save."))
  ok(any(vapply(pat, function(p) grepl(p, msg), logical(1))), paste("Korean pattern for:", msg))
cat("km_web: PASS\n")
