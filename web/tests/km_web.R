# Kaplan-Meier rows in the Web evidence steps (docs/KM_RECONSTRUCTION_PLAN.md
# Phase 2): the AI extraction rule and schema fields, the PDF discovery
# wording, the suggested measure, the harmonization rule, the field copy and
# editable fields, the verified-value summary, the field labels, the
# researcher CSV upload (option B), the analysis-plan suggestions (reported
# HR first; sensitivity analysis without rebuilt HRs) and the Korean text.
# Project-neutral fixtures; the app runtime is enough.
for (f in c("web/R/core.R", "web/R/evidence.R", "web/R/analysis.R", "web/ui/components.R", "web/ui/evidence.R"))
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
ok(grepl('if(nzchar(a$effect_measure)&&identical(kind,"binary")&&!km_src)', ev, fixed = TRUE),
  "a Kaplan-Meier row in a result the AI labelled binary still takes HR")
ok(grepl('if(!single_dt&&!tte_dt&&grepl("dichotom|binary|event",dt)', ev, fixed = TRUE),
  "a time-to-event row with a reported HR is not treated as event counts")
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

# 6. Analysis plan suggestions (PM decision D3).
km <- data.frame(outcome_row_id = c("a", "b", "c", "d"), study_id = c("S1", "S2", "S2", "S3"),
  km = c(FALSE, FALSE, TRUE, TRUE), stringsAsFactors = FALSE)
z <- web_c1_km_suggestion(km, "reported_first")
ok(identical(z$rows, c("a", "b", "d")) && identical(z$dropped, "c") && grepl("reported hazard ratio first", z$reason),
  "reported HR first: a rebuilt HR is left out only where the study has a reported HR")
z2 <- web_c1_km_suggestion(km, "without_km", c("a", "b", "d"))
ok(identical(z2$rows, c("a", "b")) && identical(z2$dropped, "d") && grepl("Guyot 2012", z2$rationale),
  "sensitivity analysis: the parent's rows without rebuilt HRs")
ok(is.null(web_c1_km_suggestion(km[!km$km, ], "reported_first")), "no suggestion without rebuilt HRs")
ok(inherits(tryCatch(web_c1_km_suggestion(km, "without_km", "d"), error = identity), "error"),
  "a parent made only of rebuilt HRs is refused")
an_ui <- paste(readLines("web/ui/analysis.R", warn = FALSE), collapse = "\n")
ok(grepl('shiny::uiOutput("analysis_km_note")', an_ui, fixed = TRUE) && grepl("analysis_km_sensitivity", an_ui, fixed = TRUE),
  "the analysis step shows the note and the two suggestions")
ok(grepl("Write 'No' in adjusted unless the ", r25, fixed = TRUE), "R/25 marks Kaplan-Meier rows as unadjusted")

# 7. Verification check, overlay plot and guard (Phase 4).
sim <- function(n, rate, seed) { set.seed(seed); te <- stats::rexp(n, rate); tc <- pmin(stats::runif(n, 4, 24), 15)
  data.frame(time = round(pmin(te, tc), 3), event = as.integer(te <= tc)) }
kme <- new.env(); sys.source("R/utils/km_reconstruction.R", envir = kme)
corner <- function(d) { f <- survival::survfit(survival::Surv(time, event) ~ 1, data = d); ev <- f$n.event > 0; t <- f$time[ev]; s <- f$surv[ev]
  kme$km_format_pairs(c(0, rep(t, each = 2)), round(c(1, as.vector(rbind(c(1, s[-length(s)]), s))), 4)) }
risk <- function(d, t = seq(0, 15, 3)) kme$km_format_pairs(t, vapply(t, function(x) sum(d$time >= x), numeric(1)))
d1 <- sim(120, 0.05, 1); d2 <- sim(120, 0.09, 2)
good <- list(data_type = "km_curve", km_y_scale = "Survival probability", km_time_unit = "months",
  human_verified_km_intervention_points = corner(d1), human_verified_km_comparator_points = corner(d2),
  human_verified_km_intervention_at_risk = risk(d1), human_verified_km_comparator_at_risk = risk(d2))
chk <- web_b2_km_check(good, getwd())
ok(identical(chk$status, "PASS") && isTRUE(chk$ok) && grepl("^The rebuilt curves match the read points", chk$message) &&
  grepl("^Rebuilt hazard ratio [0-9.]+ \\(95% CI", chk$hr), "a well-read curve passes with a plain message and the rebuilt HR")
bad <- good; bad$human_verified_km_intervention_at_risk <- "0,120; 3,130"
chk_bad <- web_b2_km_check(bad, getwd())
ok(!isTRUE(chk_bad$ok) && grepl("^The curve cannot be rebuilt: Intervention: the numbers at risk increase", chk_bad$message), "an impossible risk table is not usable")
ok(is.null(web_b2_km_check(list(data_type = "reported_effect", km_intervention_points = "0,1; 3,0.9"), getwd())), "a reported-effect row is not checked")
png_file <- tempfile(fileext = ".png"); grDevices::png(png_file, 800, 600); web_b2_km_plot(chk, "months"); grDevices::dev.off()
ok(file.exists(png_file) && file.info(png_file)$size > 5000, "overlay plot of rebuilt curves, read points and numbers at risk")
ok(grepl('km<-web_b2_km_check(row,settings$engine_root)', ev, fixed = TRUE) &&
  grepl("This Kaplan-Meier row cannot be verified.", ev, fixed = TRUE), "verification refuses a Kaplan-Meier row that is not usable")
idn <- paste(readLines("web/R/identity.R", warn = FALSE), collapse = "\n")
ok(grepl('evidence_km_check=c("project_id","version_id","values")', idn, fixed = TRUE) &&
  grepl('"evidence_pdf", "evidence_km_check",', idn, fixed = TRUE), "preview and PDF are read-only requests")
ok(grepl('shiny::plotOutput("evidence_km_plot"', ui, fixed = TRUE) && grepl('shiny::downloadButton("evidence_km_pdf"', ui, fixed = TRUE),
  "the verification box shows the plot and the PDF button")

# 8. Korean text.
ko <- jsonlite::fromJSON("web/ui/i18n_ko.json", simplifyVector = FALSE)
labels <- vapply(c(km_fields, "km_coordinate_source"), function(f) web_b2_field_label(f), character(1))
upload_text <- c("Digitized points (optional)", "Upload digitized points for the intervention curve (CSV: time, value)",
  "Upload digitized points for the comparator curve (CSV: time, value)", "Every line after the header needs two numbers: time and curve value.",
  "Upload a CSV file of at most 1 MB.", "The CSV needs between 2 and 5000 points.", "A time in the CSV is negative.",
  "Hazard ratios rebuilt from Kaplan-Meier curves", "Select rows: reported hazard ratio first",
  "Set up the sensitivity analysis without rebuilt hazard ratios", "Choose the approved main analysis first.",
  "Rows selected: reported hazard ratios first. Check the selection, then complete and save the plan.",
  "Sensitivity analysis set up without rebuilt hazard ratios. Check the selection, then complete and save the plan.",
  "Every study of the main analysis uses a rebuilt hazard ratio, so there is nothing left to analyse without them.",
  "Check the rebuilt curve against the figure", "Open the PDF of this study", "Rebuild the curve from the values below",
  "No full-text PDF is saved for this report.")
for (l in c(labels, paste("Verified:", labels), "A Kaplan-Meier curve gives a hazard ratio (HR).", m$detail, upload_text))
  ok(!is.null(ko$exact[[l]]), paste("Korean text for:", l))
pat <- vapply(ko$patterns, function(p) p[[1]], character(1))
for (msg in c("Kaplan-Meier curve with numbers at risk; hazard ratio rebuilt in R/26 (time in months)",
  "12 digitized points loaded for the intervention curve. Check them against the figure, then save.",
  "12 digitized points loaded for the comparator curve. Check them against the figure, then save.",
  "2 hazard ratio(s) in this group were rebuilt from a published Kaplan-Meier curve: S2, S3. A reported hazard ratio is used first; a sensitivity analysis without the rebuilt values is recommended.",
  chk$message, chk$hr, chk_bad$message, paste("This Kaplan-Meier row cannot be verified.", chk_bad$message),
  "Warning: the rebuilt comparator curve differs from the read points by up to 0.045 at time 12, and numbers at risk differ by up to 3. Check the points or upload digitized points.",
  "Figure: Figure 2. The lines are the curves rebuilt from the points and numbers at risk below; the dots are the read points. Compare them with the figure in the PDF."))
  ok(any(vapply(pat, function(p) grepl(p, msg), logical(1))), paste("Korean pattern for:", msg))
cat("km_web: PASS\n")
