# NMA report text: every number traces to an R/27N output, a plan setting or a
# recorded decision; any changed number or table value is detected; the Word
# report and supplement are written. Fixture: netmeta's smokingcessation
# (24 studies, 4 treatments, 2 three-arm studies). Scientific runtime.
source("web/tests/fixtures/nma_fixture.R")
`%||b2%` <- function(x, y) if (is.null(x) || !length(x) || is.na(x[1])) y else x
source("web/R/nma.R")  # network geometry (web_nma_geometry)
source("web/adapter/nma_report.R")
data(smokingcessation)
s <- smokingcessation; s$study <- sprintf("S%02d", seq_len(nrow(s)))
arms <- nma_wide_to_arms(s, "study", c("treat1", "treat2", "treat3"),
  list(n = c("n1", "n2", "n3"), events = c("event1", "event2", "event3")))
r <- nma_run(nma_spec(method_tau = "REML", outcome = "Smoking cessation"), arms)
stopifnot(identical(r$status$status, "PASS"))
tables <- web_nma_report_tables(r$root)
trts <- tables$treatments_and_ranking$treatment
out <- list.files(file.path(r$root, "results/network_meta_analysis"), recursive = TRUE, full.names = TRUE)
rel <- substring(out, nchar(r$root) + 2L)
others <- setdiff(trts, "A")
packet <- list(nma_id = "fixture", stage = "APPROVED",
  plan = list(outcome = "Smoking cessation", timepoint = "12 months", design = "randomized trial", outcome_type = "BINARY",
    effect_measure = "OR", reference_treatment = "A", small_values = "BAD", method_tau = "REML", method_rationale = "",
    confidence_level = 0.95, zero_event_increment = 0.5, transitivity = "SIMILAR",
    transitivity_note = "Similar populations and 6 to 12 month follow-up", treatments = as.list(trts),
    dictionary = lapply(trts, function(t) list(arm_label = t, treatment = t, rationale = ""))),
  result = list(status = "PASS", R = r$summary$R, packages = list(netmeta = r$summary$packages$netmeta), warnings = list(),
    output_hashes = stats::setNames(lapply(out, web_sha), rel)),
  result_review = list(certainty = lapply(others, function(t) list(treatment = t, rating = "Moderate", reason = "Imprecision"))))

# 1. Text and trace.
txt <- web_nma_report_text(packet, tables)
chk <- web_nma_report_check(txt$text, txt$segments, packet, tables)
if (chk$status != "PASS") stop(paste(unlist(chk$problems), collapse = " | "))
est <- tables$estimates_vs_reference
for (i in seq_len(nrow(est))) stopifnot(grepl(sprintf("%s, OR %.2f (%.2f to %.2f)", est$treatment[i], est$effect[i], est$lower_ci[i],
  est$upper_ci[i]), txt$text, fixed = TRUE))
stopifnot(grepl("The network included 24 studies comparing 4 treatments", txt$text, fixed = TRUE),
  grepl("2 studies had more than two arms", txt$text, fixed = TRUE),
  grepl("netmeta package (version 3.7.0)", txt$text, fixed = TRUE),
  grepl("rankings are uncertain", txt$text, fixed = TRUE), chk$numbers_checked >= 15L)
# Every number token in the text sits inside a traced segment (none in literal text).
lit <- paste(vapply(Filter(function(z) z$type == "text", txt$segments), `[[`, "", "text"), collapse = "")
stopifnot(!grepl("[0-9]", lit))
cat("PASS: report text numbers trace to R/27N outputs, plan settings or decisions (", chk$numbers_checked, " numbers)\n", sep = "")
# A plan with a named time window states the reported time points; they pass the check.
pw <- packet; pw$plan$timepoint <- "6 to 12 months"; pw$plan$reported_timepoints <- list(R1 = "6 months", R2 = "12 months")
tw <- web_nma_report_text(pw, tables)
stopifnot(web_nma_report_check(tw$text, tw$segments, pw, tables)$status == "PASS",
  grepl("at 6 to 12 months (time window; the studies reported 6 months, 12 months)", tw$text, fixed = TRUE))
cat("PASS: a time-window plan reports the studies' time points and passes the numbers check\n")

# 2. Tampering is detected.
bad_text <- sub(sprintf("%.2f", est$effect[1]), "9.99", txt$text, fixed = TRUE)
stopifnot(web_nma_report_check(bad_text, txt$segments, packet, tables)$status == "FAIL")
t2 <- tables; t2$estimates_vs_reference$effect[1] <- t2$estimates_vs_reference$effect[1] * 1.1
stopifnot(web_nma_report_check(txt$text, txt$segments, packet, t2)$status == "FAIL")
seg <- txt$segments; seg[[2]]$text <- paste(seg[[2]]$text, "in 2019")
stopifnot(web_nma_report_check(paste(vapply(seg, `[[`, "", "text"), collapse = ""), seg, packet, tables)$status == "FAIL")
seg <- txt$segments; k <- which(vapply(seg, function(z) z$type == "name", NA))[1]; seg[[k]]$text <- "Drug Z 50 mg"
stopifnot(web_nma_report_check(paste(vapply(seg, `[[`, "", "text"), collapse = ""), seg, packet, tables)$status == "FAIL")
cat("PASS: a changed number, table value, untraced literal number or unknown name fails the check\n")

# 3. QC checks of the publication QC policy, section 6.
disp <- web_nma_report_display(packet, tables, r$root)
qc <- web_nma_qc_section6(packet, tables, txt$text, chk, !is.null(disp$s1), disp$rob_studies)
stopifnot(qc$status[qc$check == "Connected network"] == "PASS", qc$status[qc$check == "Consistency assessed"] == "PASS",
  qc$status[qc$check == "Certainty per comparison"] == "PASS", qc$status[qc$check == "No ranking-based recommendation"] == "PASS",
  qc$status[qc$check == "Risk of bias per study"] == "NOT_ASSESSED", all(qc$status %in% c("PASS", "WARNING", "NOT_ASSESSED", "NOT_APPLICABLE")))
p2 <- packet; p2$result_review$certainty <- p2$result_review$certainty[1]
q2 <- web_nma_qc_section6(p2, tables, txt$text, chk, FALSE, character()); stopifnot(q2$status[q2$check == "Certainty per comparison"] == "FAIL")
q3 <- web_nma_qc_section6(packet, tables, paste(txt$text, "We recommend B."), chk, FALSE, character())
stopifnot(q3$status[q3$check == "No ranking-based recommendation"] == "FAIL")
cat("PASS: QC section 6 checks report real results\n")

# 4. Report files.
b <- web_nma_report_build(r$root, packet)
stopifnot(all(file.exists(file.path(r$root, b$outputs))))
doc <- officer::docx_summary(officer::read_docx(file.path(r$root, "results/nma_report/nma_report.docx")))
body <- paste(doc$text, collapse = "\n")
stopifnot(grepl("The network included 24 studies", body, fixed = TRUE), grepl("Table 3. League table", body, fixed = TRUE),
  grepl("PRISMA-NMA", body, fixed = TRUE), sum(doc$content_type == "table cell") > 50L)
sh <- openxlsx::getSheetNames(file.path(r$root, "results/nma_report/nma_supplement.xlsx"))
stopifnot(all(c("Treatments", "Estimates", "League", "S4_PRISMA_NMA", "S5_Checklist", "S6_QC") %in% sh))
j <- jsonlite::read_json(file.path(r$root, "results/nma_report/nma_report_checks.json"))
stopifnot(j$numbers$status == "PASS", identical(j$text_sha256, web_sha(file.path(r$root, "results/nma_report/nma_report_text.md"))))
# Every item of the benchmark checklist (plan §12.4) is produced or marked.
cov <- web_nma_ho_coverage(); stopifnot(nrow(cov) == 15L, all(nzchar(cov$status)))
# An output changed after approval stops the report.
writeLines("x", file.path(r$root, "results/network_meta_analysis/tables/nma_studies.csv"))
stopifnot(inherits(tryCatch(web_nma_report_build(r$root, packet), error = identity), "error"))
cat("PASS: nma_manuscript_numbers (Word report, supplement, checks record)\n")
if (nzchar(Sys.getenv("NMA_SHOW_TEXT"))) cat(txt$text)
