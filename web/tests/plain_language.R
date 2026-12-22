# Researcher-facing messages carry no internal codes, step numbers or record
# IDs, and raw records are shown only in developer mode.
source("web/ui/components.R")
source("web/ui/security_audit.R")

# Status and error messages become plain English.
p <- srma_plain_text(c(
  "Worker FAILED : Processing could not finish. The diagnostic record is available to the operator.",
  "PRISMA: CANONICAL_R35_PASS | Tables and figures: CANONICAL_R34_PASS.",
  "New saved Version 87ac6470cc9f0f7353901b4107da37b8 is ready.",
  "Run canonical R/40 claim mapping.",
  "Evidence package (R/38) - Not prepared",
  "State: USER_ACTION_REQUIRED"))
stopifnot(!any(grepl("Worker|operator|CANONICAL|R/[0-9]|[0-9a-f]{16}|_", p)),
  grepl("your administrator", p[[1]]), grepl("PRISMA: passed", p[[2]], fixed = TRUE),
  identical(p[[5]], "Evidence package - Not prepared"), grepl("needs your action", p[[6]]))
# Report identifiers shown in the record list stay readable; codes still become words.
stopifnot(identical(srma_plain_text("Full-text PDF saved for SCR_000396 (Woo 2017). State: USER_ACTION_REQUIRED"),
  "Full-text PDF saved for SCR_000396 (Woo 2017). State: needs your action"))
stopifnot(identical(srma_plain_text("Proceed to R/27 after confirming clinical compatibility."),
  "Proceed to meta-analysis after confirming clinical compatibility."))
# Scientific text is left alone.
stopifnot(identical(srma_plain_text("RR 0.67 (95% CI 0.25 to 1.78); eGFR <30."),
  "RR 0.67 (95% CI 0.25 to 1.78); eGFR <30."))

# Errors: actionable messages stay, internal failures become one instruction.
stopifnot(identical(srma_plain_error("Enter a review title.", "VALIDATION_FAILED"), "Enter a review title."),
  grepl("ask your administrator", srma_plain_error("Result artifact checksum mismatch.", "VALIDATION_FAILED")),
  grepl("protect your data", srma_plain_error("x", "ARTIFACT_INTEGRITY_FAILED")),
  grepl("AI service key", srma_plain_error("Configure OPENAI_API_KEY in the engine .env.")),
  grepl("needs maintenance", srma_plain_error("The scientific processing environment needs maintenance.", "DEPENDENCY_FAILED")))

# A stopped run says why and what to do, by the kind of failure.
stopifnot(grepl("does not match your approved results", srma_plain_job_failure("NUMERIC_CONSISTENCY_FAILED", "x")),
  grepl("start it again", srma_plain_job_failure("STALE_UPSTREAM_VERSION", "x")),
  identical(srma_plain_job_failure("VALIDATION_FAILED", "This result does not belong to the selected version."),
    "This result does not belong to the selected version."),
  identical(srma_plain_job_failure("", "Processing could not finish. The diagnostic record is available to the operator."),
    "Processing could not finish. Try again; if it happens again, ask your administrator."))

# Check names in the researcher's words; unknown checks fall back to plain text.
stopifnot(identical(srma_plain_check("NUMERIC_CLAIMS", "Run canonical R/40 claim mapping."),
  "Numbers in the text match your results"),
  !grepl("R/40", srma_plain_check("NEW_RULE", "Run canonical R/40 claim mapping.")))

# Raw records only in developer mode.
Sys.unsetenv("SRMA_WEB_SHOW_TECHNICAL")
stopifnot(is.null(srma_json_details(list(a = 1))), is.null(srma_raw_json(list(a = 1))))
Sys.setenv(SRMA_WEB_SHOW_TECHNICAL = "1")
stopifnot(!is.null(srma_json_details(list(a = 1))))
Sys.unsetenv("SRMA_WEB_SHOW_TECHNICAL")

# Local time display.
stopifnot(grepl("^2026-12-1[78] [0-9]{2}:[0-9]{2}$", srma_local_time("2026-12-17T15:40:54.498011Z")),
  identical(srma_local_time("not a time"), "not a time"))

# Activity list: plain actions, no IDs or raw details, no progress ticks.
a <- data.frame(created_at = c("2026-12-17T15:41:03Z", "2026-12-17T15:40:37Z", "2026-12-17T15:20:32Z", "2026-12-17T15:10:00Z"),
  event_type = c("JOB_FAILED", "JOB_PROGRESS", "ARTIFACT_DOWNLOADED", "SOMETHING_NEW_HAPPENED"),
  actor_id = c(NA, NA, "local-researcher", "someone"),
  object_id = rep("6a416a1ed0706053fafbea0dfc6d5d8f", 4),
  detail = c('{"artifacts":0}', '{"progress":30}', '{"checksum":"abc","logical_name":"meta_analysis_summary.csv"}', "[]"),
  stringsAsFactors = FALSE)
d <- srma_audit_display(a)
stopifnot(nrow(d) == 3L, identical(names(d), c("Time", "Action", "By", "Details")),
  identical(d$Action, c("Processing could not finish", "File downloaded", "Something new happened")),
  identical(d$By, c("Toolkit", "You", "someone")),
  identical(d$Details[[2]], "meta_analysis_summary.csv"),
  !any(grepl("[0-9a-f]{16}", unlist(d))))
# Internal records stay out of the researcher's lists.
stopifnot(identical(srma_researcher_file(c("forest_primary.png", "Manuscript.docx",
  "verified_reference_expansion.json", "r40_bound_inspection.json", "task018_database_input_gate.csv",
  "meta_analysis_summary.csv")), c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE)))
a2 <- data.frame(created_at = "2026-12-17T15:20:32Z", event_type = "ARTIFACT_DOWNLOADED",
  actor_id = "local-researcher", detail = '{"logical_name":"r40_bound_inspection.json"}', stringsAsFactors = FALSE)
stopifnot(identical(srma_audit_display(a2)$Details, "Technical record"))
cat("plain_language: PASS\n")
