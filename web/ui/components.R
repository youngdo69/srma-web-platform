# Shared researcher-facing UI components (summaries, folded details, step
# cards). Sourced once by web/load.R so every page module, web/qc/runtime.R
# and the tests use the same definitions.
srma_has_text <- function(x) {
  !is.null(x) && length(x) > 0L && nzchar(trimws(as.character(x[[1L]])))
}

# Plain summaries for researchers; raw records stay available but folded away.
srma_details <- function(..., label = "Technical details") {
  shiny::tags$details(class = "srma-details", shiny::tags$summary(label), ...)
}

# Raw records (JSON, file checksums) are for developers, not researchers. They
# are shown only when SRMA_WEB_SHOW_TECHNICAL=1; the data stay saved either way.
srma_show_technical <- function() identical(Sys.getenv("SRMA_WEB_SHOW_TECHNICAL"), "1")

srma_raw_json <- function(x) {
  if (!srma_show_technical()) return(NULL)
  shiny::tags$pre(as.character(jsonlite::toJSON(x, auto_unbox = TRUE,
    pretty = TRUE, null = "null", na = "null", digits = NA)))
}

srma_json_details <- function(x, label = "Technical details") {
  if (!srma_show_technical()) return(NULL)
  srma_details(srma_raw_json(x), label = label)
}

# An error for the screen. Messages a researcher can act on are kept (in plain
# words); internal integrity failures become one clear instruction. The full
# message is already written to the app log by the caller.
srma_plain_error <- function(message, code = "") {
  code <- if (length(code)) as.character(code[[1L]]) else ""
  if (is.na(code)) code <- ""
  message <- paste(as.character(message), collapse = " ")
  if (grepl("API_KEY|API key|provider credential|configure credentials", message, ignore.case = TRUE))
    return("AI drafting is not set up on this computer. Ask your administrator to add the AI service key.")
  if (code %in% c("ARTIFACT_INTEGRITY_FAILED", "SOURCE_INTEGRITY_FAILED"))
    return("A saved file no longer matches its record, so the toolkit stopped to protect your data. Ask your administrator.")
  if (identical(code, "SYSTEM_FAILED"))
    return("Something went wrong inside the toolkit. Your work is saved. Try again; if it happens again, ask your administrator.")
  plain <- srma_plain_text(message)
  internal <- "\\b(checksums?|hash(es)?|artifacts?|lineage|manifest|bindings?|bound|provenance|tokens?|dossiers?|registry|integrity|digests?|source-bound|worker|packets?|fixtures?|schema|migration|SHA-?256|sidecar|contract|adapter|runtime|Rscript|immutable|staged|isolated|EFetch|ESearch|PRAGMA)\\b"
  if (grepl(internal, plain, ignore.case = TRUE, perl = TRUE))
    return("The toolkit stopped because one of its internal checks did not pass. Your work is saved. Try again; if it happens again, ask your administrator.")
  plain
}

# A step that runs in the background: a spinning circle and a plain note that
# the wait is expected, so the researcher does not click again.
srma_long_wait_text <- "This can take several minutes. Keep this page open; the result appears here by itself. You do not need to click again."
srma_running_note <- function(title, detail = srma_long_wait_text) {
  shiny::div(class = "srma-running", role = "status", `aria-live` = "polite",
    shiny::span(class = "srma-running-dot"),
    shiny::div(shiny::strong(title), shiny::p(detail)))
}

# Databases are shown by their configured display names (for example "Web of
# Science Core Collection"), never by internal keys such as "wos".
srma_database_labels <- function(databases, keys = names(databases)) {
  vapply(keys, function(k) {
    x <- databases[[k]]
    n <- if (is.list(x)) x$display_name else NULL
    if (is.character(n) && length(n) == 1L && !is.na(n) && nzchar(trimws(n))) trimws(n) else k
  }, character(1), USE.NAMES = FALSE)
}

# Every error on screen says that the step did not finish and what to do next.
srma_failed_notice <- function(message) {
  message <- trimws(paste(as.character(message), collapse = " "))
  if (!nzchar(message)) message <- "Try again; if it happens again, ask your administrator."
  if (!grepl("try again|administrator|reload|wait", message, ignore.case = TRUE))
    message <- paste(message, "Then try again.")
  paste("This step did not finish.", message)
}

# Why a processing run stopped and what to do, by the kind of failure the
# processing step recorded. Unknown kinds fall back to the plain message.
srma_job_failure_messages <- c(
  NUMERIC_CONSISTENCY_FAILED = "The AI draft contained a number that does not match your approved results, so it was not saved. Try again; if it happens again, ask your administrator.",
  CITATION_VALIDATION_FAILED = "The AI draft did not cite the verified references correctly, so it was not saved. Try again; if it happens again, ask your administrator.",
  DOCUMENT_GENERATION_FAILED = "The Word file could not be made. Try again; if it happens again, ask your administrator.",
  PROVIDER_UNAVAILABLE = "The AI service did not respond. Wait a few minutes, then try again.",
  DEPENDENCY_FAILED = "The software setup needs maintenance. Ask your administrator.",
  STALE_UPSTREAM_VERSION = "Your data changed after this run started, so it was stopped. Reload the page and start it again.")

srma_plain_job_failure <- function(code, message = "") {
  code <- if (length(code)) as.character(code[[1L]]) else ""
  if (!is.na(code) && code %in% names(srma_job_failure_messages)) return(srma_job_failure_messages[[code]])
  message <- paste(as.character(message), collapse = " ")
  message <- sub("The diagnostic record is available to the operator\\.?|The operator can inspect the diagnostic record\\.?|The operator can safely retry this check\\.?",
    "Try again; if it happens again, ask your administrator.", message)
  srma_plain_error(message, code)
}

# Files a researcher opens (Word, Excel, tables, figures, PDFs). Records the
# toolkit keeps for its own checks are shown only on request.
srma_researcher_file <- function(file) {
  file <- tolower(basename(as.character(file)))
  grepl("\\.(docx|xlsx|csv|png|jpe?g|svg|pdf|tiff?)$", file) &
    !grepl("(^r[0-9]{2}_|r40|registry|_state\\.|contract|manifest|audit|checkpoint|pmid_tokens|^render-figure|_map\\.csv$|failures\\.csv$|reverification|database_input_gate)", file)
}

# Saved times are UTC (ISO 8601); show them in the computer's local time.
srma_local_time <- function(x) {
  raw <- as.character(x)
  t <- as.POSIXct(sub("Z$", "", raw), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
  out <- format(t, "%Y-%m-%d %H:%M", tz = "")
  out[is.na(t)] <- raw[is.na(t)]
  out[is.na(out)] <- ""
  out
}

# Plain words for the status codes the toolkit records internally.
srma_plain_codes <- c(
  PASS = "passed", PASSED = "passed", FAIL = "failed", FAILED = "could not finish",
  COMPLETE = "finished", COMPLETED = "finished", QUEUED = "waiting to start",
  RUNNING = "in progress", PREPARING = "preparing", ACCEPTING = "saving",
  CANCELLED = "cancelled", BLOCKED = "on hold", WARNING = "needs a look",
  APPROVED = "approved", REJECTED = "rejected", PENDING = "waiting",
  NOT_RUN = "not run yet", NOT_ASSESSED = "not checked yet", NOT_STARTED = "not started",
  NOT_REQUIRED = "not needed", NOT_REGISTERED = "not started", UNRECORDED = "not recorded",
  UNKNOWN = "unknown", PLAN = "plan", HISTORICAL = "older version",
  REVIEW_REQUIRED = "ready for your review", AUTHOR_REVIEW_REQUIRED = "ready for your review",
  HUMAN_AUTHOR_REVIEW_REQUIRED = "ready for your review",
  USER_ACTION_REQUIRED = "needs your action", READY_FOR_REVIEW = "ready to check and approve",
  STALE_UPSTREAM_VERSION = "based on older data",
  NUMERIC_CONSISTENCY_FAILED = "number check failed",
  CITATION_VALIDATION_FAILED = "reference check failed",
  DOCUMENT_GENERATION_FAILED = "the Word file could not be made",
  ARTIFACT_INTEGRITY_FAILED = "a saved file did not match its record",
  SOURCE_INTEGRITY_FAILED = "the source data did not match their record",
  PROVIDER_UNAVAILABLE = "the AI service was unavailable",
  VALIDATION_FAILED = "the input check failed", SYSTEM_FAILED = "a system problem",
  DEPENDENCY_FAILED = "the software setup needs maintenance", ENGINE_FAILED = "processing failed")

# Internal step names (R/34 ...) and record IDs mean nothing to researchers.
srma_plain_steps <- c("27" = "meta-analysis", "34" = "tables and figures", "35" = "PRISMA diagram",
  "38" = "evidence package", "39" = "manuscript archive", "40" = "numbers and citations check")

# What each manuscript check looks at, in the researcher's words. The stored
# rule text (also given to the AI check) stays unchanged.
srma_plain_check_names <- c(
  INPUT_PROTOCOL = "Your approved protocol",
  INPUT_STUDY_SELECTION = "Your final list of included studies",
  INPUT_OUTCOME_HARMONIZATION = "Your decisions on combining outcomes",
  INPUT_ANALYSES = "Your approved analyses",
  INPUT_AUTHOR_REVIEW = "Your review of the manuscript",
  INPUT_HUMAN_CONFIRMATION = "Your confirmation of the check results",
  INPUT_R38 = "Evidence package (prepare and approve it below)",
  INPUT_R39 = "Manuscript archive (prepare and approve it below)",
  INPUT_REVISION = "Your edits match the saved manuscript",
  INPUT_QC_POLICY = "Check settings",
  INPUT_STATISTICAL_METHODS = "Statistical methods match your protocol and analyses",
  SYNTHESIS_ROUTE = "The type of synthesis matches your protocol",
  PRISMA_SELECTION = "The PRISMA diagram matches your included studies",
  REFERENCE_APPROVAL = "Your approval of the reference list",
  ROB_APPROVAL = "Risk-of-bias assessment",
  GRADE_APPROVAL = "Certainty of evidence (GRADE)",
  STUDY_AND_PARTICIPANT_COUNTS = "Study and participant numbers",
  METHODS_PROTOCOL = "Methods match your protocol",
  NUMERIC_CLAIMS = "Numbers in the text match your results",
  CITATION_INTEGRITY = "References are cited correctly",
  ARTIFACT_COVERAGE = "Every table and figure is in the manuscript",
  IDENTIFIER_INTEGRITY = "No internal codes in the text",
  DOCUMENT_STRUCTURE = "The Word file has all required sections, tables and figures",
  CROSS_SECTION_SEMANTICS = "Sections agree with each other",
  STATISTICAL_METHODS_REPORTING = "Statistical methods are described completely",
  NARRATIVE_STUDY_RESULTS = "Study results in the text match your data",
  NARRATIVE_INTERPRETATION = "Conclusions follow from the study results",
  PAIRWISE_STUDY_COUNTS = "Number of studies in each pooled result",
  PAIRWISE_ESTIMATES_CI = "Pooled effects, confidence intervals and heterogeneity",
  PAIRWISE_ADDITIONAL_ANALYSES = "Subgroup and sensitivity analyses",
  PAIRWISE_ARTIFACT_NUMERICS = "Numbers agree across text, tables and figures",
  PAIRWISE_DIRECTION = "Direction and interpretation of each effect")

srma_plain_check <- function(id, basis = "") {
  id <- if (is.null(id)) "" else as.character(id)
  if (length(id) == 1L && id %in% names(srma_plain_check_names)) srma_plain_check_names[[id]]
  else srma_plain_text(basis)
}

# Turns a status or error message into plain English for the screen. Use it
# only for messages, never for manuscript text or study data.
srma_plain_text <- function(x) {
  if (is.null(x) || !length(x)) return(x)
  x <- as.character(x)
  vapply(x, function(s) {
    if (is.na(s) || !nzchar(s)) return(s)
    # Versions and records are named by their saved label, not by an ID.
    s <- gsub("\\b(?:Version|version|job|Job|ID|id)\\s+[0-9a-f]{16,}\\b\\s*", "", s, perl = TRUE)
    s <- gsub("\\b[0-9a-f]{16,}\\b", "", s, perl = TRUE)
    s <- gsub("\\b(?:CANONICAL_)?R(?:3[45])_PASS\\b", "passed", s, perl = TRUE)
    for (k in names(srma_plain_steps)) {
      s <- gsub(paste0("\\(R/", k, "\\)"), "", s, perl = TRUE)
      s <- gsub(paste0("(?:standalone\\s+)?(?:canonical\\s+)?R/?", k, "\\b"), srma_plain_steps[[k]], s, perl = TRUE)
    }
    s <- gsub("(?:standalone\\s+|canonical\\s+)?R/[0-9]{2}\\b", "processing step", s, perl = TRUE)
    s <- gsub("\\bWorker\\s+", "", s, perl = TRUE)
    s <- gsub("\\b(?:the\\s+)?operator\\b", "your administrator", s, perl = TRUE, ignore.case = TRUE)
    s <- gsub("\\bpreflight\\b", "check", s, perl = TRUE, ignore.case = TRUE)
    s <- gsub("\\b[Cc]anonical\\s+", "", s, perl = TRUE)
    codes <- regmatches(s, gregexpr("\\b[A-Z][A-Z0-9]*(?:_[A-Z0-9]+)+\\b|\\b(?:PASS|PASSED|FAIL|FAILED|COMPLETE|COMPLETED|QUEUED|RUNNING|PREPARING|ACCEPTING|CANCELLED|BLOCKED|WARNING|APPROVED|REJECTED|PENDING|UNRECORDED|UNKNOWN|HISTORICAL)\\b", s, perl = TRUE))[[1L]]
    for (code in unique(codes)) {
      # Record identifiers (e.g. SCR_000396) name a study report; keep them.
      if (grepl("^[A-Z]+_[0-9]+$", code, perl = TRUE)) next
      plain <- if (code %in% names(srma_plain_codes)) srma_plain_codes[[code]]
        else tolower(gsub("_", " ", code, fixed = TRUE))
      s <- gsub(paste0("\\b", code, "\\b"), plain, s, perl = TRUE)
    }
    s <- gsub("[ \t]{2,}", " ", s, perl = TRUE)
    s <- gsub("\\s+([.,;:])", "\\1", s, perl = TRUE)
    s <- gsub("([:;])\\1+", "\\1", s, perl = TRUE)
    trimws(s)
  }, character(1), USE.NAMES = FALSE)
}

srma_summary_list <- function(items) {
  items <- Filter(function(v) !is.null(v) && length(v) && any(nzchar(trimws(as.character(unlist(v))))), items)
  if (!length(items)) return(NULL)
  shiny::tags$dl(class = "srma-summary-list", lapply(names(items), function(k)
    shiny::tagList(shiny::tags$dt(k), shiny::tags$dd(paste(as.character(unlist(items[[k]])), collapse = ", ")))))
}

# Display-only rounding; stored results keep full precision.
srma_format_number <- function(x, p_value = FALSE) {
  v <- suppressWarnings(as.numeric(x))
  if (length(x) != 1L || is.na(v)) return(paste(unlist(x), collapse = "; "))
  if (p_value && v < 0.001) return("<0.001")
  if (v == round(v) && abs(v) < 1e6) return(format(v, scientific = FALSE))
  formatC(v, digits = 3, format = "f")
}

# Numbered step cards for multi-step pages, and a banner naming the current step.
srma_step <- function(number, title, ..., hint = NULL) {
  shiny::div(class = "srma-step",
    shiny::div(class = "srma-step-head", shiny::span(number, class = "srma-step-num"), shiny::h4(title)),
    if (!is.null(hint)) shiny::p(hint, class = "srma-step-hint"),
    ...)
}

srma_step_banner <- function(number, total, title, text = NULL, done = FALSE) {
  shiny::div(class = paste("srma-step-banner", if (isTRUE(done)) "done" else ""),
    shiny::strong(if (isTRUE(done)) title else paste0("Step ", number, " of ", total, ": ", title)),
    if (!is.null(text)) shiny::span(text))
}

srma_version_name <- function(versions, id) {
  if (!srma_has_text(id) || is.null(versions) || !nrow(versions) || !"label" %in% names(versions)) return("")
  hit <- versions$label[versions$id == as.character(id[[1L]])]
  if (length(hit)) hit[[1L]] else ""
}
