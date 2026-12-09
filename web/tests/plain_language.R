source("web/load.R"); source("web/ui/app.R")

# 1. No developer jargon in researcher-facing strings. Uses the R parser, so
# every string literal is checked (a regex over lines missed some).
local({
  files <- c(file.path("web/ui", c("analysis.R", "app.R", "evidence.R", "manuscript.R", "final_qc.R",
    "synthesis_nav.R", "download_center.R", "narrative_source_review.R", "narrative_batch_review.R",
    "deployment.R", "security_audit.R", "components.R")), "web/qc/runtime.R")
  banned <- "canonical|immutable|\\bworker\\b|human gate|\\bartifacts?\\b|\\boperator\\b|lineage|checksum|version-bound|\\bR/[0-9]"
  # Intentional exceptions: internal tab value (the menu shows "Results"), the
  # automated-test sign-in text (development only), and SQL statements.
  allowed <- c("\"Results / Artifacts\"",
    "\"Automated testing workspace. Enter the session credential supplied by the test operator.\"",
    "\"R/40|R40|SCIENTIFIC RELEASE\"")  # pattern that reads AI findings (data)
  hits <- character()
  for (f in files) {
    pd <- utils::getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8"))
    s <- pd[pd$token == "STR_CONST", c("line1", "text")]
    s <- s[grepl(" ", s$text) & !s$text %in% allowed &
      !grepl("^.(SELECT|WITH|UNION|INSERT|UPDATE|FROM|WHERE|AND|JOIN)\\b", s$text) &
      grepl(banned, s$text, ignore.case = TRUE, perl = TRUE), ]
    if (nrow(s)) hits <- c(hits, paste0(f, ":", s$line1, ": ", s$text))
  }
  if (length(hits)) stop("Developer terms in UI text:
", paste(hits, collapse = "
"))
  cat("UI wording scan PASS
")
})

# 1b. One UI language (English). Hangul may appear only in comments and in the
# two patterns that match Korean wording inside AI findings (data, not UI).
local({
  files <- c(list.files("web/ui", "\\.R$", full.names = TRUE), "web/qc/runtime.R",
    list.files("web/R", "\\.R$", full.names = TRUE))
  files <- files[!grepl("app_backup", files)]
  data_patterns <- "시점 불일치|간접 근거"
  hits <- character()
  for (f in files) {
    lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
    code <- sub("^\\s*#.*$", "", lines)
    bad <- grepl("[가-힣]", code) & !grepl(data_patterns, code)
    if (any(bad)) hits <- c(hits, paste0(f, ":", which(bad)))
  }
  if (length(hits)) stop("Non-English UI text:\n", paste(hits, collapse = "\n"))
  cat("Single UI language PASS\n")
})

# 2. Helpers: readable summaries, folded raw records, display-only rounding.
local({
  html <- as.character(srma_json_details(list(sha = "abc123")))
  stopifnot(grepl("<details", html), grepl("Technical details", html), grepl("abc123", html))
  stopifnot(is.null(srma_summary_list(list(Empty = "", Missing = NULL))))
  stopifnot(grepl("<dt>Outcome</dt>", as.character(srma_summary_list(list(Outcome = "Mortality", Blank = "")))),
    !grepl("Blank", as.character(srma_summary_list(list(Outcome = "Mortality", Blank = "")))))
  stopifnot(identical(srma_format_number(0.123456789), "0.123"), identical(srma_format_number(12), "12"),
    identical(srma_format_number(0.0004, p_value = TRUE), "<0.001"), identical(srma_format_number("REML"), "REML"))
  cat("Summary helpers PASS\n")
})

# 3. Analysis and Final QC screens show summaries, with raw records folded away.
local({
  harness <- function(server_fn, fake_request) function(input, output, session) {
    notice <- shiny::reactiveVal(""); refresh <- shiny::reactiveVal(0L)
    safe <- function(expr) tryCatch(expr, error = function(e) { notice(conditionMessage(e)); NULL })
    server_fn(input, output, session, fake_request, safe, notice, refresh)
  }
  versions <- data.frame(id = c("ev", "ms"), label = c("Version 3 · Study data ready · 2026-11-20",
    "Version 5 · Approved manuscript · 2026-11-22"), stringsAsFactors = FALSE)
  empty_jobs <- data.frame(id = character(), version_id = character(), operation = character(),
    state = character(), created_at = character())
  analysis <- list(stage = "RESULT", current = TRUE,
    plan = list(role = "PRIMARY", outcome = "Atrial fibrillation", timepoint = "30 days", estimate_basis = "RAW",
      row_ids = list("r1", "r2", "r3"), diagnostics = TRUE, exploratory = FALSE, rationale = "Protocol 4.2"),
    result = list(summary = list(studies = 3, pooled_effect = 0.712345678, p_value = 0.00004, tau2 = 0.0123456,
      model_name = "Random effects"), warnings = list("Fewer than 10 studies")))
  req_a <- function(action, args = list()) switch(action, analysis_view = analysis,
    view = list(gates = data.frame(), jobs = empty_jobs, versions = versions), NULL)
  shiny::testServer(harness(web_c1_server, req_a), {
    session$setInputs(project = "p", version = "v", analysis_load = 1); session$flushReact()
    plan <- output$analysis_plan_summary$html
    stopifnot(grepl("Atrial fibrillation", plan), grepl("Raw counts/measurements", plan),
      grepl("<dd>3</dd>", plan), grepl("<details", plan), !grepl("^\\s*\\{", plan))
    res <- output$analysis_results
    stopifnot(grepl("Pooled effect", res), grepl("0.712", res), !grepl("0.712345678", res),
      grepl("&lt;0.001", res), grepl("Tau", res), !grepl("tau2", res))
    warn <- output$analysis_warnings$html
    stopifnot(grepl("Fewer than 10 studies", warn), !grepl("operator|canonical", warn))
  })
  qc <- list(effective_status = "USER_ACTION_REQUIRED", eligibility = list(RELEASE_ELIGIBLE = FALSE),
    proof = list(manuscript_version = "ms", evidence_version = "ev", analyses = list(a1 = 1, a2 = 2),
      source_sha256 = "deadbeef"), result = list(checks = list(), findings = list()), external = list())
  req_q <- function(action, args = list()) switch(action, qc_view = qc,
    qc_list = data.frame(id = "q1", status = "PENDING", created_at = "now"),
    view = list(versions = versions), NULL)
  shiny::testServer(harness(web_c3_server, req_q), {
    session$setInputs(project = "p", qc_id = "q1", qc_load = 1); session$flushReact()
    src <- output$qc_source$html
    stopifnot(grepl("Version 5 · Approved manuscript", src, fixed = TRUE), grepl("Version 3 · Study data ready", src, fixed = TRUE),
      grepl("<dd>2</dd>", src), grepl("<details", src), grepl("deadbeef", src))
    el <- output$qc_eligibility$html
    stopifnot(grepl("Ready for release", el), grepl("<dd>No</dd>", el), grepl("<details", el))
    stopifnot(grepl("Release blocked", output$qc_status))
  })
  cat("Analysis and Final QC summaries PASS\n")
})
