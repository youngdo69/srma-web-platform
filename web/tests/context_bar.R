source("web/load.R"); source("web/ui/app.R")

# Version names say what each version is and when it was saved.
local({
  v <- data.frame(
    version = c(5L, 4L, 3L, 2L, 1L, 6L),
    created_at = c("2026-11-21T10:00:00Z", "2026-11-20T10:00:00Z", "2026-11-19T10:00:00Z",
      "2026-11-18T10:00:00Z", "2026-11-17T10:00:00Z", "2026-11-22T10:00:00Z"),
    kind = c("CANONICAL", "CANONICAL", "CANONICAL", "CANONICAL", "SEED", "CANONICAL"),
    origin_kind = c("", "", "", "ACTIVATED", "", ""),
    evidence_stage = c("", "", "READY", "", "", ""),
    analysis_stage = c("", "APPROVED", "", "", "", ""),
    manuscript_stage = c("DRAFT", "", "", "", "", ""),
    stringsAsFactors = FALSE)
  got <- web_version_label(v)
  want <- c("Version 5 · Manuscript draft · 2026-11-21", "Version 4 · Approved results · 2026-11-20",
    "Version 3 · Study data ready · 2026-11-19", "Version 2 · Approved review plan · 2026-11-18",
    "Version 1 · Research topic · 2026-11-17", "Version 6 · Review plan · 2026-11-22")
  if (!identical(got, want)) stop("unexpected labels: ", paste(got, collapse = " | "))
  stopifnot(identical(web_version_label(v[0, ]), character()))
  # The day is the researcher's local day (saved times are UTC).
  old <- Sys.getenv("TZ"); Sys.setenv(TZ = "Asia/Seoul")
  late <- web_version_label(transform(v[1, ], created_at = "2026-12-17T15:27:03.350456Z"))
  if (nzchar(old)) Sys.setenv(TZ = old) else Sys.unsetenv("TZ")
  stopifnot(identical(late, "Version 5 · Manuscript draft · 2026-12-18"))
  cat("Version labels PASS\n")
})

# The review/version bar appears on work pages, follows the selected version,
# and is hidden on the dashboard and settings.
local({
  source("web/tests/fixture.R")
  s <- web_settings(data_root = tempfile("ctx-ui-")); con <- web_db(s); web_migrate(con, s); web_local_identity(con)
  DBI::dbExecute(con, "INSERT INTO external_identities VALUES('local-test','ctx-test','local-researcher')")
  Sys.setenv(SRMA_WEB_TEST_IDP = "1"); provider <- web_test_provider("ctx-test")
  login_token <- web_sign_in(con, provider$provider, provider$credential)
  p <- web_import_project(con, s, "local-researcher", "local-workspace", web_fixture(tempfile("ctx-")))
  title <- DBI::dbGetQuery(con, "SELECT title FROM projects")$title[[1L]]
  shiny::testServer(web_app(s), {
    session$setInputs(credential = login_token, login = 1); session$flushReact()
    session$setInputs(csrf = csrf, project = p$project_id, version = p$version_id, page = "my_projects"); session$flushReact()
    stopifnot(is.null(output$context_bar$html) || !nzchar(output$context_bar$html))
    label <- web_view(con, "local-researcher", p$project_id)$versions$label[[1L]]
    stopifnot(grepl("^Version 1 · ", label))
    for (page in c("Search / Study Import", "Meta-analysis", "Manuscript", "Final QC", "Download Center")) {
      session$setInputs(page = page); session$flushReact()
      bar <- output$context_bar$html
      stopifnot(grepl(title, bar, fixed = TRUE), grepl(label, bar, fixed = TRUE),
        grepl("context_change", bar), !grepl("Updated to your latest save", bar, fixed = TRUE))
    }
    # A save on a work page that moves to a new version is announced in the bar.
    session$setInputs(version = "missing-version"); session$flushReact()
    stopifnot(grepl("No version selected", output$context_bar$html), grepl("Updated to your latest save", output$context_bar$html))
    session$setInputs(page = "Security & Audit"); session$flushReact()
    stopifnot(is.null(output$context_bar$html) || !nzchar(output$context_bar$html))
    session$setInputs(page = "Final QC", version = p$version_id); session$flushReact()
    session$setInputs(context_change = 1); session$flushReact()
    stopifnot(identical(nav_section(), "dashboard"))
  })
  cat("Context bar Shiny rendering PASS\n")
})
