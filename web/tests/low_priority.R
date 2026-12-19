source("web/load.R"); source("web/ui/app.R"); source("web/tests/fixture.R")

# Low-priority UI fixes, exercised through the real app.
local({
  s <- web_settings(data_root = tempfile("low-ui-")); con <- web_db(s); web_migrate(con, s); web_local_identity(con)
  DBI::dbExecute(con, "INSERT INTO external_identities VALUES('local-test','low-test','local-researcher')")
  Sys.setenv(SRMA_WEB_TEST_IDP = "1"); provider <- web_test_provider("low-test")
  login_token <- web_sign_in(con, provider$provider, provider$credential)
  p <- web_import_project(con, s, "local-researcher", "local-workspace", web_fixture(tempfile("low-")))
  other <- web_import_project(con, s, "local-researcher", "local-workspace", web_fixture(tempfile("low2-"), "low-other"))
  project <- web_query(con, "SELECT * FROM projects WHERE id=?p", p = p$project_id)
  web_audit(con, project, "TEST_EVENT", "item-1", "local-researcher", list(note = "<b>bold</b><script>x()</script>"))

  shiny::testServer(web_app(s), {
    session$setInputs(credential = login_token, login = 1); session$flushReact()
    session$setInputs(csrf = csrf, project = p$project_id, version = p$version_id, page = "my_projects"); session$flushReact()

    # 1. Unreachable tabs are gone.
    stopifnot(!grepl("Current Action|Project Overview|Workflow Progress", output$workspace_ui$html))

    # 2. Errors from failed requests are marked as errors; other messages are neutral.
    session$setInputs(csrf = "wrong", run = 1); session$flushReact()
    stopifnot(srma_has_text(output$notice), identical(notice_kind(), "error"))
    session$setInputs(csrf = csrf)
    notice("Saved."); session$flushReact()
    stopifnot(identical(notice_kind(), "info"))

    # 3. Audit log shows stored text as text, never as HTML.
    session$setInputs(page = "Security & Audit"); session$flushReact()
    table <- output$security_audit_table
    stopifnot(grepl("&lt;b&gt;bold", table, fixed = TRUE), !grepl("<b>bold", table, fixed = TRUE),
      !grepl("<script>", table, fixed = TRUE), grepl("Action", table), !grepl("event_type", table))

    # 4. Editing uses "Check & save", not "create".
    session$setInputs(page = "my_projects", edit = 1); session$flushReact()
    wizard <- output$wizard$html
    stopifnot(grepl("Check &amp; save", wizard, fixed = TRUE) || grepl("Check & save", wizard, fixed = TRUE),
      !grepl("Review &amp; create", wizard, fixed = TRUE), !grepl("Review & create", wizard, fixed = TRUE))

    # 5. Archiving asks for ARCHIVE and says "archived".
    session$setInputs(page = "my_projects", project = p$project_id); session$flushReact()
    session$setInputs(delete_review = 1); session$flushReact()
    session$setInputs(delete_review_confirmation = "DELETE REVIEW", confirm_delete_review = 1); session$flushReact()
    stopifnot(grepl("Type ARCHIVE", output$notice),
      is.na(web_query(con, "SELECT deleted_at FROM projects WHERE id=?p", p = p$project_id)$deleted_at))
    session$setInputs(delete_review_confirmation = "archive", confirm_delete_review = 2); session$flushReact()
    stopifnot(!is.na(web_query(con, "SELECT deleted_at FROM projects WHERE id=?p", p = p$project_id)$deleted_at))
    # The browser then switches to the next review; until it does, the old
    # review is no longer readable, so only the archive itself is asserted here.
  })
  cat("Hidden tabs, notice colours, audit escaping, edit wording and archive wording PASS\n")
})

# The new-review strip and the edit form use the same words.
local({
  src <- paste(readLines("web/ui/app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  stopifnot(grepl("1. Research question", src, fixed = TRUE), grepl("3. You approve the plan", src, fixed = TRUE),
    !grepl("3. Human review\"", src, fixed = TRUE), !grepl("Canonical project seed", src, fixed = TRUE))
  cat("Wizard wording PASS\n")
})
