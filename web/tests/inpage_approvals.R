source("web/load.R"); source("web/ui/app.R"); source("web/ui/analysis.R")

# Where each approval is made.
local({
  stopifnot(
    identical(srma_approval_page(c("configuration_human_review", "b2_screening", "analysis_plan",
      "analysis_results", "manuscript_review", "final_qc")),
      c("Human Review Required", "Screening / Evidence", "Meta-analysis", "Meta-analysis", "Manuscript", "Final QC")),
    identical(srma_approval_name(c("analysis_plan", "b2_fulltext", "final_qc")),
      c("Analysis plan", "Studies: fulltext", "Final check")),
    identical(srma_approval_target(c("analysis_plan"))$page, "Meta-analysis"),
    identical(srma_approval_target(c("analysis_plan", "configuration_human_review"))$page, "Human Review Required"))
  cat("Approval routing PASS\n")
})

# The Analysis page lets the researcher approve or reject the saved plan in place.
local({
  gates <- data.frame(id = "g-plan", version_id = "v-plan", gate_type = "analysis_plan",
    status = "PENDING", stringsAsFactors = FALSE)
  calls <- list()
  fake_request <- function(action, args = list()) {
    calls[[length(calls) + 1L]] <<- list(action = action, args = args)
    switch(action,
      analysis_view = list(stage = "PLAN", current = TRUE, plan = list(role = "PRIMARY")),
      view = list(gates = gates, jobs = data.frame(id = character(), version_id = character(),
        operation = character(), state = character(), created_at = character())),
      decide_gate = { gates$status[gates$id == args$gate_id] <<- args$decision; TRUE },
      NULL)
  }
  server <- function(input, output, session) {
    notice <- shiny::reactiveVal(""); refresh <- shiny::reactiveVal(0L)
    safe <- function(expr) tryCatch(expr, error = function(e) { notice(conditionMessage(e)); NULL })
    output$notice_text <- shiny::renderText(notice())
    web_c1_server(input, output, session, fake_request, safe, notice, refresh)
  }
  shiny::testServer(server, {
    session$setInputs(project = "p", version = "v-plan", analysis_load = 1); session$flushReact()
    html <- output$analysis_plan_approval$html
    stopifnot(grepl("Approve this analysis plan", html), grepl("analysis_plan_approve", html), grepl("analysis_plan_reject", html))
    # A reason is required; nothing is recorded without it.
    session$setInputs(analysis_plan_reason = "  ", analysis_plan_approve = 1); session$flushReact()
    stopifnot(!any(vapply(calls, function(x) identical(x$action, "decide_gate"), logical(1))),
      grepl("Enter a reason", output$notice_text))
    session$setInputs(analysis_plan_reason = "Matches the registered protocol", analysis_plan_approve = 2); session$flushReact()
    decided <- Filter(function(x) identical(x$action, "decide_gate"), calls)
    stopifnot(length(decided) == 1L, identical(decided[[1]]$args$gate_id, "g-plan"),
      identical(decided[[1]]$args$decision, "APPROVED"),
      identical(decided[[1]]$args$rationale, "Matches the registered protocol"),
      grepl("You can now run the analysis", output$notice_text),
      grepl("This plan is approved", output$analysis_plan_approval$html))
  })
  cat("In-page analysis plan approval PASS\n")
})

# Human Decisions lists other approvals with a link to their page, and the
# dashboard sends the researcher straight to that page.
local({
  source("web/tests/fixture.R")
  s <- web_settings(data_root = tempfile("approve-ui-")); con <- web_db(s); web_migrate(con, s); web_local_identity(con)
  DBI::dbExecute(con, "INSERT INTO external_identities VALUES('local-test','approve-test','local-researcher')")
  Sys.setenv(SRMA_WEB_TEST_IDP = "1"); provider <- web_test_provider("approve-test")
  login_token <- web_sign_in(con, provider$provider, provider$credential)
  p <- web_import_project(con, s, "local-researcher", "local-workspace", web_fixture(tempfile("approve-")))
  web_exec(con, paste0("INSERT INTO gates(id,project_id,workspace_id,version_id,gate_type,required_operation,status,created_at) ",
    "VALUES('g-test',?p,'local-workspace',?v,'analysis_plan','run_meta_analysis','PENDING',?t)"),
    p = p$project_id, v = p$version_id, t = web_now())
  shiny::testServer(web_app(s), {
    session$setInputs(credential = login_token, login = 1); session$flushReact()
    session$setInputs(csrf = csrf, project = p$project_id, version = p$version_id, page = "my_projects"); session$flushReact()
    cards <- output$dashboard_cards$html
    stopifnot(grepl("Approval needed", cards), grepl("Go to analysis", cards))
    session$setInputs(dashboard_continue = 1); session$flushReact()
    stopifnot(identical(nav_section(), "analysis"))
    human <- output$human_decisions_ui$html
    stopifnot(grepl("Other approvals", human), grepl("Analysis plan", human),
      grepl("open_approval_page", human), grepl("Meta-analysis", human, fixed = TRUE),
      !grepl("dedicated workflow screens", human))
    session$setInputs(open_approval_page = "Meta-analysis"); session$flushReact()
    stopifnot(identical(nav_section(), "analysis"))
    session$setInputs(open_approval_page = "not-a-page"); session$flushReact()
    stopifnot(identical(nav_section(), "analysis"))
  })
  cat("Human Decisions links and dashboard routing PASS\n")
})
