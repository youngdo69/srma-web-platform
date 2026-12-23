source("web/load.R"); source("web/ui/app.R")

harness <- function(server_fn, fake_request) function(input, output, session) {
  notice <- shiny::reactiveVal(""); refresh <- shiny::reactiveVal(0L)
  safe <- function(expr) tryCatch(expr, error = function(e) { notice(conditionMessage(e)); NULL })
  output$notice_text <- shiny::renderText(notice())
  server_fn(input, output, session, fake_request, safe, notice, refresh)
}
empty_jobs <- data.frame(id = character(), version_id = character(), operation = character(),
  state = character(), created_at = character())

# #8 Analysis: loads by itself when the page opens and names the current step.
local({
  stage <- "PLAN"; gate_status <- "PENDING"; calls <- character()
  fake <- function(action, args = list()) {
    calls <<- c(calls, action)
    switch(action,
      analysis_catalog = if (identical(args$version_id, "ev")) list(groups = data.frame(analysis_group = "g1"),
        parents = data.frame(version_id = character(), label = character()), rows = data.frame(), group_rows = list()) else stop("not study data"),
      analysis_view = if (identical(args$version_id, "an")) list(stage = stage, current = TRUE, plan = list(role = "PRIMARY"),
        result = list(summary = list(), warnings = list())) else stop("not an analysis"),
      view = list(gates = data.frame(id = "g", version_id = "an", gate_type = "analysis_plan", status = gate_status,
        stringsAsFactors = FALSE), jobs = empty_jobs),
      NULL)
  }
  shiny::testServer(harness(web_c1_server, fake), {
    session$setInputs(project = "p", version = "ev", page = "Search / Study Import"); session$flushReact()
    stopifnot(!"analysis_catalog" %in% calls)  # nothing loads on other pages
    session$setInputs(page = "Meta-analysis"); session$flushReact()
    stopifnot("analysis_catalog" %in% calls, !grepl("not study data|not an analysis", output$notice_text))
    stopifnot(grepl("Step 1 of 5", output$analysis_stepper$html))
    session$setInputs(version = "an"); session$flushReact()
    stopifnot(grepl("Step 3 of 5: Approve the plan", output$analysis_stepper$html),
      !grepl("not study data|not an analysis", output$notice_text))
    gate_status <<- "APPROVED"; session$setInputs(analysis_load = 1); session$flushReact()
    stopifnot(grepl("Step 4 of 5: Run the analysis", output$analysis_stepper$html))
    stage <<- "RESULT"; session$setInputs(analysis_load = 2); session$flushReact()
    stopifnot(grepl("Step 5 of 5", output$analysis_stepper$html))
    stage <<- "APPROVED"; session$setInputs(analysis_load = 3); session$flushReact()
    stopifnot(grepl("Results approved", output$analysis_stepper$html), grepl("done", output$analysis_stepper$html))
  })
  ui <- as.character(web_c1_ui())
  for (title in c("Choose the study data", "Set up the analysis plan", "Approve the plan", "Run the analysis", "Review and approve the results"))
    stopifnot(grepl(title, ui, fixed = TRUE))
  for (id in c("analysis_catalog", "analysis_load", "analysis_save", "analysis_run", "analysis_accept", "analysis_approve",
    "analysis_plan_approval", "analysis_role", "analysis_rows"))
    stopifnot(grepl(paste0("id=\"", id, "\""), ui, fixed = TRUE))
  stopifnot(grepl("value=\"PRIMARY\"", ui, fixed = TRUE))
  cat("Step-based Analysis page with automatic loading PASS\n")
})

# A saved DTA plan or result describes the DTA methods, not the pairwise ones,
# also when no study-data list is loaded.
local({
  fake <- function(action, args = list()) switch(action,
    analysis_catalog = stop("not study data"),
    analysis_view = list(stage = "RESULT", current = TRUE, plan = list(role = "PRIMARY", effect_measure = "DTA"),
      result = list(summary = list(), warnings = list())),
    view = list(gates = data.frame(id = character(), version_id = character(), gate_type = character(),
      status = character()), jobs = empty_jobs),
    NULL)
  shiny::testServer(harness(web_c1_server, fake), {
    session$setInputs(project = "p", version = "an", page = "Meta-analysis"); session$flushReact()
    m <- output$analysis_methods
    stopifnot(grepl("binomial GLMM", m, fixed = TRUE), !grepl("Knapp-Hartung", m, fixed = TRUE))
  })
})

# #8/#7 Final QC: three steps; administrator tools in English and folded away.
local({
  ui <- as.character(srma_qc_simple_ui())
  stopifnot(grepl("Final check", ui), grepl("Check the manuscript", ui), grepl("Review and approve", ui),
    grepl("Download your files", ui), grepl("Administrator tools", ui, fixed = TRUE),
    !grepl("운영자", ui), !grepl("Scientific Publication QC", ui, fixed = TRUE))
  for (id in c("srma_qc_autolink_ui", "srma_qc_confirmation_ui", "srma_qc_downloads", "srma_qc_run", "qc_approve"))
    stopifnot(grepl(paste0("id=\"", id, "\""), ui, fixed = TRUE))
  cat("Final check page structure PASS\n")
})

# #7 Service Status: one plain line for researchers; details folded for administrators.
local({
  status <- list(mode = "development", database = "SQLite", database_ready = TRUE, organization_sign_in = "Local",
    persistent_storage = "local", schema = "current", canonical_runtime_acceptance = "PENDING", postgresql_acceptance = "PENDING")
  fake <- function(action, args = list()) if (identical(action, "service_status")) status else NULL
  shiny::testServer(harness(web_c6_server, fake), {
    session$setInputs(project = "p"); session$flushReact()
    html <- output$service_status_cards$html
    stopifnot(grepl("local copy for your own use", html), grepl("<details", html), grepl("Administrator information", html),
      !grepl("operator", html))
  })
  status$mode <- "beta"; status$organization_sign_in <- "Not configured"
  shiny::testServer(harness(web_c6_server, fake), {
    session$setInputs(project = "p"); session$flushReact()
    stopifnot(grepl("Ask your administrator", output$service_status_cards$html))
  })
  cat("Service Status summary PASS\n")
})

# #7 Downloads: researchers see one plain sentence; setup checks folded away.
local({
  fake <- function(action, args = list()) switch(action,
    release_qc_list = data.frame(id = "q1", created_at = "2026-11-30"),
    release_package_list = data.frame(id = character(), current = logical(), package_checksum = character(), created_at = character()),
    release_catalog = list(current = TRUE, release_eligible = FALSE, entries = list(),
      external = list(POSTGRESQL = "PENDING", CANONICAL_RUNTIME = "PENDING", AI = "PENDING")),
    NULL)
  shiny::testServer(harness(web_c4_server, fake), {
    session$setInputs(project = "p"); session$flushReact()
    session$setInputs(release_qc = "q1"); session$flushReact()
    step <- output$release_next_step$html
    stopifnot(grepl("Ask your administrator", step), grepl("<details", step), grepl("Administrator information", step),
      grepl("Analysis environment", step), grepl("only for workflows that use it", step))
    stopifnot(grepl("service setup is not finished", output$release_status), !grepl("operating-environment", output$release_status))
  })
  cat("Download Center administrator details PASS\n")
})
