web_c6_ui <- function() shiny::tabPanel("Service Status",
  shiny::h3("Service Status"),
  shiny::p("Whether the service is ready to use. Technical details are for your administrator."),
  shiny::uiOutput("service_status_cards"))

web_c6_server <- function(input, output, session, request, safe, notice, refresh) {
  status <- shiny::reactive({ shiny::req(input$project); refresh(); safe(request("service_status", list(project_id = input$project))) })
  output$service_status_cards <- shiny::renderUI({
    x <- status(); shiny::req(x)
    badge <- function(ok, good, bad) shiny::span(class = if (ok) "badge bg-success" else "badge bg-warning text-dark", if (ok) good else bad)
    ready <- isTRUE(x$database_ready) && identical(x$organization_sign_in, "Configured")
    summary <- if (identical(x$mode, "development")) {
      shiny::div(class = "srma-inline-status ok", "This is a local copy for your own use. You can work on your reviews.")
    } else if (ready) {
      shiny::div(class = "srma-inline-status ok", "The service is ready.")
    } else {
      shiny::div(class = "srma-inline-status", "Some service setup is not finished. Ask your administrator.")
    }
    shiny::tagList(summary, srma_details(label = "Administrator information",
      shiny::p(shiny::strong("Environment: "), toupper(x$mode)),
      shiny::p(shiny::strong("Operational database: "), x$database, " ", badge(x$database_ready, "ready", "administrator action required")),
      shiny::p(shiny::strong("Organization sign-in: "), x$organization_sign_in, " ", badge(x$organization_sign_in == "Configured", "ready", "administrator action required")),
      shiny::p(shiny::strong("Persistent storage: "), x$persistent_storage),
      shiny::p(shiny::strong("Database schema: "), x$schema),
      shiny::p(shiny::strong("Analysis environment acceptance: "), x$canonical_runtime_acceptance),
      shiny::p(shiny::strong("PostgreSQL acceptance: "), x$postgresql_acceptance),
      if (x$mode == "production" && isTRUE(x$production_enabled)) shiny::div(class="alert alert-success", "Production service prerequisites are accepted for this exact Web code and dependency lock. Each review still needs its own current Final QC before final package release.")
      else if (x$mode == "production") shiny::div(class="alert alert-warning", "Production startup is blocked until the administrator completes the required database and analysis-environment acceptance.")
      else if (x$mode == "development") shiny::div(class="alert alert-secondary", "Development mode is for local use only.")
      else shiny::div(class="alert alert-info", "The beta service is configured for organization access. Each review still needs its own final check before release.")))
  })
}
