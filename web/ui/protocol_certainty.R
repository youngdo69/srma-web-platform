# Analysis > Protocol & Certainty: record a protocol amendment (statistical-
# methods and certainty plans) and the GRADE certainty of each approved
# analysis. Both are immutable Human approvals used by Methods, Final QC and R/40.
web_pc_ui <- function() shiny::tabPanel("Protocol & Certainty",
  shiny::tags$div(style = "max-width:1100px;",
    shiny::h3("Protocol and certainty of evidence"),
    shiny::p("Use the version with approved study data. Each approval is saved permanently and reported in the manuscript."),
    shiny::actionButton("pc_load", "Load for selected version", class = "btn-link btn-sm"),
    shiny::uiOutput("pc_protocol_ui"),
    shiny::uiOutput("pc_grade_ui")))

web_pc_server <- function(input, output, session, request, safe, notice, refresh) {
  view <- shiny::reactiveVal(NULL)
  load <- function() view(safe(request("protocol_view", list(project_id = input$project, version_id = input$version))))
  shiny::observeEvent(input$pc_load, load())
  shiny::observeEvent(list(input$project, input$version), view(NULL))
  shiny::observeEvent(input$page, if (identical(input$page, "Protocol & Certainty")) load())
  domain_label <- c(risk_of_bias = "Risk of bias", inconsistency = "Inconsistency", indirectness = "Indirectness",
    imprecision = "Imprecision", publication_bias = "Publication bias")
  output$pc_protocol_ui <- shiny::renderUI({
    v <- view(); if (is.null(v)) return(shiny::p("Select a version with approved study data, then Load."))
    if (identical(v$origin, "CONFIGURATION"))
      return(shiny::div(class = "alert alert-success", "The approved review plan already contains the protocol."))
    approved <- if (identical(v$origin, "AMENDMENT")) {
      a <- v$amendment
      shiny::div(class = "alert alert-success", shiny::strong("Protocol amendment approved"),
        shiny::p(paste0(if (isTRUE(a$retrospective)) "Documented retrospectively. " else "", "Approved ",
          substr(a$approved_at, 1, 10), ". Reason: ", a$reason)))
    }
    form <- shiny::div(style = "border:1px solid #e2e8f0;border-radius:8px;padding:14px;margin:12px 0;",
      shiny::h4("1. Protocol amendment"),
      shiny::p("This review has no approved protocol for its statistical methods and certainty assessment. Record it here; it is reported with its date and reason."),
      shiny::textAreaInput("pc_summary", "Protocol summary (objective, PICO, synthesis approach)", rows = 3, width = "100%"),
      shiny::selectInput("pc_effect_direction", "Effect direction",
        c("Intervention versus comparator" = "INTERVENTION_VS_COMPARATOR",
          "One group, no comparison (e.g. prevalence, mean, incidence rate, correlation)" = "SINGLE_GROUP"),
        selected = if (length(v$analyses) && all(vapply(v$analyses, function(r)
          as.character(r$effect_measure) %in% c("PROP", "MEAN", "IR", "COR"), logical(1)))) "SINGLE_GROUP" else "INTERVENTION_VS_COMPARATOR",
        width = "100%"),
      shiny::conditionalPanel("input.pc_effect_direction != 'SINGLE_GROUP'",
        shiny::textInput("pc_reference_group", "Reference (comparator) group", width = "100%")),
      shiny::selectInput("pc_missing_data", "Missing data in pooled analyses",
        c("Use the verified, estimable inputs of each approved analysis set" = "AVAILABLE_VERIFIED_INPUTS"), width = "100%"),
      shiny::numericInput("pc_alpha", "Two-sided significance level", value = 0.05, min = 0.001, max = 0.2, step = 0.01),
      shiny::textAreaInput("pc_mixed_relationship", "How outcomes were allocated to pooled versus narrative synthesis", rows = 2, width = "100%"),
      shiny::textAreaInput("pc_narrative_method", "Method for outcomes not pooled (narrative synthesis)", rows = 2, width = "100%"),
      shiny::textAreaInput("pc_narrative_rationale", "Why some outcomes are not pooled", rows = 2, width = "100%"),
      shiny::textAreaInput("pc_certainty_plan", "Certainty-of-evidence plan (GRADE)", rows = 2, width = "100%"),
      shiny::checkboxInput("pc_retrospective", "This protocol is written retrospectively (after the analyses)", FALSE),
      shiny::textAreaInput("pc_reason", "Reason for the amendment", rows = 2, width = "100%"),
      shiny::actionButton("pc_amend", "Approve protocol amendment", class = "btn-primary"))
    if (is.null(approved)) form else shiny::tagList(approved,
      shiny::tags$details(shiny::tags$summary("Record a new amendment (replaces the current one)"), form))
  })
  shiny::observeEvent(input$pc_amend, {
    vals <- list(summary = input$pc_summary, effect_direction = input$pc_effect_direction,
      reference_group = input$pc_reference_group, missing_data = input$pc_missing_data,
      alpha = as.character(input$pc_alpha), mixed_relationship = input$pc_mixed_relationship,
      narrative_method = input$pc_narrative_method,
      narrative_rationale = input$pc_narrative_rationale, certainty_plan = input$pc_certainty_plan,
      retrospective = if (isTRUE(input$pc_retrospective)) "TRUE" else "FALSE", reason = input$pc_reason)
    r <- safe(request("protocol_amend", list(project_id = input$project, version_id = input$version, values = vals)))
    if (!is.null(r)) { notice("Protocol amendment approved and recorded."); load() }
  })
  output$pc_grade_ui <- shiny::renderUI({
    v <- view(); if (is.null(v) || !length(v$analyses)) return(NULL)
    prior <- if (is.list(v$certainty)) stats::setNames(v$certainty$entries,
      vapply(v$certainty$entries, function(e) as.character(e$analysis_version), character(1))) else list()
    cards <- lapply(seq_along(v$analyses), function(i) {
      a <- v$analyses[[i]]; p <- prior[[a$analysis_version]]
      est <- if (identical(as.character(a$effect_measure), "PROP"))
        sprintf("pooled proportion %.1f%% (95%% CI %.1f-%.1f%%), I2 %.0f%%, %s studies",
          100 * as.numeric(a$pooled_effect), 100 * as.numeric(a$lower_ci), 100 * as.numeric(a$upper_ci),
          as.numeric(a$i2), a$studies)
      else if (as.character(a$effect_measure) %in% c("MEAN", "IR"))
        sprintf("pooled %s %.2f (95%% CI %.2f-%.2f)%s, I2 %.0f%%, %s studies",
          if (identical(as.character(a$effect_measure), "MEAN")) "mean" else "incidence rate",
          as.numeric(a$pooled_effect), as.numeric(a$lower_ci), as.numeric(a$upper_ci),
          { u <- as.character(a$effect_unit %||% ""); if (length(u) == 1L && !is.na(u) && nzchar(u)) paste0(" ", u) else "" },
          as.numeric(a$i2), a$studies)
      else if (identical(as.character(a$effect_measure), "COR"))
        sprintf("pooled r %.2f (95%% CI %.2f to %.2f), I2 %.0f%%, %s studies",
          as.numeric(a$pooled_effect), as.numeric(a$lower_ci), as.numeric(a$upper_ci),
          as.numeric(a$i2), a$studies)
      else sprintf("%s %.2f (95%% CI %.2f-%.2f), I2 %.0f%%, %s studies", a$effect_measure,
        as.numeric(a$pooled_effect), as.numeric(a$lower_ci), as.numeric(a$upper_ci), as.numeric(a$i2), a$studies)
      shiny::div(style = "border:1px solid #e2e8f0;border-radius:7px;padding:10px;margin:8px 0;",
        shiny::strong(paste0(a$outcome, " (", a$role, ")")), shiny::tags$small(paste0(" - ", est, "; start: ", a$start)),
        if (!is.null(p)) shiny::tags$small(style = "display:block;color:#166534;", paste("Approved certainty:", p$certainty)),
        lapply(names(domain_label), function(k) shiny::fluidRow(
          shiny::column(3, shiny::selectInput(paste0("pc_g_", i, "_", k), domain_label[[k]],
            c("No downgrade" = "0", "Downgrade 1" = "1", "Downgrade 2" = "2"),
            selected = as.character(p$domains[[k]]$downgrade %||b2% "0"))),
          shiny::column(9, shiny::textInput(paste0("pc_r_", i, "_", k), "Reason",
            value = as.character(p$domains[[k]]$reason %||b2% ""), width = "100%")))))
    })
    shiny::div(style = "border:1px solid #e2e8f0;border-radius:8px;padding:14px;margin:12px 0;",
      shiny::h4("2. Certainty of evidence (GRADE)"),
      shiny::p("Start: High for randomized trials and for pooled one-group estimates (prevalence, mean, incidence rate, correlation), Low for other observational evidence. The certainty is calculated from the downgrades; give a reason for each downgrade."),
      cards,
      shiny::textAreaInput("pc_grade_rationale", "Assessment note (who assessed, sources used)", rows = 2, width = "100%"),
      shiny::actionButton("pc_grade_save", "Approve certainty assessment", class = "btn-primary"))
  })
  shiny::observeEvent(input$pc_grade_save, {
    v <- view(); shiny::req(v, length(v$analyses))
    entries <- lapply(seq_along(v$analyses), function(i) {
      a <- v$analyses[[i]]
      list(analysis_version = a$analysis_version, domains = stats::setNames(lapply(names(domain_label), function(k)
        list(downgrade = as.integer(input[[paste0("pc_g_", i, "_", k)]] %||b2% "0"),
          reason = as.character(input[[paste0("pc_r_", i, "_", k)]] %||b2% ""))), names(domain_label)))
    })
    r <- safe(request("certainty_save", list(project_id = input$project, version_id = input$version,
      entries_json = as.character(jsonlite::toJSON(entries, auto_unbox = TRUE)), rationale = input$pc_grade_rationale)))
    if (!is.null(r)) { notice("Certainty assessment approved and recorded."); load() }
  })
}
