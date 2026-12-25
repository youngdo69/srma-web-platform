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
          "No comparison group (e.g. prevalence, mean, incidence rate, correlation, diagnostic accuracy)" = "SINGLE_GROUP"),
        selected = if (length(v$analyses) && all(vapply(v$analyses, function(r)
          as.character(r$effect_measure) %in% c("PROP", "MEAN", "IR", "COR", "DTA", "SENS", "SPEC"), logical(1)))) "SINGLE_GROUP" else "INTERVENTION_VS_COMPARATOR",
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
      vapply(v$certainty$entries, web_grade_key, character(1))) else list()
    cards <- lapply(seq_along(v$analyses), function(i) {
      a <- v$analyses[[i]]; p <- prior[[web_grade_key(a)]]
      dta <- nzchar(as.character(a$component %||b2% ""))
      est <- if (dta)
        sprintf("pooled %s %.1f%% (95%% CI %.1f-%.1f%%), 95%% prediction interval %.1f-%.1f%%, tau\u00b2 %.2f (logit scale), %s studies",
          a$component, 100 * as.numeric(a$pooled_effect), 100 * as.numeric(a$lower_ci), 100 * as.numeric(a$upper_ci),
          100 * as.numeric(a$prediction_lower), 100 * as.numeric(a$prediction_upper), as.numeric(a$tau2), a$studies)
      else if (identical(as.character(a$effect_measure), "PROP"))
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
        shiny::strong(paste0(a$outcome, if (dta) paste0(" \u2014 ", srma_pc_component_label(a$component)) else "",
          " (", a$role, ")")), shiny::tags$small(paste0(" - ", est, "; start: ", a$start)),
        if (!is.null(p)) shiny::tags$small(style = "display:block;color:#166534;", paste("Approved certainty:", p$certainty)),
        if (dta) shiny::tags$small(style = "display:block;color:#475569;",
          "For diagnostic accuracy: judge indirectness from the QUADAS-2 applicability concerns, and inconsistency from the prediction interval and tau\u00b2 (not I\u00b2)."),
        if (dta && identical(a$component, "sensitivity")) srma_pc_dta_sof(a, p, i),
        if (length(unlist(a$km_studies))) shiny::tags$small(class = "srma-km-grade", style = "display:block;color:#475569;",
          paste0("Hazard ratio rebuilt from a published Kaplan-Meier curve: ", paste(unlist(a$km_studies), collapse = ", "),
            ". Consider this in the risk-of-bias and imprecision judgements.")),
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
      if (isTRUE(v$prognostic))
        shiny::p("This is a prognostic factor review: the association of the prognostic factor with each outcome starts High, also from cohort studies (GRADE for prognostic factors)."),
      if (any(vapply(v$analyses, function(a) nzchar(as.character(a$component %||b2% "")), logical(1))))
        shiny::p("Diagnostic accuracy is rated twice, for sensitivity and for specificity. Accuracy studies that enrol one group of people suspected of the condition start High; case-control (two-gate) designs start Low."),
      cards,
      shiny::textAreaInput("pc_grade_rationale", "Assessment note (who assessed, sources used)", rows = 2, width = "100%"),
      shiny::actionButton("pc_grade_save", "Approve certainty assessment", class = "btn-primary"))
  })
  shiny::observeEvent(input$pc_grade_save, {
    v <- view(); shiny::req(v, length(v$analyses))
    entries <- lapply(seq_along(v$analyses), function(i) {
      a <- v$analyses[[i]]
      dta <- nzchar(as.character(a$component %||b2% ""))
      # The summary-of-findings prevalence is entered once per analysis (on
      # its sensitivity card) and applies to both ratings.
      sof <- if (dta) {
        j <- which(vapply(v$analyses, function(b) identical(b$analysis_version, a$analysis_version) &&
          identical(as.character(b$component %||b2% ""), "sensitivity"), logical(1)))
        z <- if (length(j)) input[[paste0("pc_prev_", j[[1L]])]] else NULL
        med <- as.numeric(a$prevalence$median %||b2% NA)
        # The box shows the median rounded to 0.1%; unchanged, the exact median is used.
        if (is.null(z) || is.na(z) || (is.finite(med) && abs(as.numeric(z) - round(100 * med, 1)) < 1e-9)) NULL
        else as.numeric(z) / 100
      }
      c(list(analysis_version = a$analysis_version), if (dta) list(component = a$component),
        if (!is.null(sof)) list(sof_prevalence = sof),
        list(domains = stats::setNames(lapply(names(domain_label), function(k)
        list(downgrade = as.integer(input[[paste0("pc_g_", i, "_", k)]] %||b2% "0"),
          reason = as.character(input[[paste0("pc_r_", i, "_", k)]] %||b2% ""))), names(domain_label))))
    })
    r <- safe(request("certainty_save", list(project_id = input$project, version_id = input$version,
      entries_json = as.character(jsonlite::toJSON(entries, auto_unbox = TRUE)), rationale = input$pc_grade_rationale)))
    if (!is.null(r)) { notice("Certainty assessment approved and recorded."); load() }
  })
}

srma_pc_component_label <- function(k) c(sensitivity = "sensitivity", specificity = "specificity")[[k]]

# Summary of findings for a diagnostic accuracy analysis (Cochrane DTA
# layout): per 1,000 people tested at the median prevalence of the included
# studies, and at the lowest and highest. The researcher may set another
# prevalence; it is saved with the certainty assessment.
srma_pc_dta_sof <- function(a, p, i) {
  prev <- a$prevalence
  if (!is.list(prev) || !is.finite(as.numeric(prev$median %||b2% NA))) return(NULL)
  chosen <- suppressWarnings(as.numeric(p$sof_prevalence %||b2% NA))
  if (!is.finite(chosen)) chosen <- as.numeric(prev$median)
  pct <- function(x) sprintf("%.1f%%", 100 * x)
  cell <- function(t, r) paste0(t$per_1000[[r]], " (", t$lower[[r]], " to ", t$upper[[r]], ")")
  at <- list(chosen, as.numeric(prev$min), as.numeric(prev$max))
  tabs <- lapply(at, function(z) web_dta_sof(a$joint, z))
  head <- c("Result", paste0("Per 1,000 tested, prevalence ", pct(chosen)),
    paste0("Lowest prevalence ", pct(at[[2]])), paste0("Highest prevalence ", pct(at[[3]])))
  rows <- lapply(seq_len(4), function(r) shiny::tags$tr(shiny::tags$td(tabs[[1]]$result[[r]]),
    lapply(tabs, function(t) shiny::tags$td(cell(t, r)))))
  shiny::div(style = "margin:8px 0;",
    shiny::strong("Summary of findings"),
    shiny::tags$table(class = "table table-sm", style = "margin:4px 0;",
      shiny::tags$thead(shiny::tags$tr(lapply(head, shiny::tags$th))), shiny::tags$tbody(rows)),
    shiny::numericInput(paste0("pc_prev_", i), "Prevalence for the summary of findings (%)",
      value = round(100 * chosen, 1), min = 0.1, max = 99.9, step = 0.1),
    shiny::tags$small(style = "display:block;color:#475569;",
      paste0("Default: the median prevalence of the included studies (", pct(as.numeric(prev$median)),
        "). True positives and false negatives take the certainty of sensitivity; true negatives and false positives that of specificity.")))
}
