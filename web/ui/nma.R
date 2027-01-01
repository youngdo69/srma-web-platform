# Network meta-analysis page: six plain-language steps. Every decision is
# the researcher's; the service checks and records it, and the scientific
# engine (R/27N) does all the statistics. Nothing here computes a result.

web_nma_page <- "Network Meta-analysis"

web_nma_ui <- function() shiny::tabPanel(web_nma_page,
  shiny::uiOutput("nma_stepper"),
  shiny::div(style = "display:none", shiny::textOutput("nma_mode")),
  shiny::p(class = "srma-step-hint", "Use this page when the studies compare three or more treatments.",
    "A network meta-analysis compares them all at once, including pairs never tested head to head",
    "(indirect evidence: a comparison through a shared third treatment)."),
  shiny::uiOutput("nma_followups"),
  shiny::conditionalPanel("output.nma_mode == 'setup'",
  srma_step(1, "Choose the treatments",
    hint = "Pick the study data, then name the two arms of each row. The names suggested come from the study details; check each one.",
    shiny::selectInput("nma_group", "Result group", character()),
    shiny::selectInput("nma_rows", "Data rows to include", character(), multiple = TRUE),
    shiny::uiOutput("nma_arm_names"),
    shiny::actionButton("nma_names_done", "Next: group into treatments"),
    shiny::uiOutput("nma_dictionary"),
    shiny::uiOutput("nma_data_problems"),
    shiny::actionButton("nma_check", "Check the network", class = "btn-primary")),
  srma_step(2, "Check the network",
    hint = "The network shows which treatments were compared in trials. Lines are direct comparisons; thicker lines have more studies.",
    shiny::uiOutput("nma_network_status"),
    shiny::plotOutput("nma_network_plot", height = "420px"),
    shiny::tableOutput("nma_edges")),
  srma_step(3, "Check that the studies are similar enough",
    hint = "Indirect comparisons are fair only if the studies are alike in things that change the effect (for example population, dose, follow-up).",
    shiny::tableOutput("nma_similarity"),
    shiny::radioButtons("nma_transitivity", "Are the studies similar enough to compare through shared treatments?",
      c("Yes, similar enough" = "SIMILAR", "Some concerns; read indirect results with caution" = "SOME_CONCERNS"), selected = character()),
    shiny::textAreaInput("nma_transitivity_note", "What you checked", rows = 2),
    shiny::selectInput("nma_reference", "Reference treatment (usually placebo or standard care)", character()),
    shiny::radioButtons("nma_small_values", "For this outcome, lower values are",
      c("Better (for example deaths or side effects)" = "GOOD", "Worse (for example response or remission)" = "BAD"), selected = character()),
    srma_details(
      shiny::selectInput("nma_method", "Between-study variance (tau²)",
        c("Restricted maximum likelihood (REML, standard)" = "REML", "DerSimonian-Laird (DL)" = "DL", "Maximum likelihood (ML)" = "ML")),
      shiny::textInput("nma_method_reason", "Reason for not using the standard method"),
      shiny::numericInput("nma_ci_level", "Confidence level of reported intervals (only for rows that give a reported effect)", 0.95, 0.5, 0.999, 0.01),
      shiny::p("Model: random effects, all treatments estimated together (frequentist network meta-analysis). Results use 95% confidence intervals. For counts with zero events, 0.5 is added to each cell of that study."),
      label = "Statistical methods"),
    shiny::textAreaInput("nma_exclusion_reason", "Reason for leaving out the unselected rows (if any)", rows = 2),
    shiny::textAreaInput("nma_rationale", "Reason for this analysis (for example the protocol section)", rows = 2),
    shiny::textInput("nma_time_window", "Time window, only if the studies report different time points (for example 6 to 8 weeks)"),
    shiny::actionButton("nma_save", "Save plan", class = "btn-primary"))),
  shiny::conditionalPanel("output.nma_mode == 'PLAN'",
  srma_step(4, "Run the analysis",
    hint = "Approve the saved plan, then run it. Large networks can take a few minutes.",
    shiny::uiOutput("nma_plan_summary"), shiny::uiOutput("nma_plan_approval"),
    shiny::actionButton("nma_run", "Run network meta-analysis", class = "btn-primary"),
    shiny::uiOutput("nma_job_status"),
    shiny::actionButton("nma_accept", "Save result"))),
  shiny::conditionalPanel("output.nma_mode == 'RESULT' || output.nma_mode == 'APPROVED'",
  srma_step(5, "Read the results",
    shiny::uiOutput("nma_warnings"),
    shiny::h5("Estimates against the reference treatment"), shiny::tableOutput("nma_estimates"),
    shiny::uiOutput("nma_forest"),
    shiny::h5("All pairs (league table)"),
    shiny::p(class = "srma-step-hint", "Below the diagonal: the column treatment compared with the row treatment, using all evidence (network estimate, 95% CI).",
      "Above the diagonal: the row treatment compared with the column treatment, from head-to-head studies only (blank if there are none)."),
    shiny::tableOutput("nma_league"),
    shiny::h5("Do direct and indirect evidence agree?"),
    shiny::p(class = "srma-step-hint", "Inconsistency means direct and indirect results disagree."),
    shiny::uiOutput("nma_consistency"), shiny::tableOutput("nma_direct_indirect"),
    shiny::h5("Ranking"),
    shiny::p(class = "srma-step-hint", "Rankings are uncertain; read them with the estimates and their confidence intervals.",
      "The P-score is a summary of how often a treatment ranks better than the others; it is not the probability of being best."),
    shiny::tableOutput("nma_ranking"),
    shiny::selectInput("nma_artifact", "Result file (table or figure)", character()), shiny::downloadButton("nma_download", "Download"),
    shiny::conditionalPanel("output.nma_mode == 'RESULT'",
    shiny::h5("How sure are you about each comparison?"),
    shiny::p(class = "srma-step-hint", "Rate the certainty of evidence for each comparison with the reference treatment (for example with GRADE:",
      "risk of bias, inconsistency, indirectness, imprecision and publication bias). Give a reason for any rating below High.",
      "These ratings appear in the report."),
    shiny::uiOutput("nma_certainty"),
    shiny::checkboxInput("nma_result_confirm", "I checked the network, the warnings, the estimates and the consistency results", FALSE),
    shiny::textAreaInput("nma_result_reason", "Reason", rows = 2),
    shiny::actionButton("nma_approve", "Approve results", class = "btn-primary"),
    shiny::uiOutput("nma_approve_msg")))),
  shiny::conditionalPanel("output.nma_mode == 'APPROVED'",
  srma_step(6, "Prepare the report",
    hint = paste("Writes the Methods and Results text, the tables, the figures and a reporting checklist as a Word file,",
      "with a spreadsheet supplement. Every number in the text is checked against the approved results."),
    shiny::actionButton("nma_report_build", "Prepare the report", class = "btn-primary"),
    shiny::uiOutput("nma_report_status"),
    shiny::uiOutput("nma_report_checks"),
    shiny::selectInput("nma_report_file", "Report file", character()), shiny::downloadButton("nma_report_download", "Download"))))

web_nma_ui_ratings <- c("High", "Moderate", "Low", "Very low")

# Records (list of named lists, as saved) -> data frame for display.
web_nma_ui_frame <- function(x) {
  if (is.null(x) || !length(x)) return(NULL)
  if (is.data.frame(x)) return(x)
  cols <- unique(unlist(lapply(x, names)))
  as.data.frame(stats::setNames(lapply(cols, function(k) vapply(x, function(r) {
    v <- r[[k]]; if (is.null(v) || !length(v)) NA_character_ else as.character(v[[1L]]) }, character(1))), cols),
    stringsAsFactors = FALSE, check.names = FALSE)
}
web_nma_ui_ci <- function(e, l, u) {
  f <- function(z) formatC(suppressWarnings(as.numeric(z)), digits = 2, format = "f")
  ifelse(is.na(suppressWarnings(as.numeric(e))), "", paste0(f(e), " (", f(l), " to ", f(u), ")"))
}

# Network picture from the check: treatments on a circle, one line per direct comparison.
web_nma_ui_plot <- function(net) {
  t <- net$treatments; k <- length(t)
  a <- 2 * pi * (seq_len(k) - 1) / k + pi / 2
  xy <- cbind(cos(a), sin(a)); rownames(xy) <- t
  old <- graphics::par(mar = c(1, 1, 1, 1)); on.exit(graphics::par(old))
  graphics::plot(NA, xlim = c(-1.6, 1.6), ylim = c(-1.3, 1.3), asp = 1, axes = FALSE, xlab = "", ylab = "")
  e <- net$edges; w <- if (nrow(e)) 1 + 5 * e$studies / max(e$studies) else numeric()
  for (i in seq_len(nrow(e))) {
    p <- xy[c(e$treatment_1[i], e$treatment_2[i]), ]
    graphics::segments(p[1, 1], p[1, 2], p[2, 1], p[2, 2], lwd = w[i], col = "#5b7fa6")
    graphics::points(mean(p[, 1]), mean(p[, 2]), pch = 21, cex = 3.2, bg = "#ffffff", col = "#5b7fa6")
    graphics::text(mean(p[, 1]), mean(p[, 2]), e$studies[i], cex = 1.1, font = 2, col = "#1f3b57")
  }
  graphics::points(xy, pch = 21, cex = 3, bg = "#1f3b57", col = "#1f3b57")
  side <- ifelse(xy[, 2] > .35, 3, ifelse(xy[, 2] < -.35, 1, ifelse(xy[, 1] < 0, 2, 4)))  # above, below, left, right
  graphics::text(xy[, 1], xy[, 2], t, pos = side, offset = 1, cex = 1.3, font = 2, xpd = TRUE)
}

web_nma_server <- function(input, output, session, request, safe, notice, refresh) {
  catalog <- shiny::reactiveVal(NULL); packet <- shiny::reactiveVal(NULL)
  names_snap <- shiny::reactiveVal(NULL); checked <- shiny::reactiveVal(NULL)
  # Arm names typed by the researcher are kept when the table is drawn again,
  # and the treatment grouping follows later arm-name changes (keeping the
  # treatment names and reasons already typed for names that stay).
  snap_labels <- shiny::reactiveVal(NULL); dict_keep <- shiny::reactiveVal(list())
  arm_id <- function(prefix, row_id) paste0(prefix, gsub("[^A-Za-z0-9_]", "_", row_id))
  args <- function() list(project_id = input$project, version_id = input$version)
  quiet <- function(action) tryCatch(request(action, args()), error = function(e) NULL)
  reset <- function() { catalog(NULL); packet(NULL); names_snap(NULL); checked(NULL); snap_labels(NULL) }
  shiny::observeEvent(list(input$project, input$version), reset())
  shiny::observeEvent(list(input$page, input$project, input$version), {
    if (!identical(input$page, web_nma_page) || !srma_has_text(input$project) || !srma_has_text(input$version)) return()
    x <- quiet("nma_catalog"); catalog(x); packet(quiet("nma_view"))
    if (!is.null(x)) shiny::updateSelectInput(session, "nma_group", choices = c("Choose" = "", x$groups$analysis_group))
  }, priority = -10)
  saved <- function(v) {
    if (is.null(v)) return()
    reset(); refresh(refresh() + 1L)
    all <- safe(request("view", list(project_id = v$project_id)))
    choices <- stats::setNames(all$versions$id, all$versions$label)
    shiny::updateSelectInput(session, "version", choices = choices, selected = v$version_id)
    session$onFlushed(function() shiny::updateSelectInput(session, "version", choices = choices, selected = v$version_id), once = TRUE)
    notice("New network analysis version saved. Earlier approvals do not carry over.")
  }

  group_data <- shiny::reactive({ x <- catalog(); shiny::req(x, srma_has_text(input$nma_group)); x$data[[input$nma_group]] })
  shiny::observeEvent(input$nma_group, {
    g <- tryCatch(group_data(), error = function(e) NULL); if (is.null(g)) return()
    r <- g$rows; names_snap(NULL); checked(NULL); snap_labels(NULL)
    shiny::updateSelectInput(session, "nma_rows", choices = stats::setNames(r$outcome_row_id,
      paste0(r$study_id, " · ", r$outcome_name, " · row ", r$outcome_row_id)), selected = r$outcome_row_id)
  })
  selected_rows <- shiny::reactive({ g <- group_data(); idx <- which(g$rows$outcome_row_id %in% input$nma_rows); idx })
  output$nma_arm_names <- shiny::renderUI({
    g <- group_data(); idx <- selected_rows(); if (!length(idx)) return(NULL)
    sug <- g$suggestions
    typed <- function(prefix, k, default) {
      v <- shiny::isolate(input[[arm_id(prefix, g$rows$outcome_row_id[k])]])
      if (srma_has_text(v)) v else default
    }
    shiny::tags$table(class = "table table-sm",
      shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Study"), shiny::tags$th("First arm (intervention)"),
        shiny::tags$th("Second arm (comparator)"), shiny::tags$th(""))),
      shiny::tags$tbody(lapply(idx, function(k) shiny::tags$tr(
        shiny::tags$td(g$rows$study_id[k]),
        shiny::tags$td(shiny::textInput(arm_id("nma_i_", g$rows$outcome_row_id[k]), NULL, typed("nma_i_", k, sug$intervention_label[k]), width = "100%")),
        shiny::tags$td(shiny::textInput(arm_id("nma_c_", g$rows$outcome_row_id[k]), NULL, typed("nma_c_", k, sug$comparator_label[k]), width = "100%")),
        shiny::tags$td(shiny::tags$small(sug$note[k]))))))
  })
  labels <- function() {
    g <- group_data(); idx <- selected_rows()
    data.frame(outcome_row_id = g$rows$outcome_row_id[idx],
      intervention_label = vapply(idx, function(k) input[[arm_id("nma_i_", g$rows$outcome_row_id[k])]] %||b2% "", character(1)),
      comparator_label = vapply(idx, function(k) input[[arm_id("nma_c_", g$rows$outcome_row_id[k])]] %||b2% "", character(1)), stringsAsFactors = FALSE)
  }
  remember_dictionary <- function() {
    n <- shiny::isolate(names_snap()); if (!length(n)) return(invisible())
    m <- shiny::isolate(dict_keep())
    for (k in seq_along(n)) {
      t <- shiny::isolate(input[[paste0("nma_t_", k)]])
      if (!is.null(t) && nzchar(n[k])) m[[n[k]]] <- list(t = t, r = shiny::isolate(input[[paste0("nma_r_", k)]]) %||b2% "")
    }
    dict_keep(m)
  }
  build_names <- function() {
    remember_dictionary()
    r <- safe(request("nma_check", c(args(), list(spec = spec_base()))))
    if (is.null(r)) return(NULL)
    checked(r); names_snap(r$names); snap_labels(shiny::isolate(labels())); r
  }
  arm_labels_now <- shiny::debounce(shiny::reactive(tryCatch(labels(), error = function(e) NULL)), 800)
  shiny::observeEvent(arm_labels_now(), {
    l <- arm_labels_now(); old <- snap_labels()
    if (is.null(l) || is.null(old) || identical(l, old)) return()
    build_names()
  })
  spec_base <- function() list(group = input$nma_group, row_ids = as.list(input$nma_rows), labels = web_nma_records(labels()),
    reported_ci_level = input$nma_ci_level)
  shiny::observeEvent(input$nma_names_done, {
    shiny::req(catalog(), length(input$nma_rows))
    r <- build_names()
    if (is.null(r)) return()
    if (nrow(r$issues)) notice("Some rows need attention before the network can be built. See the list under step 1.")
  })
  output$nma_dictionary <- shiny::renderUI({
    n <- names_snap(); if (!length(n)) return(NULL); keep <- shiny::isolate(dict_keep()); kept <- function(nm) if (nzchar(nm)) keep[[nm]] else NULL
    shiny::tagList(shiny::h5("Group the reported names into treatments"),
      shiny::p(class = "srma-step-hint", "Each reported name becomes a treatment. To merge names (for example two doses of one drug),",
        "give them the same treatment name and a reason. Keep doses separate if they may work differently."),
      shiny::tags$table(class = "table table-sm",
        shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Reported name"), shiny::tags$th("Treatment"), shiny::tags$th("Reason (only if grouped or renamed)"))),
        shiny::tags$tbody(lapply(seq_along(n), function(k) shiny::tags$tr(shiny::tags$td(n[k]),
          shiny::tags$td(shiny::textInput(paste0("nma_t_", k), NULL, kept(n[k])$t %||b2% n[k], width = "100%")),
          shiny::tags$td(shiny::textInput(paste0("nma_r_", k), NULL, kept(n[k])$r %||b2% "", width = "100%")))))))
  })
  dictionary <- function() { n <- names_snap(); shiny::req(length(n))
    data.frame(arm_label = n, treatment = vapply(seq_along(n), function(k) input[[paste0("nma_t_", k)]] %||b2% "", character(1)),
      rationale = vapply(seq_along(n), function(k) input[[paste0("nma_r_", k)]] %||b2% "", character(1)), stringsAsFactors = FALSE) }
  output$nma_data_problems <- shiny::renderUI({
    r <- checked(); if (is.null(r)) return(NULL)
    msg <- c(if (nrow(r$issues)) paste0(r$issues$study_id, ": ", r$issues$message), r$dictionary_problems)
    if (!length(msg)) return(NULL)
    shiny::div(class = "srma-inline-status", shiny::strong("Please fix"), shiny::tags$ul(lapply(unique(msg), shiny::tags$li)))
  })
  shiny::observeEvent(input$nma_check, {
    shiny::req(catalog(), length(input$nma_rows))
    if (!length(names_snap())) { notice("Press “Next: group into treatments” first."); return() }
    r <- safe(request("nma_check", c(args(), list(spec = c(spec_base(), list(dictionary = web_nma_records(dictionary())))))))
    if (is.null(r)) return()
    checked(r)
    if (!is.null(r$network)) shiny::updateSelectInput(session, "nma_reference", choices = c("Choose" = "", r$network$treatments))
  })
  output$nma_network_status <- shiny::renderUI({
    r <- checked(); net <- r$network; if (is.null(net)) return(NULL)
    if (length(net$treatments) < 3L) return(shiny::div(class = "srma-inline-status",
      "Only two treatments: use the Meta-analysis page for a two-treatment comparison."))
    if (!isTRUE(net$connected)) return(shiny::div(class = "srma-inline-status", shiny::strong("Some treatments are not connected to the rest."),
      shiny::tags$ul(lapply(seq_along(net$parts), function(i) shiny::tags$li(paste0("Part ", i, ": ", paste(net$parts[[i]], collapse = ", "))))),
      "Analyse the parts separately, or check the treatment names."))
    g <- net$geometry
    shiny::tagList(shiny::div(class = "srma-inline-status ok", sprintf("Connected network: %d treatments, %d studies, %d direct comparisons.",
      length(net$treatments), net$studies, nrow(net$edges))),
      if (is.list(g)) shiny::div(class = if (identical(g$class, "CLOSED_LOOPS")) "srma-inline-status ok" else "srma-inline-status",
        web_nma_geometry_sentence(g)))
  })
  output$nma_network_plot <- shiny::renderPlot(res = 96, { net <- checked()$network; shiny::req(net, length(net$treatments) >= 2L); web_nma_ui_plot(net) })
  output$nma_edges <- shiny::renderTable({ net <- checked()$network; shiny::req(net)
    data.frame(Comparison = paste(net$edges$treatment_1, "vs", net$edges$treatment_2), Studies = net$edges$studies, check.names = FALSE) })
  output$nma_similarity <- shiny::renderTable({ s <- checked()$similarity; shiny::req(s)
    n <- gsub("_", " ", names(s), fixed = TRUE); names(s) <- paste0(toupper(substr(n, 1, 1)), substring(n, 2)); s })

  shiny::observeEvent(input$nma_save, {
    x <- catalog(); shiny::req(x)
    safe({
      g <- group_data(); excluded <- setdiff(g$rows$outcome_row_id, input$nma_rows)
      spec <- c(spec_base(), list(dictionary = web_nma_records(dictionary()), reference_treatment = input$nma_reference,
        small_values = input$nma_small_values %||b2% "", method_tau = input$nma_method,
        method_rationale = input$nma_method_reason %||b2% "", transitivity = input$nma_transitivity %||b2% "",
        transitivity_note = input$nma_transitivity_note %||b2% "",
        exclusions = stats::setNames(as.list(rep(input$nma_exclusion_reason %||b2% "", length(excluded))), excluded),
        rationale = input$nma_rationale %||b2% "", time_window = input$nma_time_window %||b2% ""))
      if (!length(excluded)) spec$exclusions <- structure(list(), names = character())
      saved(request("nma_plan", c(args(), list(spec = spec))))
    })
  })

  # ---- Step 4: approval and run -------------------------------------------
  gates <- shiny::reactive({ refresh(); x <- packet(); shiny::req(x, input$project, input$version)
    v <- safe(request("view", list(project_id = input$project))); shiny::req(v); v })
  plan_gate <- shiny::reactive({ g <- gates()$gates; if (is.null(g) || !nrow(g)) return(g)
    g[g$version_id == input$version & g$gate_type == "nma_plan", , drop = FALSE] })
  output$nma_plan_summary <- shiny::renderUI({ x <- packet(); shiny::req(x); p <- x$plan
    tv <- c(SIMILAR = "Similar enough", SOME_CONCERNS = "Some concerns")
    sv <- c(GOOD = "Lower values are better", BAD = "Higher values are better")
    shiny::tagList(srma_summary_list(list("Outcome" = p$outcome, "Time point" = p$timepoint, "Study design" = p$design,
      "Effect measure" = p$effect_measure, "Treatments" = unlist(p$treatments), "Reference" = p$reference_treatment,
      "Direction" = unname(sv[p$small_values]), "Studies" = length(p$study_ids), "Data rows" = length(p$row_ids),
      "Between-study variance" = c(REML = "REML (standard)", DL = "DerSimonian-Laird", ML = "Maximum likelihood")[[p$method_tau]],
      "Reason for this method" = p$method_rationale, "Similarity judgment" = unname(tv[p$transitivity]),
      "What was checked" = p$transitivity_note, "Reason" = p$rationale)), srma_json_details(p)) })
  output$nma_plan_approval <- shiny::renderUI({ x <- packet(); shiny::req(x); if (!identical(x$stage, "PLAN")) return(NULL)
    g <- plan_gate(); if (is.null(g) || !nrow(g)) return(NULL)
    if (any(g$status == "APPROVED")) return(shiny::div(class = "srma-inline-status ok", "This plan is approved. You can run the analysis."))
    if (!any(g$status == "PENDING")) return(shiny::div(class = "srma-inline-status", "This plan was not approved. Save a revised plan to continue."))
    shiny::div(class = "srma-inline-approval", shiny::strong("Approve this network analysis plan"),
      shiny::p("Check the plan above. Your approval is recorded with your name and reason."),
      shiny::textAreaInput("nma_plan_reason", "Reason *", rows = 2),
      shiny::actionButton("nma_plan_approve", "Approve plan", class = "btn-primary"),
      shiny::actionButton("nma_plan_reject", "Reject plan", class = "btn-outline-danger")) })
  decide <- function(decision) {
    g <- plan_gate(); pending <- if (is.null(g)) g else g[g$status == "PENDING", , drop = FALSE]
    reason <- trimws(input$nma_plan_reason %||b2% "")
    if (is.null(pending) || nrow(pending) != 1L) { notice("This plan has no open approval. Reload the page."); return() }
    if (!nzchar(reason)) { notice("Enter a reason for your decision."); return() }
    done <- safe({ request("decide_gate", list(project_id = input$project, gate_id = pending$id[[1L]], decision = decision, rationale = reason)); TRUE })
    if (isTRUE(done)) { shiny::updateTextAreaInput(session, "nma_plan_reason", value = ""); refresh(refresh() + 1L)
      notice(if (decision == "APPROVED") "Plan approved. You can now run the network meta-analysis." else "Plan rejected. Save a revised plan to continue.") }
  }
  shiny::observeEvent(input$nma_plan_approve, decide("APPROVED"))
  shiny::observeEvent(input$nma_plan_reject, decide("REJECTED"))
  shiny::observeEvent(input$nma_run, { j <- safe(request("submit", c(args(), list(operation = "run_network_meta_analysis"))))
    if (!is.null(j)) notice("The network meta-analysis has started. This page updates when it finishes.") })
  jobs <- shiny::reactive({ x <- packet(); shiny::req(x, identical(x$stage, "PLAN"))
    shiny::invalidateLater(3000, session)
    v <- tryCatch(request("view", list(project_id = input$project)), error = function(e) NULL); shiny::req(v)
    v$jobs[v$jobs$version_id == input$version & v$jobs$operation == "run_network_meta_analysis", , drop = FALSE] })
  output$nma_job_status <- shiny::renderUI({ j <- jobs(); if (!nrow(j)) return(NULL); last <- j[1, ]
    text <- switch(as.character(last$state), QUEUED = "Waiting to start…", RUNNING = srma_plain_text(last$message),
      COMPLETE = "Finished. Save the result to review it.", srma_plain_text(last$message))
    shiny::div(class = paste("srma-inline-status", if (identical(last$state, "COMPLETE")) "ok" else ""), text) })
  shiny::observeEvent(input$nma_accept, { j <- jobs(); done <- j$id[j$state == "COMPLETE"]
    if (!length(done)) { notice("No finished run yet."); return() }
    saved(safe(request("nma_accept", c(args(), list(job_id = done[[1L]]))))) })

  # ---- Step 5: results ----------------------------------------------------
  result <- shiny::reactive({ x <- packet(); shiny::req(x$result, identical(x$result$status, "PASS")); x$result })
  tab <- function(name) web_nma_ui_frame(result()$tables[[name]])
  # Network geometry of the analysed studies and the engine's split (plan §18.1), from the view.
  # NULL when it could not be read: the tables and the certainty step still show, without it.
  geometry <- shiny::reactive({ g <- packet()$geometry; if (!is.list(g) || !is.character(g$class)) return(NULL)
    g$evidence <- web_nma_ui_frame(g$evidence); g })
  output$nma_warnings <- shiny::renderUI({ x <- packet(); shiny::req(x); w <- unlist(x$result$warnings); if (!length(w)) return(NULL)
    shiny::div(class = "srma-inline-status", shiny::strong("Warnings"), shiny::tags$ul(lapply(srma_plain_text(w), shiny::tags$li))) })
  output$nma_estimates <- shiny::renderTable({ e <- tab("estimates_vs_reference"); shiny::req(e)
    out <- data.frame(Treatment = e$treatment, `Compared with` = e$reference,
      Estimate = paste(e$effect_measure, web_nma_ui_ci(e$effect, e$lower_ci, e$upper_ci)),
      `P value` = vapply(e$p_value, srma_format_number, "", p_value = TRUE, USE.NAMES = FALSE), `Studies comparing directly` = e$direct_studies,
      Evidence = web_nma_evidence_label(web_nma_evidence_vs(geometry(), e$treatment, e$reference[[1]])), check.names = FALSE)
    cert <- web_nma_ui_frame(packet()$result_review$certainty)
    if (!is.null(cert)) out$Certainty <- cert$rating[match(e$treatment, cert$treatment)]
    out })
  output$nma_league <- shiny::renderTable({ l <- tab("league_table_display"); shiny::req(l)
    l[is.na(l)] <- ""; cbind(Treatment = names(l), l) }, rownames = FALSE)
  output$nma_consistency <- shiny::renderUI({ h <- tab("heterogeneity_consistency"); shiny::req(h)
    p <- suppressWarnings(as.numeric(h$design_by_treatment_p))
    g <- geometry()
    verdict <- if (is.list(g) && !identical(g$class, "CLOSED_LOOPS")) web_nma_geometry_sentence(g, after_run = TRUE)
      else if (is.na(p)) "The network has no closed loops, so direct and indirect evidence cannot be compared."
      else if (p < 0.05) "Direct and indirect evidence may disagree (test of inconsistency P < 0.05). Read the comparisons below carefully."
      else "No clear disagreement between direct and indirect evidence was found (a non-significant test does not prove agreement)."
    shiny::tagList(shiny::div(class = "srma-inline-status", verdict),
      srma_summary_list(list("Design-by-treatment test" = if (is.na(p)) "Not applicable" else
        sprintf("Q = %s, df = %s, P = %s", srma_format_number(h$design_by_treatment_q), h$design_by_treatment_df, srma_format_number(p, TRUE)),
        "Between-study variance (tau²)" = srma_format_number(h$tau2),
        "I² (share of variation from differences between studies)" = {
          i2 <- suppressWarnings(as.numeric(h$i2)); if (is.na(i2)) "Not estimable" else sprintf("%.0f%%", 100 * i2) }))) })
  output$nma_direct_indirect <- shiny::renderTable({ d <- tab("direct_indirect"); shiny::req(d, nrow(d))
    data.frame(Comparison = gsub(":", " vs ", d$comparison, fixed = TRUE), Studies = d$direct_studies,
      Network = web_nma_ui_ci(d$network_effect, d$network_lower_ci, d$network_upper_ci),
      Direct = web_nma_ui_ci(d$direct_effect, d$direct_lower_ci, d$direct_upper_ci),
      Indirect = web_nma_ui_ci(d$indirect_effect, d$indirect_lower_ci, d$indirect_upper_ci),
      `Disagreement P` = ifelse(is.na(suppressWarnings(as.numeric(d$difference_p))), "",
        vapply(d$difference_p, srma_format_number, "", p_value = TRUE, USE.NAMES = FALSE)), check.names = FALSE) })
  output$nma_ranking <- shiny::renderTable({ r <- tab("treatments_and_ranking"); shiny::req(r)
    r <- r[order(as.numeric(r$p_score_rank)), , drop = FALSE]
    data.frame(Rank = r$p_score_rank, Treatment = r$treatment, `P-score` = vapply(r$p_score, srma_format_number, "", USE.NAMES = FALSE),
      Studies = r$studies, check.names = FALSE) })
  shiny::observe({ x <- packet(); shiny::req(x); a <- x$artifacts
    if (length(a$id)) a <- a[grepl("[.](xlsx|png|pdf|csv)$", a$logical_name) & !grepl("^nma_(arm|contrast|provenance|treatment_dictionary|execution_summary)", a$logical_name), , drop = FALSE]
    if (length(a$id)) a <- a[order(!grepl("xlsx$", a$logical_name), !grepl("png$", a$logical_name), a$logical_name), , drop = FALSE]  # workbook, then figures
    shiny::updateSelectInput(session, "nma_artifact", choices = if (length(a$id)) stats::setNames(a$id, a$logical_name) else character()) })
  output$nma_download <- shiny::downloadHandler(filename = function() { x <- packet(); shiny::req(x); x$artifacts$logical_name[match(input$nma_artifact, x$artifacts$id)] },
    content = function(file) shiny::req(!is.null(safe(request("download", list(project_id = input$project, artifact_id = input$nma_artifact, destination = file))))))
  figure <- function(name, alt) { x <- packet(); a <- x$artifacts; hit <- which(a$logical_name == name); if (length(hit) != 1L) return(NULL)
    f <- tempfile(fileext = ".png"); on.exit(unlink(f))
    if (is.null(safe(request("download", list(project_id = input$project, artifact_id = a$id[hit], destination = f))))) return(NULL)
    shiny::tags$img(src = paste0("data:image/png;base64,", base64enc::base64encode(f)), alt = alt, style = "max-width:100%;height:auto;") }
  output$nma_forest <- shiny::renderUI({ shiny::req(result())
    direct <- figure("nma_forest_direct.png", "Study data and estimates for each directly compared pair")  # absent in older runs
    shiny::tagList(figure("nma_forest_vs_reference.png", "Forest plot against the reference treatment"),
      if (!is.null(direct)) srma_details(direct, label = "Study data for each directly compared pair"),
      srma_details(figure("nma_network_graph.png", "Network of treatments"), label = "Network picture from the analysis")) })
  # Certainty of evidence: one rating (and reason below High) per comparison with the reference.
  cert_treatments <- function() { e <- tab("estimates_vs_reference"); if (is.null(e)) character() else e$treatment }
  output$nma_certainty <- shiny::renderUI({ t <- cert_treatments(); shiny::req(length(t)); ref <- packet()$plan$reference_treatment
    pr <- packet()$prior_review; prior <- if (is.list(pr) && isTRUE(pr$same_estimates)) pr$certainty else list()
    prior_of <- function(tr, k) { h <- Filter(function(z) identical(as.character(z$treatment), tr), prior)
      if (length(h)) as.character(h[[1]][[k]] %||b2% "") else "" }
    ev <- web_nma_evidence_label(web_nma_evidence_vs(geometry(), t, ref))
    g <- geometry()
    shiny::tagList(if (is.list(g) && !identical(g$class, "CLOSED_LOOPS")) shiny::p(class = "srma-production-note",
      "This network has no closed loops between different studies, so disagreement between direct and indirect evidence (incoherence) cannot be judged. Say so in the reason, and weigh how similar the studies are (transitivity)."),
    if (length(prior)) shiny::p(class = "srma-production-note",
      "The estimates are the same as in your earlier approval of this plan, so its ratings are filled in. Check them and change any that no longer fit."),
    shiny::tags$table(class = "table table-sm",
      shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Comparison"), shiny::tags$th("Evidence"), shiny::tags$th("Certainty"), shiny::tags$th("Reason"))),
      shiny::tags$tbody(lapply(seq_along(t), function(k) shiny::tags$tr(shiny::tags$td(paste(t[k], "vs", ref)), shiny::tags$td(ev[k]),
        shiny::tags$td(shiny::selectInput(paste0("nma_cert_", k), NULL, c("Choose" = "", web_nma_ui_ratings),
          selected = prior_of(t[k], "rating"), width = "100%")),
        shiny::tags$td(shiny::textInput(paste0("nma_cert_reason_", k), NULL, prior_of(t[k], "reason"), width = "100%"))))))) })
  # Carry the earlier ratings forward only when the new run gave the same estimates.
  shiny::observe({ pr <- packet()$prior_review
    if (is.list(pr) && isTRUE(pr$same_estimates) && !nzchar(shiny::isolate(input$nma_result_reason %||b2% "")))
      shiny::updateTextAreaInput(session, "nma_result_reason", value = pr$rationale) })
  certainty <- function() { t <- cert_treatments()
    lapply(seq_along(t), function(k) list(treatment = t[k], rating = input[[paste0("nma_cert_", k)]] %||b2% "",
      reason = input[[paste0("nma_cert_reason_", k)]] %||b2% "")) }
  # What is missing is said next to the button, not only at the top of the page.
  approve_msg <- shiny::reactiveVal("")
  output$nma_approve_msg <- shiny::renderUI({ m <- approve_msg(); if (nzchar(m)) shiny::div(class = "srma-inline-status", role = "alert", m) })
  shiny::observeEvent(input$version, approve_msg(""), ignoreInit = TRUE)
  shiny::observeEvent(input$nma_approve, {
    missing <- c(if (!isTRUE(input$nma_result_confirm)) "tick the box above to confirm you checked the results",
      if (!nzchar(trimws(input$nma_result_reason %||b2% ""))) "enter a reason")
    if (length(missing)) { approve_msg(paste0("Not approved yet: ", paste(missing, collapse = " and "), "."))
      notice(approve_msg()); return() }
    v <- safe(request("nma_approve", c(args(), list(confirmed = TRUE,
      rationale = input$nma_result_reason %||b2% "", certainty = certainty()))))
    approve_msg(if (is.null(v)) "Not approved. See the message at the top of the page." else "")
    saved(v) })

  # ---- Step 6: report -----------------------------------------------------
  report_tick <- shiny::reactiveVal(0L)
  shiny::observeEvent(input$nma_report_build, { j <- safe(request("submit", c(args(), list(operation = "build_nma_report"))))
    if (!is.null(j)) { report_tick(report_tick() + 1L); notice("Preparing the report. This page updates when it is ready.") } })
  report_jobs <- shiny::reactive({ report_tick(); x <- packet(); shiny::req(x, identical(x$stage, "APPROVED"))
    v <- tryCatch(request("view", list(project_id = input$project)), error = function(e) NULL); shiny::req(v)
    j <- v$jobs[v$jobs$version_id == input$version & v$jobs$operation == "build_nma_report", , drop = FALSE]
    if (nrow(j) && j$state[1] %in% c("QUEUED", "RUNNING")) shiny::invalidateLater(3000, session)
    j })
  shiny::observe({ j <- report_jobs(); x <- shiny::isolate(packet())
    # A newer finished report: reload the version so its files appear.
    if (nrow(j) && identical(j$state[1], "COMPLETE") && !identical(j$id[1], x$report$job_id %||b2% "")) packet(quiet("nma_view")) })
  output$nma_report_status <- shiny::renderUI({ j <- report_jobs(); if (!nrow(j)) return(NULL); last <- j[1, ]
    text <- switch(as.character(last$state), QUEUED = "Waiting to start…", RUNNING = srma_plain_text(last$message),
      COMPLETE = srma_plain_text(last$message), srma_plain_text(last$message))
    shiny::div(class = paste("srma-inline-status", if (identical(last$state, "COMPLETE")) "ok" else ""), text) })
  report_files <- shiny::reactive({ a <- packet()$report$artifacts; if (is.null(a) || !length(a$id)) return(NULL)
    a[order(match(tools::file_ext(a$logical_name), c("docx", "xlsx", "md", "json"))), , drop = FALSE] })
  shiny::observe({ a <- report_files()
    shiny::updateSelectInput(session, "nma_report_file", choices = if (is.null(a)) character() else stats::setNames(a$id, a$logical_name)) })
  output$nma_report_download <- shiny::downloadHandler(filename = function() { a <- report_files(); shiny::req(a); a$logical_name[match(input$nma_report_file, a$id)] },
    content = function(file) shiny::req(!is.null(safe(request("download", list(project_id = input$project, artifact_id = input$nma_report_file, destination = file))))))
  output$nma_report_checks <- shiny::renderUI({ a <- report_files(); shiny::req(a); hit <- which(a$logical_name == "nma_report_checks.json")
    shiny::req(length(hit) == 1L); f <- tempfile(fileext = ".json"); on.exit(unlink(f))
    shiny::req(!is.null(safe(request("download", list(project_id = input$project, artifact_id = a$id[hit], destination = f)))))
    k <- jsonlite::read_json(f, simplifyVector = TRUE); q <- k$qc_section6
    label <- c(PASS = "Done", FAIL = "Needs attention", WARNING = "Check", NOT_ASSESSED = "Not assessed", NOT_APPLICABLE = "Not applicable")
    shiny::tagList(
      shiny::div(class = "srma-inline-status ok", sprintf("All %d numbers in the report text match the approved results.", as.integer(k$numbers$numbers_checked))),
      shiny::h5("Quality checks"),
      shiny::tags$table(class = "table table-sm", shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Check"), shiny::tags$th("Result"), shiny::tags$th("Detail"))),
        shiny::tags$tbody(lapply(seq_len(nrow(q)), function(i) shiny::tags$tr(shiny::tags$td(q$check[i]),
          shiny::tags$td(unname(label[q$status[i]]) %||b2% q$status[i]), shiny::tags$td(q$detail[i])))))) })

  output$nma_mode <- shiny::renderText({ x <- packet(); if (is.null(x)) "setup" else as.character(x$stage) })
  shiny::outputOptions(output, "nma_mode", suspendWhenHidden = FALSE)
  output$nma_stepper <- shiny::renderUI({ x <- packet()
    if (is.null(x)) {
      if (is.null(catalog())) return(srma_step_banner(1, 6, "Choose the treatments", "Select a version with approved study data."))
      if (is.null(checked()$network)) return(srma_step_banner(1, 6, "Choose the treatments"))
      return(srma_step_banner(3, 6, "Check that the studies are similar enough, then save the plan")) }
    if (!isTRUE(x$current)) return(srma_step_banner(0, 6, "This is an older version", "Newer study data exist, so it cannot be used further."))
    if (identical(x$stage, "PLAN")) { g <- tryCatch(plan_gate(), error = function(e) NULL); st <- if (is.null(g) || !nrow(g)) "" else g$status
      if (any(st == "APPROVED")) return(srma_step_banner(4, 6, "Run the analysis"))
      if (length(st) && !any(st == "PENDING")) return(srma_step_banner(1, 6, "Revise the plan", "The plan was not approved."))
      return(srma_step_banner(4, 6, "Approve the plan")) }
    if (identical(x$stage, "RESULT")) return(srma_step_banner(5, 6, "Read and approve the results"))
    if (identical(x$stage, "APPROVED")) return(if (is.null(x$report)) srma_step_banner(6, 6, "Prepare the report",
      "The results are approved.") else srma_step_banner(6, 6, "Report ready", done = TRUE))
    NULL })
}
