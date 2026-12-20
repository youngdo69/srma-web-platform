web_c5_ui <- function() shiny::tabPanel("Security & Audit",
  shiny::h3("Security & Audit"),
  shiny::p("Review access activity and project actions. Sensitive values are automatically hidden from this view."),
  shiny::uiOutput("security_session_status"),
  shiny::actionButton("security_logout_all", "Sign out all sessions", class = "btn-outline-danger"),
  shiny::hr(),
  shiny::h4("Recent project activity"),
  shiny::tableOutput("security_audit_table"),
  shiny::downloadButton("security_audit_download", "Download full activity record"))

web_c5_server <- function(input, output, session, request, safe, notice, refresh, token) {
  auth <- shiny::reactive({ shiny::req(token()); safe(request("security_summary")) })
  audit <- shiny::reactive({ shiny::req(token(), input$project); refresh(); safe(request("audit_list", list(project_id = input$project))) })
  output$security_session_status <- shiny::renderUI({
    x <- auth(); shiny::req(x)
    shiny::tagList(shiny::p(sprintf("Active sessions: %d", nrow(x$active_sessions))),
      shiny::p("Use 'Sign out all sessions' if you used a shared computer or suspect that another session remains open."))
  })
  output$security_audit_table <- shiny::renderTable({
    x <- audit(); shiny::req(x)
    if (!nrow(x)) return(data.frame(Message = "No project activity recorded yet."))
    srma_audit_display(x)
  }, sanitize.text.function = function(s) htmltools::htmlEscape(s))
  shiny::observeEvent(input$security_logout_all, {
    ok <- safe({ request("logout_all"); TRUE })
    if (isTRUE(ok)) { token(NULL); notice("All active sessions were signed out.") }
  })
  output$security_audit_download <- shiny::downloadHandler(
    filename = function() paste0("SRMA_Audit_", input$project %||% "project", ".json"),
    content = function(file) {
      shiny::req(input$project)
      if (is.null(safe(request("audit_export", list(project_id = input$project, destination = file))))) stop("Audit export unavailable.", call. = FALSE)
    })
}

# Activity in plain words. Record IDs and raw details stay in the downloaded
# record; progress ticks are left out of the on-screen list.
srma_audit_actions <- c(
  PROJECT_VERSION_IMPORTED = "New version saved", EVIDENCE_VERSION_SAVED = "Study data saved as a new version",
  ARTIFACT_DOWNLOADED = "File downloaded", JOB_QUEUED = "Processing requested",
  JOB_RUNNING = "Processing started", JOB_COMPLETE = "Processing finished",
  JOB_FAILED = "Processing could not finish", JOB_USER_ACTION_REQUIRED = "Processing needs your action",
  JOB_CHECKPOINT_RESUMED = "Processing resumed", JOB_SCREENING_CHECKPOINT_BRIDGED = "Screening resumed",
  GATE_DECIDED = "Decision recorded", GATE_REQUIRED = "Decision requested",
  MANUSCRIPT_REVIEW_REQUIRED = "Manuscript ready for review", MANUSCRIPT_PLAN = "Manuscript plan saved",
  MANUSCRIPT_SOURCE_REVISION = "Manuscript sources updated", MANUSCRIPT_HUMAN_EDITED = "Manuscript edited",
  MANUSCRIPT_SECTION_REVISED = "Manuscript section revised", MANUSCRIPT_FIGURE_REFRESH = "Manuscript figures updated",
  ANALYSIS_RESULT_SAVED = "Analysis result saved", ANALYSIS_APPROVED_SAVED = "Analysis approved",
  ANALYSIS_PLAN_SAVED = "Analysis plan saved", FULLTEXT_UPLOADED = "Full text uploaded",
  PROJECT_SEED_CREATED = "Review created", PROJECT_DELETED = "Review deleted",
  R40_DOSSIER_APPROVED = "Validation file approved", R40_DOSSIER_SUPERSEDED = "Validation file replaced",
  SELECTIVE_SCREENING_XLSX_IMPORTED = "Screening spreadsheet imported",
  DATABASE_EXPORT_UPLOADED = "Database export uploaded", PROTOCOL_AMENDMENT_APPROVED = "Protocol amendment approved",
  CANONICAL_DRAFT_ACTIVATED = "Review plan approved", SCREENING_MODEL_POLICY_REVISED = "Screening AI settings changed",
  CERTAINTY_ASSESSMENT_APPROVED = "Certainty assessment approved",
  NMA_PLAN_SAVED = "Network analysis plan saved", NMA_RESULT_SAVED = "Network analysis result saved",
  NMA_APPROVED_SAVED = "Network analysis approved", HUMAN_CONCEPT_DRAFT_SAVED = "Search concepts saved")

srma_audit_display <- function(x) {
  type <- as.character(x$event_type)
  keep <- !type %in% "JOB_PROGRESS"
  x <- x[keep, , drop = FALSE]; type <- type[keep]
  action <- unname(srma_audit_actions[type])
  other <- is.na(action)
  action[other] <- vapply(type[other], function(t) {
    t <- sub("^JOB_", "Processing ", sub("^ARTIFACT_", "File ", t))
    t <- tolower(gsub("_", " ", t, fixed = TRUE))
    paste0(toupper(substr(t, 1L, 1L)), substring(t, 2L))
  }, character(1), USE.NAMES = FALSE)
  raw <- if ("detail" %in% names(x)) as.character(x$detail) else rep("", nrow(x))
  detail <- vapply(raw, function(d) {
    z <- tryCatch(jsonlite::fromJSON(d, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.list(z)) return("")
    for (k in c("note", "reason", "rationale")) if (is.character(z[[k]]) && length(z[[k]]) == 1L) return(z[[k]])
    if (is.character(z$logical_name) && length(z$logical_name) == 1L)
      return(if (srma_researcher_file(z$logical_name)) basename(z$logical_name) else "Technical record")
    if (is.numeric(z$version) && length(z$version) == 1L) return(paste("Version", z$version))
    ""
  }, character(1), USE.NAMES = FALSE)
  who <- if ("actor_id" %in% names(x)) as.character(x$actor_id) else rep("", nrow(x))
  who[is.na(who) | !nzchar(who) | who == "NA"] <- "Toolkit"
  who[who == "local-researcher"] <- "You"
  time <- srma_local_time(x$created_at)
  data.frame(Time = time, Action = action, By = who, Details = detail,
    check.names = FALSE, stringsAsFactors = FALSE)
}
