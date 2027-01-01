source(file.path(web_root,"web/ui/evidence.R"))
source(file.path(web_root,"web/ui/analysis.R"))
source(file.path(web_root,"web/ui/nma.R"))
source(file.path(web_root,"web/ui/study_notes.R"))
source(file.path(web_root,"web/ui/protocol_certainty.R"))
source(file.path(web_root,"web/ui/manuscript.R"))
source(file.path(web_root,"web/ui/final_qc.R"))
source(file.path(web_root,"web/qc/runtime.R"))
source(file.path(web_root,"web/ui/download_center.R"))
source(file.path(web_root,"web/ui/security_audit.R"))
source(file.path(web_root,"web/ui/deployment.R"))
source(file.path(web_root,"web/ui/synthesis_nav.R"))
source(file.path(web_root,"web/ui/i18n.R"))
empty_reviews_ui <- function() {
  shiny::div(
    class = "srma-empty-state",
    shiny::div(class = "srma-empty-icon", "JS"),
    shiny::h2("Welcome to JS SR-MA Toolkit", class = "srma-empty-title"),
    shiny::p(
      paste(
        "Create your first systematic review and manage the entire workflow in one place —",
        "from protocol setup and literature search to screening, data extraction, meta-analysis,",
        "manuscript preparation, and final quality control."
      ),
      class = "srma-empty-description"
    ),
    shiny::div(
      class = "srma-empty-message",
      "You don't have any reviews yet."
    ),
    shiny::actionButton(
      inputId = "start_first_review",
      label = "Start your first systematic review",
      class = "btn-primary srma-primary-action"
    ),
    shiny::p(
      "You can return to this dashboard anytime to continue an existing review.",
      class = "srma-empty-hint"
    )
  )
}


srma_required_label <- function(text) {
  shiny::tagList(
    text,
    shiny::span(" *", class = "srma-required", `aria-hidden` = "true")
  )
}

srma_pending_decision_count <- function(gates) {
  if (is.null(gates) || !nrow(gates)) return(0L)
  initial_types <- c("configuration_human_review", "protocol_registration")
  initial <- gates$gate_type %in% initial_types
  as.integer(sum(!initial) + length(unique(gates$gate_type[initial])))
}

# Dashboard wording for each review stage. `stage` comes from
# web_project_progress()$current (web/R/service.R), the single source of truth.
srma_stage_step <- function(stage, studies_started = FALSE) {
  step <- function(stage, title, description, button, target)
    list(stage = stage, title = title, description = description, button = button, target = target)
  switch(stage,
    setup = step("Review setup", "Finish setting up your review",
      "Complete the review plan so the toolkit can prepare your searches.",
      "Open review setup", "Human Review Required"),
    human_review = step("Human review", "Approve the review plan",
      "Check the review plan and approve it before searching for studies.",
      "Review the plan", "Human Review Required"),
    studies = if (isTRUE(studies_started)) {
      step("Studies", "Continue selecting studies",
        "Finish screening, data extraction and risk of bias for the included studies.",
        "Go to studies", "Screening / Evidence")
    } else {
      step("Studies", "Find studies",
        "Run the database searches and import the records.",
        "Go to search", "Search / Study Import")
    },
    analysis = step("Analysis", "Run the meta-analysis",
      "Your study data are ready. Set up the analysis, run it and approve the results.",
      "Go to analysis", "Synthesis Overview"),
    manuscript = step("Manuscript", "Write the manuscript",
      "Your results are approved. Create the manuscript draft and approve it.",
      "Go to manuscript", "Manuscript"),
    final_qc = step("Final QC", "Run the final check",
      "Check the manuscript and results before exporting.",
      "Go to final check", "Final QC"),
    export = step("Export", "Download your files",
      "The final check passed. Create your download package.",
      "Go to downloads", "Download Center"),
    complete = step("Complete", "Your review is complete",
      "All steps are finished. You can download your files at any time.",
      "Open downloads", "Download Center"),
    srma_stage_step("setup"))
}

# Where each kind of approval is made. Plan approvals stay on Human Decisions;
# every other approval is made on the page where that work is done.
srma_approval_page <- function(gate_type) {
  gate_type <- as.character(gate_type)
  ifelse(gate_type %in% c("configuration_human_review", "protocol_registration"), "Human Review Required",
    ifelse(startsWith(gate_type, "b2_"), "Screening / Evidence",
      ifelse(gate_type %in% c("analysis_plan", "analysis_results"), "Meta-analysis",
       ifelse(gate_type %in% c("nma_plan", "nma_results"), "Network Meta-analysis",
        ifelse(gate_type %in% c("manuscript_plan", "manuscript_review"), "Manuscript",
          ifelse(gate_type == "final_qc", "Final QC", "Human Review Required"))))))
}

srma_approval_name <- function(gate_type) {
  names <- c(configuration_human_review = "Review plan", protocol_registration = "Protocol registration",
    analysis_plan = "Analysis plan", analysis_results = "Analysis results",
    nma_plan = "Network analysis plan", nma_results = "Network analysis results",
    manuscript_plan = "Manuscript plan", manuscript_review = "Manuscript", final_qc = "Final check")
  gate_type <- as.character(gate_type)
  out <- unname(names[gate_type])
  b2 <- is.na(out) & startsWith(gate_type, "b2_")
  out[b2] <- paste("Studies:", gsub("_", " ", sub("^b2_", "", gate_type[b2])))
  out[is.na(out)] <- gsub("_", " ", gate_type[is.na(out)])
  out
}

srma_approval_target <- function(gate_types) {
  pages <- srma_approval_page(gate_types)
  page <- if ("Human Review Required" %in% pages) "Human Review Required" else pages[[1L]]
  switch(page,
    "Human Review Required" = list(stage = "Human review", page = page, button = "Review decisions"),
    "Screening / Evidence" = list(stage = "Studies", page = page, button = "Go to studies"),
    "Meta-analysis" = list(stage = "Analysis", page = page, button = "Go to analysis"),
    "Network Meta-analysis" = list(stage = "Analysis", page = page, button = "Go to network analysis"),
    "Manuscript" = list(stage = "Manuscript", page = page, button = "Go to manuscript"),
    "Final QC" = list(stage = "Final QC", page = page, button = "Go to final check"))
}

srma_other_approvals_ui <- function(gates) {
  pages <- srma_approval_page(gates$gate_type)
  shiny::tags$ul(class = "srma-approval-list", lapply(seq_len(nrow(gates)), function(i)
    shiny::tags$li(
      shiny::span(srma_approval_name(gates$gate_type[[i]])),
      shiny::tags$button(type = "button", class = "btn btn-outline-secondary btn-sm",
        onclick = sprintf("Shiny.setInputValue('open_approval_page', %s, {priority: 'event'})",
          jsonlite::toJSON(pages[[i]], auto_unbox = TRUE)),
        "Open")
    )))
}

srma_context_bar <- function(view, version_id, switched = FALSE) {
  title <- if (is.list(view) && is.data.frame(view$project) && nrow(view$project)) as.character(view$project$title[[1L]]) else ""
  versions <- if (is.list(view) && is.data.frame(view$versions)) view$versions else data.frame()
  row <- if (nrow(versions) && srma_has_text(version_id)) versions[versions$id == as.character(version_id[[1L]]), , drop = FALSE] else versions[0, , drop = FALSE]
  label <- if (nrow(row) && "label" %in% names(row)) as.character(row$label[[1L]]) else "No version selected"
  shiny::div(
    class = "srma-context-bar",
    shiny::div(class = "srma-context-item",
      shiny::span("Review", class = "srma-context-key"),
      shiny::span(title, class = "srma-context-value srma-context-title")),
    shiny::div(class = "srma-context-item",
      shiny::span("Version", class = "srma-context-key"),
      shiny::span(label, class = "srma-context-value"),
      if (isTRUE(switched)) shiny::span("Updated to your latest save", class = "srma-context-badge")),
    shiny::actionButton("context_change", "Change", class = "btn-outline-secondary btn-sm srma-context-change")
  )
}

srma_workflow_classes <- function(progress) {
  stages <- c("setup", "human_review", "studies", "analysis", "manuscript", "final_qc", "export")
  done <- if (is.list(progress) && is.list(progress$done)) progress$done else list()
  current <- if (is.list(progress) && srma_has_text(progress$current)) progress$current else "setup"
  vapply(stages, function(s) {
    if (isTRUE(done[[s]])) "complete" else if (identical(s, current)) "current" else "upcoming"
  }, character(1), USE.NAMES = FALSE)
}

srma_human_decision_card <- function(prefix, title, description, applies_to, rationale_label) {
  shiny::div(
    class = "srma-human-card",
    shiny::div(
      class = "srma-human-card-head",
      shiny::div(
        shiny::div(class = "srma-human-card-title", title),
        shiny::p(description, class = "srma-human-card-description")
      ),
      shiny::span("Required", class = "srma-human-badge")
    ),
    if (nzchar(applies_to))
      shiny::div(
        class = "srma-human-applies",
        shiny::strong("Applies before: "),
        applies_to
      ),
    shiny::radioButtons(
      inputId = paste0(prefix, "_decision"),
      label = "Your decision",
      choices = c("Approve" = "APPROVED", "Request changes" = "REJECTED"),
      selected = character(),
      inline = TRUE
    ),
    shiny::textAreaInput(
      inputId = paste0(prefix, "_rationale"),
      label = rationale_label,
      rows = 4,
      width = "100%"
    ),
    shiny::div(
      class = "srma-human-card-actions",
      shiny::actionButton(
        inputId = paste0("save_", prefix),
        label = "Save decision",
        class = "btn-primary"
      )
    )
  )
}


srma_protocol_registration_card <- function() {
  shiny::div(
    class = "srma-human-card srma-protocol-card",
    shiny::div(
      class = "srma-human-card-head",
      shiny::div(
        shiny::div(class = "srma-human-card-title", "Protocol registration"),
        shiny::p(
          "Select the current registration status. Literature search may begin once registration has been submitted and is in progress, or once registration is complete.",
          class = "srma-human-card-description"
        )
      ),
      shiny::span("Required", class = "srma-human-badge")
    ),
    shiny::div(
      class = "srma-human-applies",
      shiny::strong("Required before: "),
      "literature search begins"
    ),
    shiny::radioButtons(
      inputId = "protocol_registration_status",
      label = "Registration status",
      choices = c(
        "Registered" = "REGISTERED",
        "Registration in progress" = "IN_PROGRESS",
        "Not registered" = "NOT_REGISTERED"
      ),
      selected = character(),
      inline = FALSE
    ),
    shiny::conditionalPanel(
      condition = "input.protocol_registration_status == 'REGISTERED'",
      shiny::div(
        class = "srma-protocol-panel",
        shiny::selectInput(
          "protocol_registry",
          "Registry *",
          choices = c("PROSPERO" = "PROSPERO", "Other accepted registry" = "OTHER"),
          selected = "PROSPERO"
        ),
        shiny::textInput(
          "protocol_registration_reference",
          "Registration ID or URL *",
          placeholder = "e.g., CRD420... or registry URL"
        ),
        shiny::textAreaInput(
          "protocol_registration_notes",
          "Notes (optional)",
          rows = 3,
          width = "100%",
          placeholder = "Optional note about the registered protocol."
        ),
        shiny::div(
          class = "srma-protocol-guidance srma-protocol-guidance-ok",
          "Confirming a completed registration approves this step for the selected version."
        ),
        shiny::div(
          class = "srma-human-card-actions",
          shiny::actionButton(
            "confirm_protocol_registration",
            "Confirm registration",
            class = "btn-primary"
          )
        )
      )
    ),
    shiny::conditionalPanel(
      condition = "input.protocol_registration_status == 'IN_PROGRESS'",
      shiny::div(
        class = "srma-protocol-guidance srma-protocol-guidance-ok",
        shiny::strong("Registration submission is in progress."),
        shiny::br(),
        "If the PROSPERO submission has been initiated, the literature-search workflow can continue while the final registration ID is pending."
      ),
      shiny::div(
        class = "srma-human-card-actions",
        shiny::actionButton(
          "confirm_protocol_in_progress",
          "Continue to literature search",
          class = "btn-primary"
        )
      )
    ),
    shiny::conditionalPanel(
      condition = "input.protocol_registration_status == 'NOT_REGISTERED'",
      shiny::div(
        class = "srma-protocol-guidance srma-protocol-guidance-block",
        shiny::strong("Registration is required before the literature-search workflow can continue."),
        shiny::br(),
        "The toolkit can prepare a near-complete PROSPERO draft from the saved review. Human-only fields remain clearly marked for your review."
      ),
      shiny::div(
        class = "srma-human-card-actions srma-prospero-start-actions",
        shiny::actionButton(
          "prepare_prospero_registration",
          "Prepare PROSPERO registration",
          class = "btn-primary"
        )
      ),
      shiny::tags$details(
        class = "srma-protocol-panel",
        shiny::tags$summary("Continue without registration"),
        shiny::p(
          "PRISMA 2020 (item 24a) allows a review that was not registered, provided this is reported. ",
          "The manuscript will state that the protocol was not registered, and Final QC will show registration as not verified."
        ),
        shiny::textAreaInput(
          "protocol_unregistered_reason",
          "Reason the review is not registered *",
          rows = 3,
          width = "100%",
          placeholder = "e.g., internal methods evaluation; registration not required by the target journal."
        ),
        shiny::checkboxInput(
          "protocol_unregistered_ack",
          "I confirm this review is not registered and that this will be reported.",
          FALSE
        ),
        shiny::div(
          class = "srma-human-card-actions",
          shiny::actionButton(
            "confirm_protocol_unregistered",
            "Continue to literature search without registration",
            class = "btn-outline-secondary"
          )
        )
      )
    ),
    shiny::uiOutput("prospero_preparation_ui")
  )
}


srma_job_progress_ui <- function(job) {
  if (is.null(job) || !nrow(job)) return(NULL)

  progress <- if ("progress" %in% names(job)) suppressWarnings(as.numeric(job$progress[[1L]])) else 0
  if (!is.finite(progress)) progress <- 0
  progress <- max(0, min(100, progress))

  state <- if ("state" %in% names(job)) as.character(job$state[[1L]]) else ""
  active <- state %in% c("QUEUED", "RUNNING")
  state_label <- switch(
    state,
    QUEUED = "Waiting to start",
    RUNNING = "Preparing your review plan",
    COMPLETE = "Review plan ready",
    FAILED = "Preparation stopped",
    USER_ACTION_REQUIRED = "Action required",
    srma_plain_text(state)
  )

  shiny::div(
    class = "srma-job-progress",
    if (isTRUE(active)) srma_running_note(state_label),
    shiny::div(
      class = "srma-job-progress-head",
      shiny::span(state_label),
      shiny::strong(paste0(as.integer(round(progress)), "%"))
    ),
    shiny::div(
      class = "srma-job-progress-track",
      shiny::div(
        class = paste("srma-job-progress-bar", if (isTRUE(active)) "active" else ""),
        style = paste0("width:", progress, "%;"),
        `aria-valuemin` = "0",
        `aria-valuemax` = "100",
        `aria-valuenow` = as.character(as.integer(round(progress))),
        role = "progressbar"
      )
    )
  )
}

# The version selected when a review is opened: the newest one, unless it is
# an unapproved review plan draft and approved work exists, which is then
# selected instead (a draft just saved is selected through its own path).
# The selected version followed by the versions it was saved from (database
# export uploads), newest first.
srma_version_chain <- function(versions, id) {
  chain <- character()
  while (is.character(id) && length(id) == 1L && !is.na(id) && nzchar(id) && !id %in% chain && length(chain) < 50L) {
    chain <- c(chain, id)
    row <- versions[versions$id == id, , drop = FALSE]
    id <- if (nrow(row) && "source_version" %in% names(row)) as.character(row$source_version[[1L]]) else ""
  }
  chain
}
srma_plan_approved <- function(versions, id) {
  row <- versions[versions$id == id, , drop = FALSE]
  nrow(row) == 1L && (identical(as.character(row$origin_kind[[1L]]), "ACTIVATED") ||
    ("plan_approved" %in% names(row) && isTRUE(as.logical(row$plan_approved[[1L]]))))
}

# Where the Search & Import steps stand for a version: the searches and
# PubMed retrieval follow the version an export upload was saved from; the
# database check is the version's own.
srma_search_steps <- function(x, version, info) {
  chain <- srma_version_chain(x$versions, version)
  latest_state <- function(operation, versions_used) {
    rows <- x$jobs[x$jobs$operation == operation & x$jobs$version_id %in% versions_used, , drop = FALSE]
    if (!nrow(rows)) return("")
    rows <- rows[rows$version_id == versions_used[versions_used %in% rows$version_id][[1L]], , drop = FALSE]
    rows <- rows[order(rows$created_at, decreasing = TRUE), , drop = FALSE]
    toupper(as.character(rows$state[[1L]]))
  }
  present <- vapply(info, function(db) isTRUE(db$input_present), logical(1))
  manual <- vapply(info, function(db) identical(db$mode, "guided_manual"), logical(1))
  st <- list(search = latest_state("generate_search", chain), pubmed = latest_state("retrieve_pubmed", chain),
    preflight = latest_state("validate_database_inputs", version),
    manual_saved = sum(present & manual), manual_total = sum(manual),
    all_inputs_ready = length(info) > 0L && all(present))
  st$search_ready <- identical(st$search, "COMPLETE")
  st$pubmed_ready <- identical(st$pubmed, "COMPLETE")
  st$preflight_ready <- identical(st$preflight, "COMPLETE")
  st
}
# A step's run button: grey and not clickable once the step is done in this
# version (or while it runs); not clickable until the earlier step is done.
srma_step_button <- function(id, label, done_label, state, ready, blocked = NULL, primary = TRUE) {
  running <- state %in% c("QUEUED", "RUNNING")
  if (ready) return(shiny::actionButton(id, done_label, class = "srma-search-action srma-btn-done", disabled = NA,
    title = "Already done in this version."))
  if (running) return(shiny::actionButton(id, paste0(label, " (running)"), class = "srma-search-action srma-btn-running", disabled = NA,
    title = "This step is running. You do not need to click again."))
  if (!is.null(blocked)) return(shiny::actionButton(id, label, class = "srma-search-action", disabled = NA, title = blocked))
  shiny::actionButton(id, label, class = paste("srma-search-action", if (primary) "btn-primary"))
}
srma_search_next_text <- function(st) {
  if (!st$search_ready) "Next: create the database searches and wait for the quality check."
  else if (!st$pubmed_ready) "Next: retrieve the quality-approved PubMed query. PubMed records will be collected automatically."
  else if (st$manual_saved < st$manual_total) paste0("Next: save the remaining database exports (", st$manual_saved, " of ", st$manual_total, " saved).")
  else if (!st$preflight_ready) "Next: all enabled database inputs are present. Run Check database inputs."
  else "Search/import is complete for this saved version. Continue to Screening & Evidence."
}

srma_default_version <- function(versions) {
  if (!nrow(versions)) return(character())
  col <- function(name) if (name %in% names(versions)) as.character(versions[[name]]) else rep("", nrow(versions))
  origin <- col("origin_kind"); kind <- col("kind")
  if (!identical(origin[[1L]], "MANUAL_DRAFT")) return(as.character(versions$id[[1L]]))
  usable <- which(!origin %in% "MANUAL_DRAFT" & kind %in% "CANONICAL")
  as.character(versions$id[[if (length(usable)) usable[[1L]] else 1L]])
}

web_app <- function(settings) {
  auto_dev_session <- identical(settings$mode, "development") &&
    identical(Sys.getenv("SRMA_WEB_TEST_IDP"), "1")

  ui <- shiny::fluidPage(
    theme = bslib::bs_theme(version = 5),
    shiny::tags$head(
      web_i18n_head(),
      shiny::tags$style(shiny::HTML("
        body { background: #f7f9fc; color: #1f2937; }
        .srma-shell { max-width: 1600px; margin: 0 auto; padding: 28px 34px 54px; }
        .srma-header { display:flex; align-items:flex-start; justify-content:space-between; gap:24px; margin-bottom:16px; }
        .srma-brand h1 { margin:0; font-size:38px; font-weight:800; letter-spacing:-0.025em; }
        .srma-brand p { margin:8px 0 0; color:#6b7280; font-size:18px; }
        .srma-identity { min-width:240px; text-align:right; font-size:17px; }
        .srma-notice { margin: 6px 0 14px; color:#1f3347; font-weight:600; font-size:17px; }
        .srma-notice.error { color:#b42318; }
        .srma-english-input { display:none; margin:4px 0 12px; padding:10px 14px; border:1px solid #f0c36d; border-radius:9px; background:#fff8e6; color:#7a4b00; font-weight:600; font-size:16px; }
        html[lang='ko'] .srma-english-input { display:block; }
        .nav-tabs { gap: 3px; border-bottom-color:#cbd5e1; }
        .nav-tabs .nav-link {
          color:#1f5f8b;
          font-weight:700;
          border-radius:8px 8px 0 0;
          padding:10px 16px;
          transition:background-color .15s ease, color .15s ease, border-color .15s ease;
        }
        .nav-tabs .nav-link:hover {
          color:#124a70;
          background:#eaf4fb;
          border-color:#d7e8f5 #d7e8f5 transparent;
        }
        .nav-tabs .nav-link.active {
          color:#ffffff;
          background:#2474a8;
          border-color:#2474a8 #2474a8 #ffffff;
          font-weight:700;
        }
        .tab-content { background:#fff; border:1px solid #e5e7eb; border-top:0; padding:24px; min-height:420px; border-radius:0 0 12px 12px; }
        .srma-empty-state { max-width:1180px; min-height:calc(100vh - 365px); margin:28px auto 18px; padding:68px 76px; text-align:center; background:#fff; border:1px solid #e5e7eb; border-radius:22px; box-shadow:0 10px 34px rgba(15,23,42,.08); display:flex; flex-direction:column; align-items:center; justify-content:center; }
        .srma-empty-icon { width:86px; height:86px; margin:0 auto 28px; display:flex; align-items:center; justify-content:center; border-radius:22px; background:#eef4fb; color:#244a73; font-size:30px; font-weight:800; }
        .srma-empty-title { margin:0 0 20px; font-size:42px; font-weight:800; letter-spacing:-0.02em; }
        .srma-empty-description { max-width:900px; margin:0 auto 30px; font-size:22px; line-height:1.72; color:#4b5563; }
        .srma-empty-message { margin-bottom:26px; font-size:21px; font-weight:700; }
        .srma-primary-action { padding:16px 34px; font-size:20px; font-weight:800; border-radius:11px; }
        .srma-empty-hint { margin:24px 0 0; font-size:17px; color:#6b7280; }
        .srma-project-picker { max-width:1100px; margin:28px auto; font-size:18px; }
        .srma-wizard-wrap { max-width:1320px; margin:20px auto 40px; }
        .srma-wizard-heading { margin-bottom:26px; }
        .srma-wizard-heading h2 { margin:0 0 10px; font-size:38px; font-weight:800; letter-spacing:-0.02em; }
        .srma-wizard-heading p { margin:0; color:#64748b; font-size:20px; line-height:1.6; }
        .srma-wizard-progress { display:grid; grid-template-columns:repeat(5,1fr); gap:10px; margin:0 0 26px; }
        .srma-wizard-step { position:relative; min-width:0; padding:16px 14px; border-radius:12px; background:#f1f5f9; color:#64748b; font-size:19px; font-weight:800; text-align:center; }
        .srma-wizard-step.active { background:#2474a8; color:#fff; box-shadow:0 4px 14px rgba(36,116,168,.18); }
        .srma-wizard-step.done { background:#e6f2fa; color:#1f5f8b; }
        .srma-wizard-card { background:#fff; border:1px solid #e2e8f0; border-radius:20px; box-shadow:0 10px 32px rgba(15,23,42,.07); padding:46px 54px; min-height:690px; display:flex; flex-direction:column; }
        .srma-wizard-kicker { color:#2474a8; font-size:17px; font-weight:800; letter-spacing:.04em; text-transform:uppercase; margin-bottom:7px; }
        .srma-wizard-title { margin:0 0 10px; font-size:34px; font-weight:800; letter-spacing:-0.015em; }
        .srma-wizard-subtitle { margin:0 0 32px; color:#64748b; font-size:20px; line-height:1.65; }
        .srma-form-grid { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:10px 28px; }
        .srma-form-grid .form-group, .srma-form-grid .shiny-input-container { width:100% !important; max-width:none !important; }
        .srma-form-full { grid-column:1 / -1; }
        .srma-wizard-card textarea.form-control { min-height:154px; line-height:1.6; }
        .srma-wizard-card label { font-weight:750; font-size:20px; color:#27364a; margin-bottom:10px; }
        .srma-wizard-card .form-control, .srma-wizard-card .form-select { border-color:#cbd5e1; border-radius:10px; font-size:19px; min-height:52px; padding:12px 15px; }
        .srma-required { color:#b42318; font-weight:800; }
        .srma-field-help { margin:0 0 16px; color:#64748b; font-size:17px; line-height:1.55; }
        .srma-field-error { margin:-2px 0 16px; color:#b42318; font-size:17px; font-weight:800; }
        .srma-wizard-card .form-control.srma-invalid, .srma-wizard-card .form-select.srma-invalid { border-color:#dc2626; }
        .srma-wizard-card details { margin-top:12px; border-top:1px solid #e5e7eb; padding-top:14px; }
        .srma-wizard-card details summary { cursor:pointer; color:#475569; font-weight:800; font-size:18px; }
        .srma-wizard-footer { display:flex; align-items:center; justify-content:space-between; gap:12px; margin-top:auto; padding-top:24px; border-top:1px solid #e5e7eb; }
        .srma-wizard-footer-right { display:flex; gap:10px; margin-left:auto; }
        .srma-wizard-footer .btn { min-width:150px; min-height:52px; padding:12px 24px; border-radius:10px; font-size:19px; font-weight:800; }
        .srma-summary-section { margin-top:22px; }
        .srma-summary-section:first-of-type { margin-top:8px; }
        .srma-summary-section h4 { margin:0 0 14px; font-size:25px; font-weight:800; color:#1f3b57; }
        .srma-summary-grid { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:14px 18px; width:100%; }
        .srma-summary-item { padding:14px 16px; border:1px solid #e2e8f0; border-radius:10px; background:#f8fafc; }
        .srma-summary-item.full { grid-column:1 / -1; }
        .srma-summary-label { display:block; color:#64748b; font-size:15px; font-weight:800; text-transform:uppercase; letter-spacing:.04em; margin-bottom:7px; }
        .srma-summary-value { white-space:pre-wrap; color:#1f2937; line-height:1.65; font-size:19px; }
        .srma-review-note { margin-top:24px; padding:18px 20px; border-radius:12px; background:#eef6fb; color:#31556f; font-size:18px; line-height:1.65; }
        .srma-primary-nav { display:flex; flex-wrap:wrap; gap:6px; align-items:center; margin:4px 0 10px; padding:10px 0 14px; border-bottom:1px solid #dbe4ee; }
        .srma-nav-btn { appearance:none; border:1px solid transparent; background:transparent; color:#165d8c; font-weight:500; font-size:24px; line-height:1.15; padding:12px 13px; border-radius:11px; cursor:pointer; transition:all .15s ease; }
        .srma-nav-btn:hover:not(:disabled) { color:#0f4c74; background:#eaf4fb; border-color:#d5e8f5; }
        .srma-nav-btn.active { color:#fff; background:#2474a8; border-color:#2474a8; font-weight:700; box-shadow:0 4px 14px rgba(36,116,168,.18); }
        .srma-nav-btn:disabled { color:#9aa8b6; cursor:not-allowed; opacity:.72; }
        .srma-secondary-nav { display:flex; flex-wrap:wrap; gap:9px; align-items:center; margin:2px 0 16px; min-height:46px; }
        .srma-subnav-btn { appearance:none; border:1px solid #d7e5ef; background:#f7fbfe; color:#315f7d; font-weight:600; font-size:17px; padding:10px 15px; border-radius:999px; cursor:pointer; transition:all .15s ease; }
        .srma-subnav-btn:hover:not(:disabled) { background:#eaf4fb; color:#174f73; }
        .srma-subnav-btn.active { background:#dceef9; border-color:#a9d2ea; color:#114f78; font-weight:700; }
        .srma-subnav-btn:disabled { color:#9aa8b6; background:#f5f7f9; border-color:#e5e9ed; cursor:not-allowed; }
        .srma-internal-tabs > .tabbable > .nav-tabs { display:none !important; }
        .srma-internal-tabs > .tabbable > .tab-content { border:1px solid #e5e7eb; border-radius:14px; padding:30px; min-height:calc(100vh - 245px); background:#fff; }
        .srma-nav-hint { color:#7a8897; font-size:16px; margin:2px 0 14px; }
        .srma-dashboard { max-width:1320px; margin:0 auto; }
        .srma-dashboard-heading { display:flex; align-items:flex-end; justify-content:space-between; gap:20px; margin:2px 0 24px; }
        .srma-dashboard-heading h2 { margin:0 0 6px; font-size:34px; font-weight:750; letter-spacing:-0.02em; color:#172b3f; }
        .srma-dashboard-heading p { margin:0; color:#64748b; font-size:18px; line-height:1.55; }

        .srma-context-bar { display:flex; flex-wrap:wrap; align-items:center; gap:8px 24px; padding:10px 16px; margin:0 0 16px; border:1px solid #dfe7ef; border-radius:12px; background:#f8fbfe; }
        .srma-context-item { display:flex; align-items:baseline; gap:8px; min-width:0; }
        .srma-context-key { font-size:12px; font-weight:600; text-transform:uppercase; letter-spacing:.04em; color:#6b7f93; }
        .srma-context-value { font-size:15px; color:#1f3347; overflow-wrap:anywhere; }
        .srma-context-title { font-weight:600; }
        .srma-context-badge { font-size:12px; padding:2px 8px; border-radius:999px; background:#e6f4ea; color:#1e6b34; }
        .srma-context-change { margin-left:auto; }
        .srma-inline-approval { margin:12px 0; padding:14px 16px; border:1px solid #c9dcef; border-left:4px solid #2f6fa8; border-radius:10px; background:#f5f9fd; }
        .srma-inline-approval .btn { margin-right:8px; }
        .srma-inline-status { margin:12px 0; padding:10px 14px; border-radius:10px; background:#fff4e5; color:#7a4b00; }
        .srma-inline-status.ok { background:#e6f4ea; color:#1e6b34; }
        .srma-summary-list { display:grid; grid-template-columns:max-content 1fr; gap:6px 16px; margin:12px 0; }
        .srma-summary-list dt { font-weight:600; color:#3a5168; }
        .srma-summary-list dd { margin:0; color:#1f3347; overflow-wrap:anywhere; }
        .srma-details { margin:8px 0 14px; }
        .srma-details summary { cursor:pointer; color:#4f6780; font-size:13px; }
        .srma-details pre { max-height:320px; overflow:auto; font-size:12px; margin-top:6px; }
        .srma-step { margin:0 0 18px; padding:16px 18px; border:1px solid #dfe7ef; border-radius:12px; background:#fff; }
        .srma-step-head { display:flex; align-items:center; gap:10px; margin-bottom:6px; }
        .srma-step-head h4 { margin:0; font-size:17px; }
        .srma-step-num { display:inline-flex; align-items:center; justify-content:center; width:26px; height:26px; border-radius:50%; background:#2f6fa8; color:#fff; font-weight:600; font-size:14px; }
        .srma-step-hint { color:#5b6f83; margin:0 0 10px; }
        .srma-step-banner { display:flex; flex-wrap:wrap; gap:4px 12px; padding:12px 16px; margin:0 0 16px; border-radius:10px; background:#eaf2fb; color:#1f3347; }
        .srma-step-banner.done { background:#e6f4ea; color:#1e6b34; }
        .srma-approval-list { list-style:none; padding:0; margin:8px 0 0; }
        .srma-approval-list li { display:flex; justify-content:space-between; align-items:center; gap:12px; padding:8px 0; border-top:1px solid #e5ecf3; }
        .srma-dashboard-selector-actions { display:flex; gap:10px; align-items:flex-end; }
        .srma-dashboard-selector-actions .btn { flex:1 1 auto; }
        .srma-delete-warning { margin:14px 0; padding:14px 16px; border-radius:10px; background:#fff4f4; border:1px solid #fecaca; color:#8b1e1e; line-height:1.55; }
.srma-dashboard-selector { display:grid; grid-template-columns:minmax(0,1fr) 230px auto; gap:16px; align-items:end; padding:22px 24px; margin-bottom:22px; border:1px solid #dfe7ef; border-radius:16px; background:#f8fbfe; }
        .srma-dashboard-selector .form-group, .srma-dashboard-selector .shiny-input-container { width:100% !important; margin-bottom:0 !important; }
        .srma-dashboard-selector label { font-size:16px; font-weight:600; color:#3a5168; margin-bottom:7px; }
        .srma-dashboard-selector .form-control, .srma-dashboard-selector .form-select { min-height:48px; font-size:17px; border-radius:9px; }
        .srma-dashboard-selector .btn { min-height:48px; padding:10px 18px; border-radius:9px; font-size:16px; font-weight:600; white-space:nowrap; }
        .srma-dashboard-cards { display:grid; grid-template-columns:repeat(3,minmax(0,1fr)); gap:18px; margin-bottom:22px; }
        .srma-dashboard-card { min-height:190px; padding:24px 26px; border:1px solid #e0e7ef; border-radius:16px; background:#fff; box-shadow:0 6px 22px rgba(15,23,42,.045); display:flex; flex-direction:column; }
        .srma-dashboard-card.accent { background:linear-gradient(145deg,#f7fbfe,#edf6fc); border-color:#cfe5f4; }
        .srma-card-eyebrow { color:#5b7188; font-size:14px; font-weight:700; text-transform:uppercase; letter-spacing:.055em; margin-bottom:10px; }
        .srma-card-value { color:#17344e; font-size:29px; line-height:1.15; font-weight:750; letter-spacing:-0.015em; margin-bottom:10px; }
        .srma-card-text { color:#617286; font-size:16px; line-height:1.55; margin:0 0 16px; }
        .srma-card-action { margin-top:auto; align-self:flex-start; min-height:44px; padding:9px 17px; border-radius:9px; font-size:16px; font-weight:650; }
        .srma-attention-number { font-size:42px; line-height:1; font-weight:750; color:#9a4a11; margin:2px 0 9px; }
        .srma-attention-number.clear { color:#28734f; }
        .srma-dashboard-panel { margin-top:20px; padding:26px; border:1px solid #e0e7ef; border-radius:16px; background:#fff; }
        .srma-dashboard-panel h3 { margin:0 0 8px; font-size:24px; font-weight:700; color:#203b54; }
        .srma-dashboard-panel > p { margin:0 0 22px; color:#6b7b8c; font-size:16px; }
        .srma-workflow-map { display:grid; grid-template-columns:repeat(7,minmax(0,1fr)); gap:8px; align-items:stretch; }
        .srma-workflow-node { position:relative; padding:18px 12px; min-height:104px; border:1px solid #e1e7ed; border-radius:12px; background:#f8fafc; text-align:center; display:flex; flex-direction:column; align-items:center; justify-content:center; }
        .srma-workflow-node .dot { width:14px; height:14px; border-radius:50%; margin-bottom:10px; background:#cbd5e1; }
        .srma-workflow-node .label { color:#506176; font-size:15px; line-height:1.3; font-weight:600; }
        .srma-workflow-node.complete { background:#f0f8f4; border-color:#cfe6d8; }
        .srma-workflow-node.complete .dot { background:#3c8b61; }
        .srma-workflow-node.complete .label { color:#326b4d; }
        .srma-workflow-node.current { background:#edf6fc; border-color:#acd4eb; box-shadow:0 4px 14px rgba(36,116,168,.08); }
        .srma-workflow-node.current .dot { background:#2474a8; }
        .srma-workflow-node.current .label { color:#165d8c; font-weight:700; }
        .srma-workflow-node.upcoming { opacity:.82; }
        .srma-activity-list { list-style:none; margin:0; padding:0; }
        .srma-activity-list li { padding:12px 0; border-bottom:1px solid #edf1f5; color:#495c70; font-size:16px; line-height:1.45; }
        .srma-activity-list li:last-child { border-bottom:0; }
        .srma-activity-state { display:inline-block; min-width:86px; margin-right:10px; color:#587087; font-weight:700; }
        .srma-human-wrap { max-width:1120px; margin:0 auto; }
        .srma-human-heading { margin:2px 0 26px; }
        .srma-human-heading h2 { margin:0 0 8px; font-size:34px; font-weight:750; color:#172b3f; letter-spacing:-0.02em; }
        .srma-human-heading p { margin:0; color:#64748b; font-size:18px; line-height:1.6; }
        .srma-human-summary { display:flex; align-items:center; gap:12px; margin:0 0 20px; padding:15px 18px; border-radius:12px; background:#eef6fb; color:#31556f; font-size:17px; }
        .srma-human-summary strong { font-size:20px; color:#164f75; }
        .srma-human-card { margin:0 0 20px; padding:26px 28px; border:1px solid #dfe7ef; border-radius:16px; background:#fff; box-shadow:0 6px 22px rgba(15,23,42,.045); }
        .srma-human-card-head { display:flex; align-items:flex-start; justify-content:space-between; gap:18px; margin-bottom:14px; }
        .srma-human-card-title { color:#17344e; font-size:25px; line-height:1.2; font-weight:750; margin-bottom:7px; }
        .srma-human-card-description { margin:0; color:#617286; font-size:17px; line-height:1.6; }
        .srma-human-badge { flex:0 0 auto; padding:7px 11px; border-radius:999px; background:#fff2df; color:#8a4b13; font-size:13px; font-weight:750; }
        .srma-human-applies { margin:0 0 20px; padding:11px 13px; border-radius:9px; background:#f7f9fc; color:#566a7d; font-size:15px; }
        .srma-human-card .control-label { font-size:17px; font-weight:650; color:#27364a; margin-bottom:8px; }
        .srma-human-card .radio-inline { font-size:17px; margin-right:24px; }
        .srma-human-card textarea.form-control { min-height:112px; font-size:16px; line-height:1.55; }
        .srma-human-card-actions { display:flex; justify-content:flex-end; padding-top:4px; }
        /* Every checkbox stands out (confirmations, filters): green ring, green when ticked. */
        input[type=checkbox] { outline:2px solid #1e8e3e; outline-offset:1px; border-radius:3px; accent-color:#1e8e3e; cursor:pointer; }
        input[type=checkbox]:focus-visible { outline-width:3px; }
        .srma-human-card-actions .btn { min-height:46px; padding:10px 20px; border-radius:9px; font-size:16px; font-weight:650; }
        .srma-protocol-card .shiny-options-group { margin-bottom:8px; }
        .srma-protocol-panel { margin-top:10px; }
        .srma-protocol-guidance { margin-top:14px; padding:14px 16px; border-radius:10px; line-height:1.55; font-size:15px; }
        .srma-protocol-guidance-ok { background:#eef8f1; border:1px solid #b9dfc4; color:#245c34; }
        .srma-protocol-guidance-warn { background:#fff8e8; border:1px solid #efd79a; color:#795600; }
        .srma-protocol-guidance-block { background:#fff1f1; border:1px solid #efb8b8; color:#8a2525; }
        .srma-human-details { margin-top:22px; border-top:1px solid #e5e7eb; padding-top:20px; }
        .srma-human-details summary { cursor:pointer; color:#315f7d; font-size:17px; font-weight:650; }
        .srma-human-details-body { margin-top:18px; padding:20px; border-radius:12px; background:#f8fafc; }
        .srma-human-complete { padding:30px; border:1px solid #cfe6d8; border-radius:16px; background:#f0f8f4; color:#326b4d; }
        .srma-human-complete h3 { margin:0 0 8px; font-size:24px; }
        .srma-human-fallback { margin-top:18px; padding:16px 18px; border:1px solid #e2e8f0; border-radius:12px; background:#f8fafc; }
        .srma-review-record { margin-top:24px; padding:26px 28px; border:1px solid #dfe7ef; border-radius:16px; background:#fff; box-shadow:0 6px 22px rgba(15,23,42,.04); }
        .srma-review-record h3 { margin:0 0 8px; font-size:26px; color:#17344e; font-weight:750; }
        .srma-review-record > p { margin:0 0 18px; color:#64748b; font-size:16px; }
        .srma-record-grid { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:14px; margin-bottom:18px; }
        .srma-record-card { padding:18px; border:1px solid #e2e8f0; border-radius:12px; background:#f8fafc; }
        .srma-record-card h4 { margin:0 0 10px; font-size:19px; color:#21425d; font-weight:700; }
        .srma-record-meta { color:#64748b; font-size:14px; margin-bottom:10px; }
        .srma-record-rationale { white-space:pre-wrap; margin:0; color:#334155; font-size:15px; line-height:1.55; }
        .srma-prospero-panel { margin-top:18px; padding:18px; border:1px solid #cfe0ec; border-radius:12px; background:#f7fbfe; }
        .srma-prospero-panel h4 { margin:0 0 8px; font-size:20px; color:#174f75; font-weight:750; }
        .srma-prospero-metrics { display:flex; flex-wrap:wrap; gap:10px; margin:14px 0; }
        .srma-prospero-metric { padding:9px 12px; border-radius:9px; background:#fff; border:1px solid #dbe7ef; font-size:14px; color:#425b70; }
        .srma-prospero-required { margin:14px 0 0; padding-left:20px; color:#475569; }
        .srma-prospero-required li { margin:6px 0; line-height:1.45; }
        .srma-prospero-actions { display:flex; flex-wrap:wrap; gap:10px; align-items:center; margin-top:16px; }
        .srma-prospero-link { display:inline-flex; align-items:center; min-height:42px; padding:8px 14px; border:1px solid #0d6efd; border-radius:8px; color:#0d6efd; text-decoration:none; font-weight:650; background:#fff; }
        .srma-info { margin:14px 0; padding:14px 16px; border-radius:10px; line-height:1.5; }
        .srma-search-status { display:flex; align-items:flex-start; gap:10px; margin:10px 0 18px; padding:12px 14px; border:1px solid #d7e0e8; border-radius:10px; font-size:15px; line-height:1.45; font-weight:650; }
        .srma-search-status::before { content:''; flex:0 0 10px; width:10px; height:10px; margin-top:5px; border-radius:50%; background:#94a3b8; }
        .srma-search-status.status-running { background:#eef6ff; border-color:#a9cef2; color:#15558a; }
        .srma-search-status.status-running::before { background:#2474a8; box-shadow:0 0 0 4px rgba(36,116,168,.10); }
        .srma-search-status.status-complete { background:#eef8f1; border-color:#b9dfc4; color:#245c34; }
        .srma-search-status.status-complete::before { background:#3c8b61; box-shadow:0 0 0 4px rgba(60,139,97,.10); }
        .srma-search-status.status-action { background:#fff8e8; border-color:#efd79a; color:#795600; }
        .srma-search-status.status-action::before { background:#d39a22; box-shadow:0 0 0 4px rgba(211,154,34,.10); }
        .srma-search-status.status-failed { background:#fff1f1; border-color:#efb8b8; color:#8a2525; }
        .srma-search-status.status-failed::before { background:#c84b4b; box-shadow:0 0 0 4px rgba(200,75,75,.10); }
        .srma-search-status.status-idle { background:#f8fafc; border-color:#e2e8f0; color:#64748b; font-weight:500; }
        .srma-handoff { margin:18px 0 22px; padding:16px; border:1px solid #dbe5ee; border-radius:12px; background:#fbfdff; }
        .srma-handoff h4 { margin:0 0 6px; font-size:18px; }
        .srma-handoff-intro { margin:0 0 14px; color:#64748b; }
        .srma-handoff-grid { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:10px; }
        .srma-handoff-step { min-height:118px; padding:12px; border:1px solid #dbe5ee; border-radius:10px; background:#fff; }
        .srma-handoff-step.complete { background:#f0f9f3; border-color:#b9dfc4; }
        .srma-handoff-step.running { background:#eef6ff; border-color:#a9cef2; }
        .srma-handoff-step.action { background:#fff8e8; border-color:#efd79a; }
        .srma-handoff-step.failed { background:#fff1f1; border-color:#efb8b8; }
        .srma-handoff-step.pending { background:#f8fafc; border-color:#e2e8f0; }
        .srma-handoff-step-head { display:flex; align-items:center; justify-content:space-between; gap:8px; margin-bottom:8px; }
        .srma-handoff-step-title { font-weight:750; color:#243746; }
        .srma-handoff-badge { display:inline-flex; align-items:center; min-height:24px; padding:2px 8px; border-radius:999px; font-size:12px; font-weight:750; letter-spacing:.01em; background:#e2e8f0; color:#475569; }
        .srma-handoff-step.complete .srma-handoff-badge { background:#d9f0df; color:#245c34; }
        .srma-handoff-step.running .srma-handoff-badge { background:#d9ebfb; color:#15558a; }
        .srma-badge-spin { width:11px; height:11px; margin-right:6px; border:2px solid #a9cef2; border-top-color:#15558a; border-radius:50%; animation:srma-spin .8s linear infinite; }
        .srma-handoff-step.action .srma-handoff-badge { background:#f8e8bc; color:#795600; }
        .srma-handoff-step.failed .srma-handoff-badge { background:#f5d6d6; color:#8a2525; }
        .srma-handoff-step p { margin:0; color:#566575; line-height:1.42; }
        .srma-handoff-next { margin-top:14px; padding:14px; border-radius:10px; border:1px solid #b9dfc4; background:#eef8f1; color:#245c34; }
        .srma-handoff-next strong { display:block; margin-bottom:4px; font-size:15px; }
        .srma-handoff-next .btn { margin-top:10px; }
        .srma-handoff-guidance { margin-top:14px; padding:12px 14px; border-radius:10px; border:1px solid #dbe5ee; background:#fff; color:#475569; }
        .srma-handoff-guidance strong { color:#243746; }
        .srma-search-action[disabled], .srma-search-action.disabled { opacity:.48; cursor:not-allowed; pointer-events:none; }
        .srma-search-action.srma-btn-done { opacity:1; background:#e9ecef; color:#5f6b76; border-color:#ced4da; }
        .srma-search-next { margin-top:16px; }
        .srma-results-library { margin:10px 0 24px; }
        .srma-results-header { margin-bottom:14px; padding:16px; border:1px solid #dbe5ee; border-radius:12px; background:#fbfdff; }
        .srma-results-header h3 { margin:0 0 6px; }
        .srma-results-header p { margin:0; color:#64748b; line-height:1.5; }
        .srma-results-summary { display:flex; flex-wrap:wrap; gap:10px; margin:14px 0; }
        .srma-results-metric { min-width:150px; padding:10px 12px; border:1px solid #dbe5ee; border-radius:10px; background:#fff; }
        .srma-results-metric strong { display:block; font-size:20px; line-height:1.1; color:#243746; }
        .srma-results-metric span { display:block; margin-top:3px; font-size:12px; color:#64748b; }
        .srma-results-current { margin:12px 0; padding:10px 12px; border-radius:10px; background:#eef6ff; border:1px solid #a9cef2; color:#15558a; }
        .srma-results-empty { padding:16px; border:1px dashed #cbd5e1; border-radius:10px; color:#64748b; background:#f8fafc; }
        .srma-results-actions { display:flex; flex-wrap:wrap; gap:10px; align-items:end; margin-top:16px; }
        .srma-results-actions .form-group { margin-bottom:0; min-width:360px; flex:1 1 520px; }
        .srma-results-help { margin-top:10px; color:#64748b; font-size:13px; }
        .srma-export-pending { margin:4px 0 10px; padding:10px 12px; border:1px solid #f0c36d; border-radius:8px; background:#fff8e6; color:#6b4a00; }
        .srma-saved-exports { margin:14px 0 10px; padding:12px 14px; border:1px solid #d6e2ec; border-radius:10px; background:#f8fbfd; }
        .srma-saved-exports-table { margin:8px 0 0; width:100%; }
        .srma-saved-exports-table th, .srma-saved-exports-table td { padding:4px 8px; }
        .srma-export-saved td:nth-child(2) { color:#245c34; font-weight:600; }
        .srma-export-missing td:nth-child(2) { color:#8a5a00; font-weight:600; }
        .srma-pubmed-files-note { margin-top:12px; padding:12px 14px; border:1px solid #b9dfc4; border-radius:10px; background:#f0f9f3; color:#245c34; }
        .srma-pubmed-files-note .btn { margin-top:8px; }
        .srma-info-blue { background:#eef7ff; border:1px solid #c9e2f7; color:#284f6d; }
        .srma-info-amber { background:#fff8e8; border:1px solid #f1ddb0; color:#6d5420; }
        .srma-canonical-launcher { max-width:1120px; margin:24px auto 0; }
        .srma-summary-label-row { display:flex; align-items:center; justify-content:space-between; gap:10px; margin-bottom:7px; }
        .srma-summary-label-row .srma-summary-label { margin-bottom:0; }
        .srma-inline-edit { padding:3px 10px; min-height:30px; border-radius:7px; font-size:13px; font-weight:700; }
        .srma-job-progress { margin-top:14px; }
        .srma-job-progress-head { display:flex; align-items:center; justify-content:space-between; gap:14px; margin-bottom:7px; color:#31556f; font-size:15px; }
        .srma-job-progress-track { width:100%; height:12px; overflow:hidden; border-radius:999px; background:#dce8f1; }
        .srma-job-progress-bar { position:relative; height:100%; border-radius:999px; background:#2474a8; transition:width .35s ease; overflow:hidden; }
        .srma-job-progress-bar.active::after { content:''; position:absolute; inset:0; width:45%; transform:translateX(-130%); background:linear-gradient(90deg,transparent,rgba(255,255,255,.5),transparent); animation:srma-progress-sweep 1.25s linear infinite; }
        @keyframes srma-progress-sweep { to { transform:translateX(300%); } }
        @media (max-width: 980px) {
          .srma-dashboard-selector { grid-template-columns:1fr 1fr; }
          .srma-dashboard-selector-actions { grid-column:1 / -1; }
          .srma-dashboard-selector .btn { grid-column:1 / -1; justify-self:start; }
          .srma-dashboard-cards { grid-template-columns:1fr; }
          .srma-workflow-map { grid-template-columns:repeat(2,minmax(0,1fr)); }
          .srma-handoff-grid { grid-template-columns:repeat(2,minmax(0,1fr)); }
        }
        @media (max-width: 768px) {

          .srma-handoff-grid { grid-template-columns:1fr; }
          .srma-shell { padding:16px 12px 32px; }
          .srma-header { display:block; }
          .srma-identity { text-align:left; margin-top:14px; }
          .srma-empty-state { margin:24px auto; padding:32px 22px; }
          .tab-content { padding:16px; }
          .srma-wizard-progress { grid-template-columns:1fr; }
          .srma-wizard-step { text-align:left; }
          .srma-wizard-card { padding:22px 18px; }
          .srma-form-grid, .srma-summary-grid, .srma-record-grid { grid-template-columns:1fr; }
          .srma-form-full, .srma-summary-item.full { grid-column:1; }
          .srma-wizard-footer { align-items:stretch; flex-direction:column; }
          .srma-wizard-footer-right { width:100%; margin-left:0; }
          .srma-wizard-footer .btn { flex:1; }
          .srma-primary-nav { gap:6px; }
          .srma-nav-btn { flex:1 1 calc(50% - 6px); text-align:center; }
          .srma-secondary-nav { gap:6px; }
          .srma-subnav-btn { flex:1 1 auto; }
          .srma-internal-tabs > .tabbable > .tab-content { padding:16px; min-height:520px; }
          .srma-brand h1 { font-size:30px; }
          .srma-brand p { font-size:16px; }
          .srma-empty-state { min-height:520px; padding:38px 24px; }
          .srma-empty-title { font-size:32px; }
          .srma-empty-description { font-size:18px; }
          .srma-nav-btn { font-size:18px; padding:10px 9px; }
          .srma-subnav-btn { font-size:15px; }
          .srma-wizard-heading h2 { font-size:31px; }
          .srma-wizard-heading p { font-size:17px; }
          .srma-wizard-step { font-size:17px; }
          .srma-wizard-title { font-size:29px; }
          .srma-wizard-subtitle { font-size:17px; }
          .srma-wizard-card label { font-size:18px; }
          .srma-wizard-card .form-control, .srma-wizard-card .form-select { font-size:17px; }
          .srma-wizard-footer .btn { font-size:17px; }
          .srma-dashboard-heading { display:block; }
          .srma-dashboard-heading h2 { font-size:29px; }
          .srma-dashboard-selector { grid-template-columns:1fr; padding:18px; }
          .srma-dashboard-selector .btn { grid-column:auto; width:100%; }
          .srma-dashboard-selector-actions { width:100%; flex-direction:column; }
          .srma-dashboard-selector-actions .btn { width:100%; }
          .srma-dashboard-card { min-height:160px; }
          .srma-workflow-map { grid-template-columns:1fr; }

        }
      "))
    ),
    # Shown while the server works for more than a moment (Shiny marks the page
    # shiny-busy), so a slow screen never looks frozen. Short polls stay hidden.
    # A moving bar and the elapsed time show it is still working; after 8 s a
    # note says the wait is expected (2026-12-23).
    shiny::tags$style(shiny::HTML("
      .srma-busy { position:fixed; top:0; left:50%; transform:translateX(-50%); z-index:2000; display:none;
        align-items:center; gap:10px; background:#1f5f8b; color:#fff; padding:9px 20px 13px; border-radius:0 0 12px 12px;
        font-weight:600; font-size:16px; box-shadow:0 6px 18px rgba(15,23,42,.18); max-width:92vw; overflow:hidden; }
      html.shiny-busy .srma-busy { display:flex; opacity:0; animation:srma-busy-in .2s ease 1.5s forwards; }
      .srma-busy-dot { width:15px; height:15px; flex:none; border:2px solid rgba(255,255,255,.4); border-top-color:#fff;
        border-radius:50%; animation:srma-spin .8s linear infinite; }
      .srma-busy-long { display:none; font-weight:500; }
      html.srma-busy-slow .srma-busy-short { display:none; }
      html.srma-busy-slow .srma-busy-long { display:inline; }
      .srma-busy-time { font-variant-numeric:tabular-nums; opacity:.85; font-weight:500; }
      .srma-busy-bar { position:absolute; left:0; right:0; bottom:0; height:4px; background:rgba(255,255,255,.25); overflow:hidden; }
      .srma-busy-bar::after { content:''; position:absolute; top:0; bottom:0; width:35%; background:#fff;
        border-radius:2px; animation:srma-slide 1.4s ease-in-out infinite; }
      .action-button.srma-clicked { pointer-events:none; opacity:.7; }
      .action-button.srma-clicked::after { content:''; display:inline-block; width:12px; height:12px; margin-left:8px;
        vertical-align:-1px; border:2px solid currentColor; border-top-color:transparent; border-radius:50%;
        animation:srma-spin .8s linear infinite; }
      .srma-running { display:flex; gap:12px; align-items:flex-start; background:#eef6ff; border:1px solid #a9cef2;
        color:#15558a; border-radius:8px; padding:10px 14px; margin:8px 0 12px; }
      .srma-running p { margin:2px 0 0; color:#1f2937; }
      .srma-running-dot { width:18px; height:18px; flex:none; margin-top:2px; border:3px solid #a9cef2;
        border-top-color:#2474a8; border-radius:50%; animation:srma-spin .8s linear infinite; }
      @keyframes srma-busy-in { to { opacity:1; } }
      @keyframes srma-spin { to { transform:rotate(360deg); } }
      @keyframes srma-slide { from { left:-35%; } to { left:100%; } }
    ")),
    shiny::div(class = "srma-busy", role = "status", `aria-live` = "polite",
      shiny::span(class = "srma-busy-dot"),
      shiny::span(class = "srma-busy-short", "Working... please wait"),
      shiny::span(class = "srma-busy-long", "This is taking a while. Please keep this page open; you do not need to click again."),
      shiny::span(class = "srma-busy-time", `data-srma-no-i18n` = "true"),
      shiny::span(class = "srma-busy-bar")),
    # One click is enough: a pressed button waits (circle, not clickable) until
    # the server is done; it is released after 1.5 s when nothing started.
    shiny::tags$script(shiny::HTML("(function(){var start=0,timer=null,busy=false,clickAt=0;
      var root=document.documentElement;
      function clock(){var s=Math.floor((Date.now()-start)/1000),el=document.querySelector('.srma-busy-time');
        if(el)el.textContent=Math.floor(s/60)+':'+('0'+(s%60)).slice(-2);
        if(s>=8)root.classList.add('srma-busy-slow');}
      function release(){var b=document.querySelectorAll('.srma-clicked');for(var i=0;i<b.length;i++){
        b[i].classList.remove('srma-clicked');if(b[i].getAttribute('data-srma-held')){b[i].disabled=false;b[i].removeAttribute('data-srma-held');}}}
      document.addEventListener('click',function(ev){var b=ev.target&&ev.target.closest?ev.target.closest('.action-button'):null;
        if(!b)return;if(b.classList.contains('srma-clicked')){ev.preventDefault();ev.stopImmediatePropagation();return;}
        clickAt=Date.now();setTimeout(function(){b.classList.add('srma-clicked');if(b.tagName==='BUTTON'&&!b.disabled){b.disabled=true;b.setAttribute('data-srma-held','1');}},0);
        setTimeout(function(){if(!busy&&Date.now()-clickAt>=1400)release();},1500);},true);
      function on(){if(!window.jQuery){return setTimeout(on,100);}
        jQuery(document).on('shiny:busy',function(){if(busy)return;busy=true;start=Date.now();clock();timer=setInterval(clock,1000);});
        jQuery(document).on('shiny:idle',function(){busy=false;clearInterval(timer);root.classList.remove('srma-busy-slow');release();});}
      on();})();")),
    shiny::div(
      class = "srma-shell",
      shiny::div(
        class = "srma-header",
        shiny::div(
          class = "srma-brand",
          shiny::h1("JS SR-MA Toolkit"),
          shiny::p("Systematic review and meta-analysis workspace")
        ),
        shiny::div(class = "srma-identity", web_i18n_switch(), shiny::uiOutput("identity_ui"))
      ),
      # Shown only while the screen is in Korean: what is typed is still used
      # as English (searches, protocol, manuscript).
      shiny::div(class = "srma-english-input", id = "srma-english-input", role = "note",
        "Please write all entries in English: research topics, plan edits, screening notes and comments. Searches, protocols and manuscripts are produced in English."),
      shiny::div(class = "srma-notice", id = "srma-notice", shiny::textOutput("notice")),
      shiny::tags$script(shiny::HTML("(function(){function reg(){if(!window.Shiny||!Shiny.addCustomMessageHandler)return false;Shiny.addCustomMessageHandler('srma_notice_kind',function(k){var el=document.getElementById('srma-notice');if(!el)return;el.classList.remove('error','info');if(k==='error'||k==='info')el.classList.add(k);});return true;}if(!reg()){if(window.jQuery)jQuery(document).on('shiny:connected',reg);}})();")),
      shiny::uiOutput("workspace_ui")
    )
  )
  server <- function(input, output, session) {
    con <- web_db(settings)
    session$onSessionEnded(function() DBI::dbDisconnect(con))
    token <- shiny::reactiveVal(NULL); notice <- shiny::reactiveVal(""); notice_error <- shiny::reactiveVal("")
    refresh <- shiny::reactiveVal(0L); editing <- shiny::reactiveVal(NULL)
    draft_review <- shiny::reactiveVal(NULL)
    nav_section <- shiny::reactiveVal("dashboard")
    project_available <- shiny::reactiveVal(FALSE)
    pending_project_selection <- shiny::reactiveVal(NULL)
    # Reviews archived in this session. Until the selectors move to another
    # review, pending polls for an archived review are skipped quietly instead
    # of surfacing "This project is not accessible." over the archive notice.
    archived_project_ids <- shiny::reactiveVal(character())
    pending_version_selection <- shiny::reactiveVal(NULL)
    seed_handoff <- shiny::reactiveVal(NULL)
    delete_review_target <- shiny::reactiveVal(NULL)
    wizard_step <- shiny::reactiveVal(1L)
    wizard_errors <- shiny::reactiveVal(character())
    wizard_values <- shiny::reactiveValues(
      workspace = NULL,
      title = "",
      topic = "",
      canonical_id = paste0("review-", substr(web_id(), 1, 12)),
      investigator = "",
      framework = "PICO",
      question = "",
      population = "",
      intervention = "",
      comparator = "",
      primary = "",
      secondary = "",
      designs = "",
      inclusion = "",
      exclusion = "",
      reason = "",
      language = "",
      databases = character(),
      inception = TRUE,
      start_date = "",
      end_date = ""
    )
    csrf <- web_secret()
    upload_root <- NULL

    # Local development authentication is intentionally zero-touch. When both
    # development mode and the explicit test identity provider are enabled, the
    # server issues a local-only opaque session internally. No browser-visible
    # session key is required. Beta and production authentication are unchanged.
    issue_local_dev_session <- function() {
      web_assert(isTRUE(auto_dev_session), "Local development sign-in is disabled.", "UNAUTHENTICATED")
      web_local_identity(con)
      linked <- web_query(
        con,
        "SELECT user_id FROM external_identities WHERE provider='local-test' AND subject='fixture'"
      )
      if (!nrow(linked)) {
        DBI::dbExecute(
          con,
          "INSERT INTO external_identities VALUES('local-test','fixture','local-researcher')"
        )
      }
      provider <- web_test_provider("fixture")
      web_sign_in(con, provider$provider, provider$credential, ttl = 43200)
    }

    safe <- function(expr) tryCatch(expr, error = function(e) {

      if (inherits(e, "shiny.silent.error"))
        return(NULL)

      message(
        "[SRMA WEB ERROR] ",
        paste(class(e), collapse = "/"),
        " | ",
        conditionMessage(e)
      )

      if (inherits(e, "srma_web_error") &&
          !is.null(e$diagnostic) &&
          nzchar(e$diagnostic)) {
        message("[SRMA WEB DIAGNOSTIC] ", e$diagnostic)
      }

      message_text <- srma_failed_notice(if (inherits(e, "srma_web_error"))
          srma_plain_error(conditionMessage(e), e$code)
        else
          "Try again; if it happens again, ask your administrator.")
      notice_error(message_text)
      notice(message_text)

      if (inherits(e, "srma_web_error") &&
          identical(e$code, "UNAUTHENTICATED"))
        token(NULL)

      NULL
    })
    request <- function(action, args = list()) {
      if (!identical(action, "delete_project") &&
          length(args$project_id) == 1L &&
          as.character(args$project_id) %in% shiny::isolate(archived_project_ids())) {
        shiny::req(FALSE)
      }
      current_token <- token()
      tryCatch(
        web_request(con, current_token, action, args,
          input$csrf, csrf, settings = settings, upload_root = upload_root),
        error = function(e) {
          # If a local development session expires while the app is still open,
          # renew it transparently and retry the original request once.
          if (isTRUE(auto_dev_session) &&
              inherits(e, "srma_web_error") &&
              identical(e$code, "UNAUTHENTICATED")) {
            renewed <- issue_local_dev_session()
            token(renewed)
            return(web_request(con, renewed, action, args,
              input$csrf, csrf, settings = settings, upload_root = upload_root))
          }
          stop(e)
        }
      )
    }
    output$notice <- shiny::renderText(srma_plain_text(notice()))
    # Messages raised by failed requests are shown as errors (red); others are neutral.
    notice_kind <- shiny::reactive({
      text <- notice()
      if (!srma_has_text(text)) "none" else if (identical(text, notice_error())) "error" else "info"
    })
    shiny::observe(session$sendCustomMessage("srma_notice_kind", notice_kind()))
    shiny::observe({
      if (isTRUE(auto_dev_session) && is.null(token())) {
        issued <- safe(issue_local_dev_session())
        if (!is.null(issued)) {
          if (inherits(session, "ShinySession"))
            upload_root <<- safe(web_bind_upload_root(session, settings))
          token(issued)
          notice("")
        }
      } else if (is.null(token()) && settings$mode %in% c("beta", "production") && isTRUE(settings$trusted_auth_proxy)) {
        issued <- safe(web_proxy_sign_in(con, settings, session$request))
        if (!is.null(issued)) {
          if (inherits(session, "ShinySession")) upload_root <<- safe(web_bind_upload_root(session, settings))
          token(issued); notice("")
        }
      }
    })
    output$identity_ui <- shiny::renderUI({
      if (isTRUE(auto_dev_session)) {
        if (is.null(token()))
          shiny::p("Opening your workspace…")
        else
          shiny::span("Local copy on this computer", style = "color:#64748b;font-weight:700;")
      } else if (is.null(token()) && settings$mode %in% c("beta", "production")) {
        shiny::p("Sign in through your organization's access portal. If access was granted recently, refresh this page.")
      } else if (is.null(token()) && !identical(Sys.getenv("SRMA_WEB_TEST_IDP"), "1")) {
        shiny::p("Workspace sign-in is not configured yet. Contact your administrator.")
      } else if (is.null(token())) {
        shiny::tagList(
          shiny::p("Automated testing workspace. Enter the session credential supplied by the test operator."),
          shiny::passwordInput("credential", "Test session credential"),
          shiny::actionButton("login", "Sign in")
        )
      } else {
        shiny::actionButton("logout", "Sign out")
      }
    })

    # Manual test-credential sign-in remains available for non-development test
    # environments. It is not rendered during the zero-touch local development flow.
    shiny::observeEvent(input$login, {
      credential <- if (is.null(input$credential)) "" else tolower(trimws(input$credential))
      identity <- safe(web_session(con, credential))
      if (!is.null(identity)) {
        if (inherits(session, "ShinySession")) upload_root <<- safe(web_bind_upload_root(session, settings))
        token(credential)
        notice("")
        shiny::updateTextInput(session, "credential", value = "")
      }
    })
    shiny::observeEvent(input$logout, {
      if (!isTRUE(auto_dev_session) && !is.null(safe(request("logout")))) {
        token(NULL)
        notice("Signed out. This session can no longer be used.")
      }
    })
    output$workspace_ui <- shiny::renderUI({
      shiny::req(token())
      shiny::tagList(
        shiny::div(style = "display:none", shiny::textInput("csrf", NULL, value = csrf)),
        shiny::uiOutput("primary_nav"),
        shiny::uiOutput("secondary_nav"),
        shiny::uiOutput("context_bar"),
        shiny::div(
          class = "srma-internal-tabs",
          shiny::tabsetPanel(id = "page",
            shiny::tabPanel(
              title = "My Reviews",
              value = "my_projects",
              shiny::uiOutput("my_projects_content")
            ),
            shiny::tabPanel(
              title = "New Systematic Review",
              value = "new_review",
              shiny::uiOutput("wizard")
            ),
            shiny::tabPanel(
              "Search / Study Import",
              shiny::uiOutput("search_import"),
              shiny::uiOutput("canonical_review_launcher")
            ),
            web_b2_ui(),
            shiny::tabPanel("Synthesis Overview", shiny::uiOutput("srma_analysis_overview")),
            web_c1_ui(),
            web_nma_ui(),
            web_pc_ui(),
            shiny::tabPanel("Narrative Manuscript Draft", shiny::uiOutput("srma_narrative_manuscript_ui")),
            web_c2_ui(), srma_qc_simple_ui(), web_c4_ui(), web_c5_ui(), web_c6_ui(),
            shiny::tabPanel(
              "Results / Artifacts",
              shiny::div(
                class = "srma-results-library",
                shiny::uiOutput("results_library_header"),
                shiny::checkboxInput("results_show_all", "Show technical records too", FALSE),
                shiny::tagList(shiny::tableOutput("results_library_table"),srma_qc_artifact_click_ui()),
                shiny::div(
                  class = "srma-results-actions",
                  shiny::selectInput("artifact", "Result file to download", character()),
                  shiny::downloadButton("download", "Download selected result")
                ),
                shiny::p(
                  "All files produced for this review, with the version they belong to.",
                  class = "srma-results-help"
                )
              )
            ),
            shiny::tabPanel(
              "Human Review Required",
              shiny::uiOutput("human_decisions_ui"),
              shiny::uiOutput("seed_canonical_review"),
              shiny::uiOutput("human_review_record")
            )
          )
        )
      )
    })



    nav_sections <- list(
      dashboard = c("my_projects"),
      review_setup = c("new_review", "Human Review Required"),
      studies = c("Search / Study Import", "Screening / Evidence"),
      analysis = c("Synthesis Overview", "Meta-analysis", "Network Meta-analysis", "Protocol & Certainty"),
      manuscript = c("Narrative Manuscript Draft", "Manuscript"),
      review_export = c("Final QC", "Download Center", "Results / Artifacts"),
      settings = c("Security & Audit", "Service Status")
    )

    nav_defaults <- c(
      dashboard = "my_projects",
      review_setup = "new_review",
      studies = "Search / Study Import",
      analysis = "Synthesis Overview",
      manuscript = "Manuscript",
      review_export = "Final QC",
      settings = "Security & Audit"
    )

    nav_labels <- list(
      dashboard = character(),
      review_setup = c("new_review" = "New Review", "Human Review Required" = "Human Decisions"),
      studies = c("Search / Study Import" = "Search & Import", "Screening / Evidence" = "Screening & Evidence"),
      analysis = c("Synthesis Overview" = "Synthesis Overview", "Meta-analysis" = "Meta-analysis", "Network Meta-analysis" = "Network analysis", "Protocol & Certainty" = "Protocol & Certainty"),
      manuscript = c("Narrative Manuscript Draft" = "Narrative Draft", "Manuscript" = "Manuscript Builder"),
      review_export = c("Final QC" = "Final QC", "Download Center" = "Downloads", "Results / Artifacts" = "Results"),
      settings = c("Security & Audit" = "Security & Audit", "Service Status" = "Service Status")
    )

    nav_section_for_page <- function(page) {
      if (is.null(page) || !length(page)) return("dashboard")
      hit <- names(Filter(function(x) page %in% x, nav_sections))
      if (length(hit)) hit[[1L]] else "dashboard"
    }

    nav_requires_project <- function(page) {
      !page %in% c("my_projects", "new_review", "Security & Audit")
    }

    nav_button <- function(label, section, active = FALSE, disabled = FALSE) {
      attrs <- list(
        type = "button",
        class = paste("srma-nav-btn", if (isTRUE(active)) "active" else ""),
        label
      )
      if (isTRUE(disabled)) {
        attrs$disabled <- "disabled"
        attrs$title <- "Create or select a systematic review first."
      } else {
        js <- as.character(jsonlite::toJSON(section, auto_unbox = TRUE))
        attrs$onclick <- sprintf("Shiny.setInputValue('nav_section_target', %s, {priority: 'event'});", js)
      }
      do.call(shiny::tags$button, attrs)
    }

    subnav_button <- function(label, target, active = FALSE, disabled = FALSE) {
      attrs <- list(
        type = "button",
        class = paste("srma-subnav-btn", if (isTRUE(active)) "active" else ""),
        label
      )
      if (isTRUE(disabled)) {
        attrs$disabled <- "disabled"
        attrs$title <- "Create or select a systematic review first."
      } else {
        js <- as.character(jsonlite::toJSON(target, auto_unbox = TRUE))
        attrs$onclick <- sprintf("Shiny.setInputValue('nav_target', %s, {priority: 'event'});", js)
      }
      do.call(shiny::tags$button, attrs)
    }

    output$primary_nav <- shiny::renderUI({
      shiny::req(token())
      current <- nav_section()
      has_project <- isTRUE(project_available())
      sections <- c(
        dashboard = "Dashboard",
        review_setup = "Review Setup",
        studies = "Studies",
        analysis = "Analysis",
        manuscript = "Manuscript",
        review_export = "Review & Export",
        settings = "Settings"
      )
      disabled_sections <- if (has_project) character() else c("studies", "analysis", "manuscript", "review_export")
      shiny::div(
        class = "srma-primary-nav",
        lapply(names(sections), function(section)
          nav_button(
            unname(sections[[section]]),
            section,
            active = identical(current, section),
            disabled = section %in% disabled_sections
          )
        )
      )
    })

    output$secondary_nav <- shiny::renderUI({
      shiny::req(token())
      section <- nav_section()
      items <- nav_labels[[section]]
      if (is.null(items) || !length(items)) return(NULL)
      current_page <- if (srma_has_text(input$page)) as.character(input$page[[1L]]) else unname(nav_defaults[[section]])
      has_project <- isTRUE(project_available())
      buttons <- lapply(names(items), function(target)
        subnav_button(
          unname(items[[target]]),
          target,
          active = identical(current_page, target),
          disabled = !has_project && nav_requires_project(target)
        )
      )
      shiny::tagList(
        shiny::div(class = "srma-secondary-nav", buttons),
        if (!has_project && identical(section, "dashboard"))
          shiny::p("Create your first systematic review to unlock the full workflow.", class = "srma-nav-hint")
      )
    })

    # Always-visible "which review and version am I working on" bar for every
    # page that works on a review. Not tied to the 1.5-second poll, so it does
    # not flicker; it refreshes on saves and on review/version changes.
    context_view <- shiny::reactive({
      refresh()
      shiny::req(token(), srma_has_text(input$project))
      safe(request("view", list(project_id = input$project)))
    })
    version_switched <- shiny::reactiveVal(FALSE)
    shiny::observeEvent(input$version, {
      page <- if (srma_has_text(input$page)) as.character(input$page[[1L]]) else "my_projects"
      version_switched(!identical(page, "my_projects"))
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$page, version_switched(FALSE), ignoreInit = TRUE)
    output$context_bar <- shiny::renderUI({
      shiny::req(token())
      page <- if (srma_has_text(input$page)) as.character(input$page[[1L]]) else "my_projects"
      if (page %in% c("my_projects", nav_sections$settings) || !nav_requires_project(page)) return(NULL)
      x <- context_view(); shiny::req(x)
      srma_context_bar(x, input$version, version_switched())
    })
    shiny::observeEvent(input$context_change, {
      nav_section("dashboard")
      shiny::updateTabsetPanel(session, "page", selected = "my_projects")
    })

    shiny::observeEvent(input$nav_section_target, {
      section <- input$nav_section_target
      if (!section %in% names(nav_sections)) return()
      if (!isTRUE(project_available()) && section %in% c("studies", "analysis", "manuscript", "review_export")) return()
      # Action confirmations are page-local. Do not carry an old confirmation
      # banner across unrelated top-level sections.
      notice("")
      nav_section(section)
      target <- unname(nav_defaults[[section]])
      shiny::updateTabsetPanel(session, "page", selected = target)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$nav_target, {
      target <- input$nav_target
      valid <- unlist(nav_sections, use.names = FALSE)
      if (!target %in% valid) return()
      if (!isTRUE(project_available()) && nav_requires_project(target)) return()
      notice("")
      # Human Review is deliberately rebuilt on entry so a hidden/suspended
      # render cannot leave the user on an empty white panel.
      if (identical(target, "Human Review Required")) refresh(refresh() + 1L)
      nav_section(nav_section_for_page(target))
      shiny::updateTabsetPanel(session, "page", selected = target)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$page, {
      nav_section(nav_section_for_page(input$page))
    }, ignoreInit = FALSE)

    # A newly saved project seed is selected asynchronously because the project
    # and version selectors are rebuilt from the persistent backend.  Do not
    # clear the user's seed form until both selectors actually point at the new
    # immutable seed version.  Once they do, hand the user to Human Decisions.
    # This avoids the confusing blank Stage 1 screen that occurred when a
    # credential-dependent initialization request could not be queued.
    shiny::observe({
      handoff <- seed_handoff()
      if (is.null(handoff)) return()
      if (!srma_has_text(input$project) || !srma_has_text(input$version)) return()
      if (!identical(as.character(input$project[[1L]]), handoff$project_id)) return()
      if (!identical(as.character(input$version[[1L]]), handoff$version_id)) return()

      nav_section("review_setup")
      shiny::updateTabsetPanel(session, "page", selected = "Human Review Required")
      reset_wizard(keep_workspace = TRUE)
      seed_handoff(NULL)
      # Only announce preparation when it was actually queued; otherwise keep
      # the error notice raised by the failed request.
      if (isTRUE(handoff$queued)) {
        notice("Research topic saved. The toolkit is preparing the review plan; this usually takes a few minutes and this page updates automatically.")
      }
    })

    output$my_projects_content <- shiny::renderUI({
      shiny::req(token())
      refresh()

      projects <- safe(request("projects"))

      if (is.null(projects)) {
        return(NULL)
      }

      if (!nrow(projects)) {
        return(empty_reviews_ui())
      }

      current <- shiny::isolate(input$project)
      pending <- shiny::isolate(pending_project_selection())
      selected <- if (srma_has_text(pending) && pending %in% projects$id) {
        pending
      } else if (srma_has_text(current) && current %in% projects$id) current else projects$id[[1L]]

      shiny::div(
        class = "srma-dashboard",
        shiny::div(
          class = "srma-dashboard-heading",
          shiny::div(
            shiny::h2("Review dashboard"),
            shiny::p("See where this review stands, what needs attention, and the next action to take.")
          )
        ),
        shiny::div(
          class = "srma-dashboard-selector",
          shiny::selectInput(
            inputId = "project",
            label = "Current review",
            choices = stats::setNames(projects$id, projects$title),
            selected = selected,
            width = "100%"
          ),
          shiny::selectInput(
            inputId = "version",
            label = "Saved version",
            choices = character(),
            width = "100%"
          ),
          shiny::div(
            class = "srma-dashboard-selector-actions",
            shiny::actionButton(
              "edit",
              "Edit",
              class = "btn-outline-secondary",
              title = "Edit the selected version. Saving creates a new version; the old one is kept."
            ),
            shiny::actionButton(
              "delete_review",
              "Archive entire review",
              class = "btn-outline-danger",
              title = "Archives the entire Current review, including every saved version. The Saved version selector does not limit this action."
            )
          )
        ),
        shiny::uiOutput("dashboard_cards"),
        shiny::uiOutput("dashboard_workflow"),
        shiny::uiOutput("dashboard_activity")
      )
    })

    shiny::observeEvent(input$start_first_review, {
      editing(NULL)
      reset_wizard(keep_workspace = TRUE)
      nav_section("review_setup")
      shiny::updateTabsetPanel(session, "page", selected = "new_review")
    })

    shiny::observeEvent(input$delete_review, {
      shiny::req(token(), srma_has_text(input$project))
      projects <- safe(request("projects")); shiny::req(!is.null(projects))
      row <- projects[projects$id == input$project, , drop = FALSE]
      shiny::req(nrow(row) == 1L)
      delete_review_target(list(id = as.character(row$id[[1L]]), title = as.character(row$title[[1L]])))
      shiny::showModal(shiny::modalDialog(
        title = "Archive the entire current review?",
        shiny::p(shiny::strong(row$title[[1L]])),
        shiny::div(
          class = "srma-delete-warning",
          shiny::tagList(
            shiny::strong("Scope: the entire review — not only the selected Saved version."),
            shiny::br(),
            "All saved versions of this review will disappear from the active Current review list. Saved versions, files and the review history are kept for research integrity."
          )
        ),
        shiny::textInput("delete_review_confirmation", "Type ARCHIVE to confirm", value = ""),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton("confirm_delete_review", "Archive entire review", class = "btn-danger")
        ),
        easyClose = FALSE
      ))
    })

    shiny::observeEvent(input$confirm_delete_review, {
      target <- delete_review_target(); shiny::req(!is.null(target))
      confirmation <- if (is.null(input$delete_review_confirmation)) "" else trimws(input$delete_review_confirmation)
      if (!identical(toupper(confirmation), "ARCHIVE")) {
        notice("Type ARCHIVE to confirm archiving the entire review.")
        return()
      }
      deleted <- safe(request("delete_project", list(project_id = target$id, confirmation = "DELETE")))
      if (is.null(deleted)) return()
      archived_project_ids(unique(c(shiny::isolate(archived_project_ids()), target$id)))
      shiny::removeModal()
      delete_review_target(NULL)
      projects <- safe(request("projects"))
      if (!is.null(projects) && nrow(projects)) {
        next_id <- as.character(projects$id[[1L]])
        pending_project_selection(next_id)
        project_available(TRUE)
      } else {
        pending_project_selection(NULL)
        project_available(FALSE)
      }

      # Do not freeze project/version here. The Dashboard selector is rendered
      # reactively; freezing these inputs during the same flush can abort the
      # render and leave a blank page after a successful delete.
      refresh(refresh() + 1L)
      nav_section("dashboard")
      shiny::updateTabsetPanel(session, "page", selected = "my_projects")

      # Apply the next valid review only after the refreshed Dashboard controls
      # exist in the browser. If no reviews remain, empty_reviews_ui() is shown.
      if (!is.null(projects) && nrow(projects)) {
        next_id <- as.character(projects$id[[1L]])
        session$onFlushed(function() {
          shiny::updateSelectInput(
            session,
            "project",
            choices = setNames(projects$id, projects$title),
            selected = next_id
          )
        }, once = TRUE)
      }

      notice(paste0("Review archived: ", target$title))
    }, ignoreInit = TRUE)

    shiny::observe({
      shiny::req(token())
      refresh()

      projects <- safe(request("projects"))
      shiny::req(!is.null(projects))

      if (!nrow(projects)) {
        project_available(FALSE)
        shiny::updateSelectInput(
          session,
          "project",
          choices = character(),
          selected = character()
        )

        shiny::updateSelectInput(
          session,
          "version",
          choices = character(),
          selected = character()
        )

        return()
      }

      project_available(TRUE)
      current <- shiny::isolate(input$project)
      pending <- pending_project_selection()

      selected <- if (
        srma_has_text(pending) && pending %in% projects$id
      ) {
        pending
      } else if (
        srma_has_text(current) &&
        current %in% projects$id
      ) {
        current
      } else {
        projects$id[[1L]]
      }

      # Keep the pending selection until the browser actually reports it (see the
      # observer below). The Dashboard selector may be re-rendered later, e.g.
      # when the user is handed over from New Review, and must reuse it.
      shiny::updateSelectInput(
        session,
        "project",
        choices = setNames(projects$id, projects$title),
        selected = selected
      )
    })
    # Clear a pending review selection once the browser reports any new review:
    # either the pending one was applied, or the user chose another review
    # (the latest choice wins, so the pending one must not be re-imposed).
    shiny::observeEvent(input$project, {
      if (srma_has_text(shiny::isolate(pending_project_selection()))) {
        pending_project_selection(NULL)
      }
    }, ignoreInit = TRUE)
    state <- shiny::reactive({
      shiny::invalidateLater(1500, session)
      shiny::req(token(), srma_has_text(input$project))
      safe(request("view", list(project_id = input$project)))
    })

    # Stable Search / Study Import context. The general project-state poll remains
    # available for lightweight status outputs, but the large Search UI must not
    # re-render every 1.5 seconds because Shiny fades recalculating UI outputs.
    search_view <- shiny::reactive({
      refresh()
      shiny::req(token(), srma_has_text(input$project), srma_has_text(input$version))
      safe(request("view", list(project_id = input$project)))
    })

    # The editable Human Review UI intentionally does not depend on the global
    # 1.5-second state poll. While a SEED initialization job is active, poll only
    # that job so progress can update without destabilizing later review inputs.
    seed_initialization_status <- shiny::reactive({
      shiny::req(token(), srma_has_text(input$project), srma_has_text(input$version))
      refresh()
      x <- safe(request("view", list(project_id = input$project)))
      shiny::req(x)

      version_row <- x$versions[x$versions$id == input$version, , drop = FALSE]
      if (!nrow(version_row) ||
          !"kind" %in% names(version_row) ||
          !identical(as.character(version_row$kind[[1L]]), "SEED")) {
        return(NULL)
      }

      jobs <- x$jobs[
        x$jobs$version_id == input$version &
          x$jobs$operation == "initialize_project",
        , drop = FALSE
      ]
      if (nrow(jobs) && "created_at" %in% names(jobs)) {
        jobs <- jobs[order(jobs$created_at, decreasing = TRUE), , drop = FALSE]
      }

      latest <- if (nrow(jobs)) jobs[1L, , drop = FALSE] else jobs
      latest_state <- if (nrow(latest) && "state" %in% names(latest)) as.character(latest$state[[1L]]) else ""

      if (latest_state %in% c("QUEUED", "RUNNING")) {
        shiny::invalidateLater(1200, session)
      }

      list(x = x, version_row = version_row, job = latest, state = latest_state)
    })

    shiny::observeEvent(list(input$project, refresh()), {
      shiny::req(token(), srma_has_text(input$project))
      x <- safe(request("view", list(project_id = input$project))); shiny::req(x)
      choices <- if (nrow(x$versions)) setNames(x$versions$id, x$versions$label) else character()
      current_version <- shiny::isolate(input$version)
      pending_version <- pending_version_selection()
      selected_version <- if (srma_has_text(pending_version) && pending_version %in% x$versions$id) {
        pending_version
      } else if (srma_has_text(current_version) && current_version %in% x$versions$id) {
        current_version
      } else if (nrow(x$versions)) {
        srma_default_version(x$versions)
      } else character()
      if (srma_has_text(pending_version) && identical(selected_version, pending_version)) pending_version_selection(NULL)
      shiny::updateSelectInput(session, "version", choices = choices, selected = selected_version)
    })

    dashboard_context <- shiny::reactive({
      x <- state(); shiny::req(x)
      version_id <- if (srma_has_text(input$version)) as.character(input$version[[1L]]) else if (nrow(x$versions)) as.character(x$versions$id[[1L]]) else ""
      gates <- if (nrow(x$gates) && nzchar(version_id)) x$gates[x$gates$version_id == version_id, , drop = FALSE] else x$gates[0, , drop = FALSE]
      pending <- if (nrow(gates)) gates[gates$status == "PENDING", , drop = FALSE] else gates
      pending_decisions <- srma_pending_decision_count(pending)
      jobs <- if (nrow(x$jobs) && nzchar(version_id)) x$jobs[x$jobs$version_id == version_id, , drop = FALSE] else x$jobs[0, , drop = FALSE]
      active_jobs <- if (nrow(jobs)) jobs[jobs$state %in% c("QUEUED", "RUNNING"), , drop = FALSE] else jobs
      version_row <- if (nrow(x$versions) && nzchar(version_id)) x$versions[x$versions$id == version_id, , drop = FALSE] else x$versions[0, , drop = FALSE]
      version_label <- if (nrow(version_row) && "label" %in% names(version_row)) version_row$label[[1L]] else "Saved draft"
      version_kind <- if (nrow(version_row) && "kind" %in% names(version_row)) as.character(version_row$kind[[1L]]) else "CANONICAL"
      origin_kind <- if (nrow(version_row) && "origin_kind" %in% names(version_row)) as.character(version_row$origin_kind[[1L]]) else ""
      init_jobs <- if (nrow(jobs)) jobs[jobs$operation == "initialize_project", , drop = FALSE] else jobs
      init_active <- if (nrow(init_jobs)) init_jobs[init_jobs$state %in% c("QUEUED", "RUNNING"), , drop = FALSE] else init_jobs
      init_complete <- if (nrow(init_jobs)) init_jobs[init_jobs$state == "COMPLETE", , drop = FALSE] else init_jobs
      init_failed <- if (nrow(init_jobs)) init_jobs[init_jobs$state %in% c("FAILED", "USER_ACTION_REQUIRED"), , drop = FALSE] else init_jobs
      prospero_active <- if (nrow(jobs)) jobs[
        jobs$operation == "prepare_prospero" &
          jobs$state %in% c("QUEUED", "RUNNING"),
        , drop = FALSE
      ] else jobs
      prospero_failed <- if (nrow(jobs)) jobs[
        jobs$operation == "prepare_prospero" &
          jobs$state == "FAILED",
        , drop = FALSE
      ] else jobs
      progress <- x$progress
      current_stage <- if (is.list(progress) && srma_has_text(progress$current)) progress$current else "setup"
      stage_step <- srma_stage_step(current_stage, isTRUE(progress$studies_started))

      next_action <- if (identical(version_kind, "SEED")) {
        if (nrow(init_active)) {
          list(
            stage = "Review setup",
            title = "Toolkit is preparing the review plan",
            description = "The toolkit is drafting the protocol and search concepts, and listing the decisions that need you.",
            button = "Open Human Review",
            target = "Human Review Required"
          )
        } else if (nrow(init_complete)) {
          list(
            stage = "Human review",
            title = "Review the toolkit-generated plan",
            description = "The draft is ready. Check the protocol, search concepts and the open choices.",
            button = "Review generated plan",
            target = "Human Review Required"
          )
        } else if (nrow(init_failed)) {
          list(
            stage = "Review setup",
            title = "Review-plan preparation needs attention",
            description = "Your project seed is saved. Open Human Review to see the preparation status and retry after the reported requirement is addressed.",
            button = "Open Human Review",
            target = "Human Review Required"
          )
        } else {
          list(
            stage = "Review setup",
            title = "Prepare the review plan",
            description = "The toolkit will draft the rest of the review plan from your research topic, then ask you to check it.",
            button = "Prepare review plan",
            target = "Human Review Required"
          )
        }
      } else if (nrow(prospero_active)) {
        list(
          stage = "Protocol registration",
          title = "PROSPERO draft is being prepared",
          description = "The registration draft is being created. You can leave this page and come back later.",
          button = "View registration status",
          target = "Human Review Required"
        )
      } else if (nrow(prospero_failed)) {
        list(
          stage = "Protocol registration",
          title = "PROSPERO draft needs another attempt",
          description = "The registration draft was not created. Return to Human Decisions and try preparation again.",
          button = "Retry PROSPERO preparation",
          target = "Human Review Required"
        )
      } else if (nrow(pending)) {
        approval <- srma_approval_target(pending$gate_type)
        list(
          stage = approval$stage,
          title = "Approval needed",
          description = paste0(pending_decisions, if (pending_decisions == 1L) " item is" else " items are", " waiting for your approval."),
          button = approval$button,
          target = approval$page
        )
      } else if (nrow(active_jobs)) {
        list(
          stage = stage_step$stage,
          title = "A task is running",
          description = "You can keep working. Check the result when it finishes.",
          button = stage_step$button,
          target = stage_step$target
        )
      } else {
        stage_step
      }

      list(
        x = x,
        version_id = version_id,
        version_label = version_label,
        version_kind = version_kind,
        origin_kind = origin_kind,
        pending = pending,
        pending_decisions = pending_decisions,
        jobs = jobs,
        active_jobs = active_jobs,
        init_active = init_active,
        init_complete = init_complete,
        init_failed = init_failed,
        progress = progress,
        current_stage = current_stage,
        next_action = next_action
      )
    })

    output$dashboard_cards <- shiny::renderUI({
      ctx <- dashboard_context()
      seed_review_ready <- identical(ctx$version_kind, "SEED") && nrow(ctx$init_complete) > 0L
      seed_action_needed <- identical(ctx$version_kind, "SEED") && nrow(ctx$init_active) == 0L
      attention <- ctx$pending_decisions + nrow(ctx$active_jobs) + if (seed_action_needed) 1L else 0L
      attention_text <- if (attention == 0L) "Nothing urgent" else paste(attention, if (attention == 1L) "item" else "items")
      shiny::div(
        class = "srma-dashboard-cards",
        shiny::div(
          class = "srma-dashboard-card",
          shiny::div(class = "srma-card-eyebrow", "Current stage"),
          shiny::div(class = "srma-card-value", ctx$next_action$stage),
          shiny::p(paste("You are viewing", ctx$version_label), class = "srma-card-text")
        ),
        shiny::div(
          class = "srma-dashboard-card accent",
          shiny::div(class = "srma-card-eyebrow", "Next action"),
          shiny::div(class = "srma-card-value", ctx$next_action$title),
          shiny::p(ctx$next_action$description, class = "srma-card-text"),
          shiny::actionButton("dashboard_continue", ctx$next_action$button, class = "btn-primary srma-card-action")
        ),
        shiny::div(
          class = "srma-dashboard-card",
          shiny::div(class = "srma-card-eyebrow", "Needs attention"),
          shiny::div(class = paste("srma-attention-number", if (attention == 0L) "clear" else ""), if (attention == 0L) "✓" else attention),
          shiny::div(class = "srma-card-value", attention_text),
          shiny::p(
            if (seed_review_ready) "The toolkit-generated review plan is ready for Human Review." else if (identical(ctx$version_kind, "SEED") && nrow(ctx$init_failed)) "Review-plan preparation needs attention." else if (identical(ctx$version_kind, "SEED") && !nrow(ctx$init_active)) "The project seed is waiting for review-plan preparation." else if (ctx$pending_decisions > 0L) paste(ctx$pending_decisions, "human review decision(s) pending.") else if (nrow(ctx$active_jobs)) paste(nrow(ctx$active_jobs), "background task(s) active.") else "No pending human decisions or active background jobs.",
            class = "srma-card-text"
          )
        )
      )
    })

    output$dashboard_workflow <- shiny::renderUI({
      ctx <- dashboard_context()
      labels <- c("Review setup", "Human review", "Studies", "Analysis", "Manuscript", "Final QC", "Export")
      classes <- if (identical(ctx$version_kind, "SEED") && nrow(ctx$init_complete)) {
        c("complete", "current", rep("upcoming", 5L))
      } else {
        srma_workflow_classes(ctx$progress)
      }
      shiny::div(
        class = "srma-dashboard-panel",
        shiny::h3("Workflow map"),
        shiny::p("Where your review is now."),
        shiny::div(
          class = "srma-workflow-map",
          lapply(seq_along(labels), function(i)
            shiny::div(
              class = paste("srma-workflow-node", classes[[i]]),
              shiny::span(class = "dot"),
              shiny::span(labels[[i]], class = "label")
            )
          )
        )
      )
    })

    output$dashboard_activity <- shiny::renderUI({
      ctx <- dashboard_context()
      jobs <- ctx$jobs
      items <- list(
        shiny::tags$li(
          shiny::span("SAVED", class = "srma-activity-state"),
          paste(ctx$version_label, "is open in this review.")
        )
      )
      if (nrow(jobs)) {
        take <- seq_len(min(4L, nrow(jobs)))
        job_items <- lapply(take, function(i) {
          state_value <- if ("state" %in% names(jobs)) as.character(jobs$state[[i]]) else "JOB"
          operation <- if ("operation" %in% names(jobs)) gsub("_", " ", as.character(jobs$operation[[i]])) else "Background task"
          raw_message <- if ("message" %in% names(jobs)) as.character(jobs$message[[i]]) else ""
          message_value <- if (length(raw_message) && !is.na(raw_message) && nzchar(trimws(raw_message))) raw_message else operation
          shiny::tags$li(
            shiny::span(state_value, class = "srma-activity-state"),
            message_value
          )
        })
        items <- c(items, job_items)
      } else if (nrow(ctx$pending)) {
        items <- c(items, list(
          shiny::tags$li(
            shiny::span("ACTION", class = "srma-activity-state"),
            "Your approval is needed before the next step."
          )
        ))
      }
      shiny::div(
        class = "srma-dashboard-panel",
        shiny::h3("Recent activity"),
        shiny::p("Review the latest saved state and background activity for the selected version."),
        do.call(shiny::tags$ul, c(list(class = "srma-activity-list"), items))
      )
    })

    shiny::observeEvent(input$dashboard_continue, {
      ctx <- dashboard_context()
      target <- ctx$next_action$target
      notice("")
      if (identical(target, "Human Review Required")) refresh(refresh() + 1L)
      nav_section(nav_section_for_page(target))
      shiny::updateTabsetPanel(session, "page", selected = target)
    })

    web_b2_server(input,output,session,request,safe,notice,refresh)
    # RC28.21: read-only, version-bound Studies -> Analysis handoff.
    # Does not mutate Evidence, create a Job, or bypass Scientific Human gates.
    srma_analysis_packet <- shiny::reactive({
      shiny::req(input$project,input$version)
      tryCatch(request("evidence_view",list(
        project_id=input$project,version_id=input$version)),error=function(e)NULL)
    })
    output$srma_analysis_overview <- shiny::renderUI({
      x <- srma_analysis_packet()
      srma_ui_analysis_overview(x)
    })
    shiny::observeEvent(input$evidence_go_analysis, {
      x <- srma_analysis_packet()
      status <- srma_ui_analysis_status(x)
      if(!isTRUE(status$ready)) {
        notice(status$message)
        shiny::showNotification(status$message,type="warning",duration=7)
        return()
      }
      nav_section("analysis")
      shiny::updateTabsetPanel(session,"page",selected="Synthesis Overview")
    },ignoreInit=TRUE)
    output$srma_analysis_matrix_csv <- shiny::downloadHandler(
      filename=function(){paste0("srma-analysis-evidence-matrix-",Sys.Date(),".csv")},
      content=function(file){
        x <- srma_analysis_packet()
        z <- srma_ui_analysis_status(x)
        if(!isTRUE(z$ready))stop("The selected synthesis output is not current.")
        utils::write.csv(web_b2_synthesis_execution_table(x$synthesis_execution),
          file,row.names=FALSE,na="",fileEncoding="UTF-8")
      })
    output$srma_analysis_draft_md <- shiny::downloadHandler(
      filename=function(){paste0("srma-analysis-narrative-draft-",Sys.Date(),".md")},
      content=function(file){
        x <- srma_analysis_packet()
        z <- srma_ui_analysis_status(x)
        if(!isTRUE(z$ready))stop("The selected synthesis output is not current.")
        writeLines(web_b2_synthesis_execution_markdown(x$synthesis_execution),
          con=file,useBytes=TRUE)
      })

    # RC28.22 Narrative-only analysis: source-indexed read-only review,
    # optional immutable draft-route handoff. No AI, R/26 or R/27 runs here.
    srma_narrative_message <- shiny::reactiveVal("")
    output$srma_narrative_feedback <- shiny::renderText(srma_narrative_message())
    output$srma_narrative_analysis_panel <- shiny::renderUI({
      srma_ui_narrative_analysis_panel(srma_analysis_packet())
    })
    output$srma_narrative_results <- shiny::renderTable({
      x <- srma_analysis_packet()
      a <- if(is.list(x)) x$.narrative_analysis_assessment else NULL
      if(!is.list(a) || !length(a$rows)) return(NULL)
      do.call(rbind,lapply(a$rows,function(r)data.frame(
        Study=r$study_id,Outcome=r$common_variable,Timepoint=r$timepoint,
        PDF_endpoint=r$outcome,Source=r$source_location,
        Numerical_result=if(r$numeric_status %in% c("HUMAN_VERIFIED",
          "NARRATIVE_SOURCE_CONFIRMED","NARRATIVE_SOURCE_CORRECTED"))
          r$numerical_result else if(identical(r$numeric_status,"NOT_REPORTED"))
            "Not reported (PDF checked)" else "SOURCE QA REQUIRED",stringsAsFactors=FALSE)))
    },bordered=FALSE,striped=TRUE,spacing="s")
    output$srma_narrative_issues <- shiny::renderTable({
      x <- srma_analysis_packet()
      a <- if(is.list(x)) x$.narrative_analysis_assessment else NULL
      if(!is.list(a) || identical(a$status,"PENDING")) return(NULL)
      t <- web_b2_narrative_issue_table(a)
      if(!nrow(t)) return(NULL)
      names(t) <- c("Severity","Issue","Study","Source result","Required check")
      t
    },bordered=FALSE,striped=TRUE,spacing="s")
    # RC28.22.1 — direct PDF ↔ AI numeric extraction ↔ Human source verification.
    srma_nr_feedback <- shiny::reactiveVal("")
    output$srma_narrative_source_feedback <- shiny::renderText(srma_nr_feedback())
    # RC28.22.2: the selectInput's options are already bound at render time in
    # srma_ui_narrative_analysis_panel(). Do not dispatch a premature updateSelectInput.
    # If no input value has arrived yet, display the first matching source result
    # rather than suspending the entire PDF / AI / Human workspace silently.
    output$srma_narrative_source_editor <- shiny::renderUI({
      x <- srma_analysis_packet()
      a <- if(is.list(x)) x$.narrative_analysis_assessment else NULL
      rows <- if(is.list(a) && is.list(a$rows)) a$rows else list()
      ids <- if(length(rows)) vapply(rows,function(r)
        web_b2_nr_one(r$result_id),character(1)) else character()
      ids <- ids[nzchar(ids)]
      if(!length(ids)) return(shiny::p(
        "No source-specific results are available for this Evidence Version."))
      selected <- as.character(input$srma_narrative_result %||b2% "")
      result_id <- if(length(selected)==1L && selected %in% ids) selected else ids[[1L]]
      srma_ui_nr_editor(x,result_id)
    })
    output$srma_narrative_candidate_values <- shiny::renderTable({
      x <- srma_analysis_packet(); shiny::req(x,input$srma_narrative_result)
      d <- web_b2_nr_detail(x,as.character(input$srma_narrative_result))
      if(is.null(d))return(NULL)
      choice <- as.character(input$srma_narrative_candidate %||b2% "")
      r <- Filter(function(a)identical(web_b2_nr_one(a$.row_id),choice),d$ai)
      if(length(r)!=1L)return(data.frame(Item="AI extraction",Value="Select a saved AI row to display its exact original numbers."))
      r <- r[[1L]]
      fields <- unique(c("outcome_name","outcome_definition","timepoint",
        names(srma_ui_nr_labels),"source_location","source_evidence","extraction_notes"))
      data.frame(Item=fields,AI_original_value=vapply(fields,function(k)web_b2_nr_one(r[[k]]),character(1)),
        stringsAsFactors=FALSE)
    },striped=TRUE,spacing="s")
    shiny::observeEvent(input$srma_narrative_load_ai,{
      x <- srma_analysis_packet();shiny::req(x,input$srma_narrative_result)
      d <- web_b2_nr_detail(x,as.character(input$srma_narrative_result))
      if(is.null(d))return()
      choice <- as.character(input$srma_narrative_candidate %||b2% "")
      r <- Filter(function(a)identical(web_b2_nr_one(a$.row_id),choice),d$ai)
      if(length(r)!=1L){
        srma_nr_feedback("Choose one AI source row before copying its unverified values.")
        return()
      }
      for(k in web_b2_nr_fields()) shiny::updateTextInput(session,paste0("srma_nr_",k),
        value=web_b2_nr_one(r[[1L]][[k]]))
      srma_nr_feedback("AI values copied into unsaved Human fields. Check the PDF before confirming or correcting.")
    },ignoreInit=TRUE)
    output$srma_narrative_original_pdf <- shiny::downloadHandler(
      filename=function(){
        x <- srma_analysis_packet()
        d <- web_b2_nr_detail(x,as.character(input$srma_narrative_result %||b2% ""))
        if(is.null(d))"registered-study.pdf" else
          paste0("study-",gsub("[^A-Za-z0-9_-]","_",web_b2_nr_one(d$row$screening_id)),".pdf")
      },
      content=function(file){
        shiny::req(token(),input$project,input$version,input$srma_narrative_result)
        actor <- web_session(con,token())$user_id
        ctx <- web_b2_context(con,settings,actor,input$project,input$version)
        d <- web_b2_nr_detail(ctx$packet,as.character(input$srma_narrative_result))
        web_assert(!is.null(d),"Source result is not bound to a registered PDF.")
        rows <- Filter(function(r)identical(web_b2_nr_one(r$screening_id),web_b2_nr_one(d$row$screening_id)),
          ctx$packet$tables$Author_Final_Review)
        web_assert(length(rows)==1L && identical(web_b2_nr_one(rows[[1L]]$.pdf_sha256),d$checksum),
          "The PDF file could not be verified. Upload it again.")
        path <- web_inside(file.path(ctx$version$root,web_b2_nr_one(rows[[1L]]$.pdf_relative)),ctx$version$root)
        web_assert(identical(web_sha(path),d$checksum),"The PDF file could not be verified. Upload it again.")
        web_assert(isTRUE(file.copy(path,file,overwrite=TRUE)),"Cannot copy the authorized PDF.")
      },contentType="application/pdf")
    shiny::observeEvent(input$srma_narrative_save_source,{
      shiny::req(input$project,input$version,input$srma_narrative_result)
      x <- srma_analysis_packet()
      d <- web_b2_nr_detail(x,as.character(input$srma_narrative_result))
      if(is.null(d)){
        srma_nr_feedback("No current source found. Reload the Evidence Version.")
        return()
      }
      fields <- web_b2_nr_fields()
      vals <- stats::setNames(lapply(fields,function(k)as.character(input[[paste0("srma_nr_",k)]] %||b2% "")),fields)
      v <- c(list(source_digest=web_b2_nr_one(x$synthesis_execution$source_digest),
        decision=as.character(input$srma_narrative_decision %||b2% ""),
        source_row_id=as.character(input$srma_narrative_candidate %||b2% ""),
        source_location=as.character(input$srma_nr_location %||b2% ""),
        source_evidence=as.character(input$srma_nr_evidence %||b2% ""),
        reported_result=as.character(input$srma_nr_reported_result %||b2% ""),
        rationale=as.character(input$srma_nr_rationale %||b2% "")),vals)
      srma_nr_feedback("Saving source verification in a new Evidence Version…")
      saved <- safe(request("evidence_edit",list(project_id=input$project,version_id=input$version,
        table="__NARRATIVE_SOURCE_REVIEW__",row_id=as.character(input$srma_narrative_result),values=v)))
      if(is.null(saved)){
        srma_nr_feedback("Source check was not saved. Inspect the validation message above; no values were approved.")
        return()
      }
      new_id <- as.character(saved$version_id)
      if(length(new_id)!=1L || !nzchar(new_id)){
        srma_nr_feedback("No valid Evidence Version ID was returned. Please inspect the App log.")
        return()
      }
      pending_version_selection(new_id)
      refresh(refresh()+1L)
      srma_nr_feedback("Source check saved. Loading the new version.")
      notice("Narrative source result reviewed; a new Evidence Version is loading.")
    },ignoreInit=TRUE)

    # RC28.22.3: single-screen, atomic verification. Per-row editors and
    # exception queues are not rendered. No provider reprocessing is initiated.
    srma_batch_feedback <- shiny::reactiveVal("")
    output$srma_batch_feedback <- shiny::renderText(srma_batch_feedback())
    output$srma_batch_original_pdf <- shiny::downloadHandler(
      filename=function(){
        id<-as.character(input$srma_batch_pdf_source %||b2% "")
        paste0("source-",gsub("[^A-Za-z0-9_-]","_",id),".pdf")
      },
      content=function(file){
        shiny::req(token(),input$project,input$version,input$srma_batch_pdf_source)
        actor<-web_session(con,token())$user_id
        ctx<-web_b2_context(con,settings,actor,input$project,input$version)
        x<-ctx$packet
        target<-as.character(input$srma_batch_pdf_source)
        idx<-web_b2_nr_batch_index(x)
        ok<-any(vapply(idx,function(z)is.list(z$detail) &&
          identical(web_b2_nr_one(z$detail$row$screening_id),target),logical(1)))
        web_assert(ok,"Selected PDF is not attached to a current Analysis result.")
        r<-Filter(function(z)identical(web_b2_nr_one(z$screening_id),target),
          x$tables$Author_Final_Review)
        web_assert(length(r)==1L,"Original PDF mapping is not unique.")
        expected<-web_b2_nr_one(r[[1L]]$.pdf_sha256)
        web_assert(nzchar(expected) &&
          identical(expected,web_b2_nr_one(x$pdf_result_discovery$report_checksums[[target]])),
          "The PDF file could not be verified. Upload it again.")
        path<-web_inside(file.path(ctx$version$root,
          web_b2_nr_one(r[[1L]]$.pdf_relative)),ctx$version$root)
        web_assert(identical(web_sha(path),expected),"Original PDF content changed.")
        web_assert(isTRUE(file.copy(path,file,overwrite=TRUE)),"PDF download failed.")
      },contentType="application/pdf")
    shiny::observeEvent(input$srma_batch_ai_extract,{
      shiny::req(input$project,input$version)
      x<-srma_analysis_packet()
      if(!identical(x$synthesis_execution$status,"AUTO_PREPARED")){
        srma_batch_feedback("Please load the saved Analysis synthesis version first.")
        return()
      }
      srma_batch_feedback("AI is reading the selected PDFs and extracting actual numerical results…")
      saved<-safe(request("evidence_edit",list(project_id=input$project,
        version_id=input$version,table="__NARRATIVE_PDF_NUMERIC_AI__",
        row_id="__EXTRACT_ALL__",values=list(
          source_digest=web_b2_nr_one(x$synthesis_execution$source_digest),
          decision="EXTRACT_ALL_PDF_RESULTS"))))
      if(is.null(saved)){
        srma_batch_feedback("PDF numerical extraction was not saved. Existing Evidence Versions are unchanged; inspect the error and retry if appropriate.")
        return()
      }
      new_id<-as.character(saved$version_id)
      if(length(new_id)!=1L||!nzchar(new_id)){
        srma_batch_feedback("The extraction returned no saved Evidence Version ID.")
        return()
      }
      pending_version_selection(new_id)
      refresh(refresh()+1L)
      srma_batch_feedback("AI PDF numbers saved in a new Evidence Version. Review the full table and run Final Verification; you may repeat verification.")
      notice("AI PDF result extraction saved. Loading the evidence table.")
    },ignoreInit=TRUE)
    shiny::observeEvent(input$srma_batch_verify_all,{
      shiny::req(input$project,input$version)
      x<-srma_analysis_packet()
      status<-srma_ui_analysis_status(x)
      if(!identical(status$route,"NARRATIVE_ONLY")){
        srma_batch_feedback("This screen is for Narrative-only analysis; reload the active synthesis version.")
        return()
      }
      idx<-web_b2_nr_batch_index(x)
      if(!length(idx)){
        srma_batch_feedback("No source results were found. Reload the Evidence Version.")
        return()
      }
      entries<-lapply(seq_along(idx),function(i){
        z<-idx[[i]];d<-z$detail
        correction<-trimws(as.character(input[[paste0("srma_batch_correction_",i)]] %||b2% ""))
        not_reported<-isTRUE(input[[paste0("srma_batch_not_reported_",i)]])
        mode<-if(not_reported)"NOT_REPORTED" else if(nzchar(correction))"CORRECTED" else "AI"
        location<-as.character(input[[paste0("srma_batch_location_",i)]] %||b2%
          if(is.list(d))web_b2_nr_one(d$pdf$source_location) else "")
        evidence<-as.character(input[[paste0("srma_batch_evidence_",i)]] %||b2%
          if(is.list(d))web_b2_nr_one(d$pdf$source_evidence) else "")
        list(result_id=z$result_id,mode=mode,
          source_row_id=if(identical(mode,"AI") && is.list(z$candidate))
            web_b2_nr_one(z$candidate$.row_id) else "",
          corrected_result=if(identical(mode,"CORRECTED"))correction else "",
          source_location=location,source_evidence=evidence)
      })
      srma_batch_feedback("Saving final verification for all current results…")
      saved<-safe(request("evidence_edit",list(project_id=input$project,
        version_id=input$version,table="__NARRATIVE_BATCH_REVIEW__",
        row_id="__FINAL_VERIFY_ALL__",values=list(
          source_digest=web_b2_nr_one(x$synthesis_execution$source_digest),
          decision="FINAL_VERIFY_ALL",rows=entries))))
      if(is.null(saved)){
        srma_batch_feedback("Verification was not saved. Review the validation message; no partial changes were made.")
        return()
      }
      new_id<-as.character(saved$version_id)
      if(length(new_id)!=1L || !nzchar(new_id)){
        srma_batch_feedback("Saved result did not include a valid new Evidence Version ID.")
        return()
      }
      pending_version_selection(new_id)
      refresh(refresh()+1L)
      srma_batch_feedback("All results verified in one new Evidence Version. Edit and verify again if needed, or finalize and continue.")
      notice("Batch source verification saved; new Evidence Version loading.")
    },ignoreInit=TRUE)
    pending_narrative_final_version <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$srma_batch_continue,{
      shiny::req(input$project,input$version)
      x<-srma_analysis_packet()
      a<-x$.narrative_analysis_assessment
      if(!is.list(a) || as.integer(a$blocking)>0L || as.integer(a$numeric_unverified)>0L ||
         !identical(x$narrative_batch_verification$status,"HUMAN_VERIFIED_EDITABLE")){
        srma_batch_feedback("First complete Final Verification for every result in the active Evidence Version.")
        return()
      }
      srma_batch_feedback("Finalizing Analysis and locking this source-review version…")
      saved<-safe(request("evidence_edit",list(project_id=input$project,
        version_id=input$version,table="__NARRATIVE_BATCH_FREEZE__",
        row_id="__FREEZE_AND_CONTINUE__",values=list(
          source_digest=web_b2_nr_one(x$synthesis_execution$source_digest),
          decision="FREEZE_AND_CONTINUE"))))
      if(is.null(saved)){
        srma_batch_feedback("Analysis was not finalized. The current Evidence Version remains editable.")
        return()
      }
      next_id<-as.character(saved$version_id)
      if(length(next_id)!=1L || !nzchar(next_id)){
        srma_batch_feedback("Could not confirm the finalized Evidence Version ID.")
        return()
      }
      pending_narrative_final_version(next_id)
      pending_version_selection(next_id)
      refresh(refresh()+1L)
      notice("Analysis finalized and locked. Loading the Manuscript working draft.")
    },ignoreInit=TRUE)
    shiny::observeEvent(input$version,{
      target<-pending_narrative_final_version()
      if(!is.null(target) && identical(as.character(input$version),as.character(target))){
        pending_narrative_final_version(NULL)
        nav_section("manuscript")
        shiny::updateTabsetPanel(session,"page",selected="Narrative Manuscript Draft")
      }
    },ignoreInit=TRUE)

    output$srma_narrative_issues_csv <- shiny::downloadHandler(
      filename=function()paste0("srma-narrative-exceptions-",Sys.Date(),".csv"),
      content=function(file){
        x <- srma_analysis_packet()
        a <- if(is.list(x)) x$.narrative_analysis_assessment else NULL
        if(!is.list(a) || identical(a$status,"PENDING"))
          stop("The current narrative source checks are not ready.")
        utils::write.csv(web_b2_narrative_issue_table(a),file,row.names=FALSE,
          na="",fileEncoding="UTF-8")
      })
    output$srma_narrative_draft_md <- shiny::downloadHandler(
      filename=function()paste0("srma-structured-narrative-draft-",Sys.Date(),".md"),
      content=function(file){
        x <- srma_analysis_packet()
        a <- if(is.list(x)) x$.narrative_analysis_assessment else NULL
        if(!is.list(a) || identical(a$status,"PENDING"))
          stop("No current narrative working draft is available.")
        writeLines(web_b2_narrative_markdown(x,a),file,useBytes=TRUE)
      })
    output$srma_narrative_draft_md_2 <- shiny::downloadHandler(
      filename=function()paste0("srma-manuscript-working-draft-",Sys.Date(),".md"),
      content=function(file){
        x <- srma_analysis_packet()
        a <- if(is.list(x)) x$.narrative_analysis_assessment else NULL
        if(!is.list(a) || identical(a$status,"PENDING"))stop("Draft is not ready.")
        writeLines(web_b2_narrative_markdown(x,a),file,useBytes=TRUE)
      })
    output$srma_narrative_manuscript_ui <- shiny::renderUI({
      srma_ui_narrative_manuscript(srma_analysis_packet())
    })
    output$srma_narrative_manuscript_preview <- shiny::renderText({
      x <- srma_analysis_packet()
      a <- if(is.list(x)) x$.narrative_analysis_assessment else NULL
      if(!is.list(a) || identical(a$status,"PENDING"))return("")
      paste(web_b2_narrative_markdown(x,a),collapse="\n")
    })
    shiny::observeEvent(input$srma_narrative_to_manuscript,{
      x <- srma_analysis_packet()
      z <- srma_ui_analysis_status(x)
      a <- if(is.list(x)) x$.narrative_analysis_assessment else NULL
      if(!identical(z$route,"NARRATIVE_ONLY") || !is.list(a) ||
         identical(a$status,"PENDING") || as.integer(a$blocking)>0L){
        notice("Correct source-integrity issues before preparing the manuscript draft.")
        return()
      }
      nav_section("manuscript")
      shiny::updateTabsetPanel(session,"page",selected="Narrative Manuscript Draft")
      notice("Narrative manuscript working draft ready for source-based review. Unverified values remain withheld.")
    },ignoreInit=TRUE)
    shiny::observeEvent(input$srma_narrative_to_studies,{
      nav_section("studies")
      shiny::updateTabsetPanel(session,"page",selected="Screening / Evidence")
      notice("Review risk of bias and source data under Studies.")
    },ignoreInit=TRUE)
    shiny::observeEvent(input$srma_narrative_back_to_analysis,{
      nav_section("analysis")
      shiny::updateTabsetPanel(session,"page",selected="Synthesis Overview")
    },ignoreInit=TRUE)
    shiny::observeEvent(input$srma_narrative_confirm_route,{
      shiny::req(input$project,input$version)
      x <- srma_analysis_packet()
      a <- if(is.list(x)) x$.narrative_analysis_assessment else NULL
      z <- srma_ui_analysis_status(x)
      if(!identical(z$route,"NARRATIVE_ONLY") || !is.list(a) ||
        !identical(a$status,"READY_FOR_DRAFT_ROUTE_CONFIRMATION") ||
        as.integer(a$blocking)>0L){
        srma_narrative_message("Draft-route handoff is not eligible. Reload and inspect source exceptions.")
        return()
      }
      srma_narrative_message("Saving the draft-route handoff as a new Evidence Version…")
      saved <- safe(request("evidence_edit",list(project_id=input$project,
        version_id=input$version,table="__NARRATIVE_DRAFT_ROUTE__",
        row_id="__CONFIRM__",values=list(analysis_digest=a$digest,
        decision="CONFIRM_DRAFT_ROUTE"))))
      if(is.null(saved)){
        srma_narrative_message("Draft handoff could not be saved. Check the App log; no numerical approval was made.")
        return()
      }
      new_id <- as.character(saved$version_id)
      if(length(new_id)!=1L || !nzchar(new_id)){
        srma_narrative_message("Save returned without a valid Evidence Version ID. Inspect the result before retrying.")
        return()
      }
      pending_version_selection(new_id)
      refresh(refresh()+1L)
      srma_narrative_message("Draft route saved as a new Evidence Version. Loading the saved version; numerical and RoB reviews remain open.")
      notice("Narrative draft handoff saved; loading the new Evidence Version.")
    },ignoreInit=TRUE)

    web_c1_server(input,output,session,request,safe,notice,refresh)
    web_nma_server(input,output,session,request,safe,notice,refresh)
    web_pc_server(input,output,session,request,safe,notice,refresh)
    web_study_followup_server(input,output,session,request,safe,notice,refresh)
    web_c2_server(input,output,session,request,safe,notice,refresh)
    srma_qc_attach(input,output,session,request,settings,con)
    web_c3_server(input,output,session,request,safe,notice,refresh)
    web_c4_server(input,output,session,request,safe,notice,refresh)
    web_c5_server(input,output,session,request,safe,notice,refresh,token)
    web_c6_server(input,output,session,request,safe,notice,refresh)
    human_gate_applies <- function(gates) {
      if (is.null(gates) || !nrow(gates) || !"required_operation" %in% names(gates)) return("")
      labels <- c(
        generate_search = "search generation",
        retrieve_pubmed = "PubMed retrieval"
      )
      operations <- unique(as.character(gates$required_operation))
      text <- unname(labels[operations])
      text[is.na(text)] <- gsub("_", " ", operations[is.na(text)])
      paste(text[nzchar(text)], collapse = " · ")
    }

    output$human_decisions_ui <- shiny::renderUI({
      # Human decision controls must remain stable while the user is typing.
      # The general project state polls in the background every 1.5 seconds,
      # so do not make this editable UI depend directly on that polling timer.
      # Rebuild it only when the selected project/version changes or after an
      # explicit workflow refresh (for example, after a saved decision).
      refresh()
      shiny::req(input$project, input$version)
      # Fetch a fresh backend snapshot when this editable UI is explicitly
      # rebuilt. Using isolate(state()) here can return the cached pre-save
      # snapshot, because state() polls independently every 1.5 seconds.
      # A direct view request keeps typing stable between refreshes while
      # making a saved decision visible immediately.
      x <- safe(request("view", list(project_id = input$project))); shiny::req(x)
      version_row <- x$versions[x$versions$id == input$version, , drop = FALSE]
      is_seed <- nrow(version_row) && "kind" %in% names(version_row) && identical(as.character(version_row$kind[[1L]]), "SEED")

      if (is_seed) {
        init_status <- seed_initialization_status()
        latest <- if (!is.null(init_status)) init_status$job else x$jobs[0, , drop = FALSE]
        latest_state <- if (!is.null(init_status)) init_status$state else ""
        loaded <- draft_review()
        loaded_current <- !is.null(loaded) &&
          identical(loaded$project_id, input$project) &&
          identical(loaded$version_id, input$version) &&
          nrow(latest) &&
          identical(loaded$job_id, as.character(latest$id[[1L]]))

        status_ui <- if (latest_state %in% c("QUEUED", "RUNNING")) {
          message_text <- if ("message" %in% names(latest) &&
                              !is.na(latest$message[[1L]]) &&
                              nzchar(trimws(as.character(latest$message[[1L]])))) {
            as.character(latest$message[[1L]])
          } else if (identical(latest_state, "QUEUED")) {
            "The request is waiting to start."
          } else {
            "The toolkit is drafting and checking the review plan."
          }

          shiny::div(
            class = "srma-info srma-info-blue",
            shiny::strong("The toolkit is preparing the review plan."),
            shiny::br(),
            message_text,
            srma_job_progress_ui(latest)
          )
        } else if (identical(latest_state, "COMPLETE")) {
          shiny::div(
            class = "srma-human-complete",
            shiny::h3("Toolkit-generated review plan is ready"),
            shiny::p(
              if (isTRUE(loaded_current))
                "The generated plan has been loaded automatically below. Review the protocol configuration, search concepts, and unresolved methodological choices."
              else
                "The generated plan is ready. It is loading automatically for Human Review."
            ),
            srma_job_progress_ui(latest),
            if (!isTRUE(loaded_current))
              shiny::actionButton("load_seed_plan", "Load review plan", class = "btn-primary")
          )
        } else if (latest_state %in% c("FAILED", "USER_ACTION_REQUIRED")) {
          shiny::div(
            class = "srma-protocol-guidance srma-protocol-guidance-block",
            shiny::strong("Review-plan preparation needs attention."),
            shiny::br(),
            if ("message" %in% names(latest) &&
                !is.na(latest$message[[1L]]) &&
                nzchar(trimws(as.character(latest$message[[1L]]))))
              as.character(latest$message[[1L]])
            else
              "Your research topic is saved, but the review plan could not be prepared.",
            srma_job_progress_ui(latest),
            shiny::div(
              style = "margin-top:10px;",
              shiny::actionButton("prepare_seed_plan", "Try preparing the review plan again", class = "btn-primary")
            )
          )
        } else {
          shiny::div(
            class = "srma-info srma-info-amber",
            shiny::strong("The project seed is saved; the review plan has not been prepared yet."),
            shiny::br(),
            "The toolkit will draft the rest of the review plan automatically.",
            shiny::div(style = "margin-top:10px;", shiny::actionButton("prepare_seed_plan", "Prepare review plan", class = "btn-primary"))
          )
        }

        return(shiny::div(
          class = "srma-human-wrap",
          shiny::div(
            class = "srma-human-heading",
            shiny::h2("Human Review"),
            shiny::p("Start a new review with a few basic details. The toolkit then drafts the protocol, and you review the draft and any open decisions.")
          ),
          shiny::div(
            class = "srma-review-record",
            shiny::h3("Agent-driven Review Setup"),
            shiny::p("Steps: research topic → toolkit drafts the plan → you review and approve → protocol registration."),
            status_ui
          )
        ))
      }

      pending <- x$gates[x$gates$version_id == input$version & x$gates$status == "PENDING", , drop = FALSE]
      # Revised search concepts are approved where they are reviewed (Studies →
      # Search & Import); approving the configuration gate here would not
      # activate them.
      concept_draft <- nrow(version_row) && "origin_kind" %in% names(version_row) &&
        identical(as.character(version_row$origin_kind[[1L]]), "MANUAL_DRAFT")
      if (concept_draft) pending <- pending[pending$gate_type != "configuration_human_review", , drop = FALSE]
      config_gates <- pending[pending$gate_type == "configuration_human_review", , drop = FALSE]
      protocol_gates <- pending[pending$gate_type == "protocol_registration", , drop = FALSE]
      known <- pending$gate_type %in% c("configuration_human_review", "protocol_registration")
      other <- pending[!known, , drop = FALSE]
      count <- srma_pending_decision_count(pending)

      shiny::div(
        class = "srma-human-wrap",
        shiny::div(
          class = "srma-human-heading",
          shiny::h2("Human Review"),
          shiny::p("Scientific decisions remain under your control. Complete the items below before the review can continue.")
        ),
        if (concept_draft) shiny::div(
          class = "srma-protocol-guidance srma-protocol-guidance-block",
          shiny::h3("Revised search concepts are waiting for approval"),
          shiny::p("Open Studies → Search & Import, review the revised concepts there and approve them. The database searches are then created from them."),
          shiny::actionButton("concept_draft_go_search", "Go to Search & Import", class = "btn-primary")
        ),
        if (count == 0L && !concept_draft) {
          shiny::div(
            class = "srma-human-complete",
            shiny::h3("No human decisions are pending"),
            shiny::p("This saved version has no pending initial review decisions. Return to the Dashboard to continue the workflow.")
          )
        } else {
          shiny::tagList(
            shiny::div(
              class = "srma-human-summary",
              shiny::strong(count),
              if (count == 1L) "decision needs your attention." else "decisions need your attention."
            ),
            if (nrow(config_gates)) srma_human_decision_card(
              "configuration_review",
              "Review configuration",
              "Confirm that the review question, eligibility criteria, outcomes, and selected databases represent the systematic review you intend to conduct.",
              "literature search begins",
              "Reason / notes *"
            ),
            if (nrow(protocol_gates)) srma_protocol_registration_card(),
            if (nrow(other)) shiny::div(
              class = "srma-human-fallback",
              shiny::strong("Other approvals"),
              shiny::p("These are approved on the page where the work is done."),
              srma_other_approvals_ui(other)
            )
          )
        }
      )
    })

    # Keep the Human Review container rendered while another section is open.
    # Its editable controls still rebuild only on explicit refresh/project/version
    # changes, so typing stability is preserved.
    shiny::outputOptions(output, "human_decisions_ui", suspendWhenHidden = FALSE)

    shiny::observeEvent(input$prepare_seed_plan, {
      shiny::req(input$project, input$version)
      id <- safe(request("submit", list(
        project_id = input$project,
        version_id = input$version,
        operation = "initialize_project"
      )))
      if (!is.null(id)) {
        refresh(refresh() + 1L)
        notice("Preparing the review plan in the background.")
      }
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$load_seed_plan, {
      shiny::req(input$project, input$version)
      x <- safe(request("view", list(project_id = input$project))); shiny::req(x)
      jobs <- x$jobs[
        x$jobs$version_id == input$version &
          x$jobs$operation == "initialize_project" &
          x$jobs$state == "COMPLETE",
        , drop = FALSE
      ]
      if (nrow(jobs) && "created_at" %in% names(jobs)) jobs <- jobs[order(jobs$created_at, decreasing = TRUE), , drop = FALSE]
      if (!nrow(jobs)) {
        notice("The toolkit-generated review plan is not ready yet.")
        return()
      }
      job_id <- as.character(jobs$id[[1L]])
      canonical <- safe(request("initialization_review", list(
        project_id = input$project,
        version_id = input$version,
        job_id = job_id
      )))
      if (is.null(canonical)) return()
      cfg <- tryCatch(
        yaml::yaml.load(canonical$config, eval.expr = FALSE),
        error = function(e) NULL
      )
      if (is.null(cfg)) {
        notice("The drafted review plan could not be read. Ask your administrator to check it.")
        return()
      }
      draft_review(list(
        project_id = input$project,
        version_id = input$version,
        job_id = job_id,
        configuration = cfg,
        canonical = canonical,
        agent_driven = TRUE
      ))
      notice("Toolkit-generated review plan loaded. Review the proposal and resolve only the listed Human Decisions before activation.")
    }, ignoreInit = TRUE)

    output$human_review_record <- shiny::renderUI({
      refresh()
      shiny::req(input$project, input$version)
      x <- safe(request("view", list(project_id = input$project))); shiny::req(x)
      decided <- x$gates[
        x$gates$version_id == input$version &
          x$gates$status %in% c("APPROVED", "REJECTED") &
          x$gates$gate_type %in% c("configuration_human_review", "protocol_registration"),
        , drop = FALSE
      ]
      if (!nrow(decided)) return(NULL)
      pending_initial <- x$gates[
        x$gates$version_id == input$version &
          x$gates$status == "PENDING" &
          x$gates$gate_type %in% c("configuration_human_review", "protocol_registration"),
        , drop = FALSE
      ]

      cfg <- safe(request("configuration", list(project_id = input$project, version_id = input$version)))
      value_text <- function(v) {
        if (is.null(v) || !length(v)) return("Not specified")
        if (is.list(v) && !is.null(v$description)) v <- v$description
        y <- trimws(paste(unlist(v), collapse = "; "))
        if (nzchar(y)) y else "Not specified"
      }
      record_summary_item <- function(label, value, full = FALSE) {
        shiny::div(
          class = paste("srma-summary-item", if (isTRUE(full)) "full" else ""),
          shiny::span(class = "srma-summary-label", label),
          shiny::div(class = "srma-summary-value", value)
        )
      }
      gate_record <- function(type, title) {
        rows <- decided[decided$gate_type == type, , drop = FALSE]
        if (!nrow(rows)) return(NULL)
        row <- rows[1, , drop = FALSE]
        reviewer <- if ("reviewer_name" %in% names(row) && !is.na(row$reviewer_name[[1]]) && nzchar(row$reviewer_name[[1]])) row$reviewer_name[[1]] else row$reviewer_id[[1]]
        when <- if ("decided_at" %in% names(row) && !is.na(row$decided_at[[1]])) row$decided_at[[1]] else ""
        rationale <- if ("rationale" %in% names(row) && !is.na(row$rationale[[1]]) && nzchar(row$rationale[[1]])) row$rationale[[1]] else "No rationale recorded."
        shiny::div(
          class = "srma-record-card",
          shiny::h4(title),
          shiny::div(class = "srma-record-meta", paste(row$status[[1]], "·", reviewer, if (nzchar(when)) paste("·", when) else "")),
          shiny::p(rationale, class = "srma-record-rationale")
        )
      }

      config_summary <- if (is.null(cfg)) NULL else shiny::div(
        class = "srma-summary-section",
        shiny::h4("Saved review configuration"),
        shiny::div(
          class = "srma-summary-grid",
          record_summary_item("Review title", value_text(cfg$project$title), TRUE),
          record_summary_item("Review question", value_text(cfg$research_question$question), TRUE),
          record_summary_item("Population", value_text(cfg$research_question$population), TRUE),
          record_summary_item("Intervention / exposure", value_text(cfg$research_question$intervention), TRUE),
          record_summary_item("Comparator", value_text(cfg$research_question$comparator), TRUE),
          record_summary_item("Primary outcomes", value_text(cfg$research_question$outcomes$primary), TRUE),
          record_summary_item("Study designs", value_text(cfg$eligibility$study_designs$include), TRUE),
          record_summary_item("Databases", paste(srma_database_labels(cfg$search$databases, names(Filter(function(z) if (is.list(z)) isTRUE(z$enabled) else isTRUE(z), cfg$search$databases))), collapse = ", "), TRUE)
        )
      )

      shiny::div(
        class = "srma-human-wrap",
        shiny::div(
          class = "srma-review-record",
          shiny::h3("Human Review Record"),
          shiny::p("Decisions already made for this version (read-only)."),
          shiny::div(
            class = "srma-record-grid",
            gate_record("configuration_human_review", "Review configuration"),
            gate_record("protocol_registration", "Protocol registration")
          ),
          config_summary,
          if (!nrow(pending_initial)) shiny::div(
            class = "srma-human-card-actions",
            shiny::actionButton(
              "continue_to_canonical_search",
              "Continue to Studies",
              class = "btn-primary"
            )
          )
        )
      )
    })

    shiny::observeEvent(input$continue_to_canonical_search, {
      nav_section("studies")
      shiny::updateTabsetPanel(session, "page", selected = "Search / Study Import")
    }, ignoreInit = TRUE)

    # Its own id: Shiny skips binding a button whose id is still bound
    # elsewhere, and this one and "Continue to Studies" sit in two outputs
    # that re-render together when the version changes.
    shiny::observeEvent(input$concept_draft_go_search, {
      nav_section("studies")
      shiny::updateTabsetPanel(session, "page", selected = "Search / Study Import")
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$open_approval_page, {
      page <- as.character(input$open_approval_page)
      if (!page %in% unlist(nav_sections)) return()
      nav_section(nav_section_for_page(page))
      shiny::updateTabsetPanel(session, "page", selected = page)
    }, ignoreInit = TRUE)

    record_gate_group <- function(gate_type, decision, rationale, success_message) {
      shiny::req(input$project, input$version)
      decision <- if (is.null(decision)) "" else as.character(decision)
      rationale <- if (is.null(rationale)) "" else trimws(as.character(rationale))
      if (!decision %in% c("APPROVED", "REJECTED") || !nzchar(rationale)) {
        notice("Choose a decision and provide the required reason or registration reference.")
        return(invisible(FALSE))
      }
      x <- state(); shiny::req(x)
      gates <- x$gates[
        x$gates$version_id == input$version &
          x$gates$status == "PENDING" &
          x$gates$gate_type == gate_type,
        , drop = FALSE
      ]
      if (!nrow(gates)) {
        notice("This human review decision has already been recorded for the selected version.")
        return(invisible(FALSE))
      }
      for (gate_id in gates$id) {
        done <- safe({
          request("decide_gate", list(
            project_id = input$project,
            gate_id = gate_id,
            decision = decision,
            rationale = rationale
          ))
          TRUE
        })
        if (!isTRUE(done)) return(invisible(FALSE))
      }
      refresh(refresh() + 1L)
      notice(success_message)
      invisible(TRUE)
    }

    shiny::observeEvent(input$save_configuration_review, {
      if (isTRUE(record_gate_group(
        "configuration_human_review",
        input$configuration_review_decision,
        input$configuration_review_rationale,
        "Configuration review recorded for this saved version."
      ))) {
        shiny::updateRadioButtons(session, "configuration_review_decision", selected = character())
        shiny::updateTextAreaInput(session, "configuration_review_rationale", value = "")
      }
    })

    shiny::observeEvent(input$confirm_protocol_in_progress, {
      status <- if (is.null(input$protocol_registration_status)) "" else as.character(input$protocol_registration_status)
      if (!identical(status, "IN_PROGRESS")) return()

      rationale <- paste0(
        "Registration status: In progress\n",
        "Registry: PROSPERO\n",
        "External submission has been initiated; final registration ID is pending."
      )

      if (isTRUE(record_gate_group(
        "protocol_registration",
        "APPROVED",
        rationale,
        "PROSPERO submission recorded as in progress. Literature search can continue while the final registration ID is pending."
      ))) {
        shiny::updateRadioButtons(session, "protocol_registration_status", selected = character())
        nav_section("studies")
        shiny::updateTabsetPanel(session, "page", selected = "Search / Study Import")
      }
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$confirm_protocol_unregistered, {
      status <- if (is.null(input$protocol_registration_status)) "" else as.character(input$protocol_registration_status)
      if (!identical(status, "NOT_REGISTERED")) return()
      reason <- if (is.null(input$protocol_unregistered_reason)) "" else trimws(as.character(input$protocol_unregistered_reason))
      if (nchar(reason) < 15L || nchar(reason) > 2000L) {
        notice("Enter the reason the review is not registered (15-2000 characters).")
        return()
      }
      if (!isTRUE(input$protocol_unregistered_ack)) {
        notice("Confirm that the review is not registered and that this will be reported.")
        return()
      }

      rationale <- paste0(
        "Registration status: Not registered\n",
        "Reason: ", gsub("[\r\n]+", " ", reason), "\n",
        "The review protocol was not registered; the manuscript must report this (PRISMA 2020 item 24a)."
      )

      if (isTRUE(record_gate_group(
        "protocol_registration",
        "APPROVED",
        rationale,
        "Recorded that the review is not registered. Literature search can continue; the manuscript will report the review as not registered."
      ))) {
        shiny::updateRadioButtons(session, "protocol_registration_status", selected = character())
        shiny::updateTextAreaInput(session, "protocol_unregistered_reason", value = "")
        shiny::updateCheckboxInput(session, "protocol_unregistered_ack", value = FALSE)
        nav_section("studies")
        shiny::updateTabsetPanel(session, "page", selected = "Search / Study Import")
      }
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$confirm_protocol_registration, {
      status <- if (is.null(input$protocol_registration_status)) "" else as.character(input$protocol_registration_status)
      if (!identical(status, "REGISTERED")) {
        notice("Protocol registration stays open until you confirm a completed registration.")
        return()
      }

      registry <- if (is.null(input$protocol_registry)) "" else trimws(as.character(input$protocol_registry))
      reference <- if (is.null(input$protocol_registration_reference)) "" else trimws(as.character(input$protocol_registration_reference))
      notes <- if (is.null(input$protocol_registration_notes)) "" else trimws(as.character(input$protocol_registration_notes))

      if (!nzchar(registry) || !nzchar(reference)) {
        notice("Choose the registry and enter the registration ID or URL before confirming registration.")
        return()
      }

      registry_label <- if (identical(registry, "PROSPERO")) "PROSPERO" else "Other accepted registry"
      rationale <- paste0(
        "Registration status: Registered\n",
        "Registry: ", registry_label, "\n",
        "Registration ID or URL: ", reference,
        if (nzchar(notes)) paste0("\nNotes: ", notes) else ""
      )

      if (isTRUE(record_gate_group(
        "protocol_registration",
        "APPROVED",
        rationale,
        "Protocol registration confirmed for this saved version. Literature search can continue."
      ))) {
        shiny::updateRadioButtons(session, "protocol_registration_status", selected = character())
        shiny::updateSelectInput(session, "protocol_registry", selected = "PROSPERO")
        shiny::updateTextInput(session, "protocol_registration_reference", value = "")
        shiny::updateTextAreaInput(session, "protocol_registration_notes", value = "")
        nav_section("studies")
        shiny::updateTabsetPanel(session, "page", selected = "Search / Study Import")
      }
    })

    shiny::observeEvent(input$prepare_prospero_registration, {
      shiny::req(input$project, input$version)
      id <- safe(request("submit", list(
        project_id = input$project,
        version_id = input$version,
        operation = "prepare_prospero"
      )))
      if (!is.null(id)) {
        refresh(refresh() + 1L)
        notice("Preparing the PROSPERO draft. You can leave this page while it runs.")
      }
    })

    output$prospero_preparation_ui <- shiny::renderUI({
      shiny::invalidateLater(1800, session)
      shiny::req(input$project, input$version)
      x <- safe(request("view", list(project_id = input$project))); shiny::req(x)
      status <- if (is.list(x$prospero) && input$version %in% names(x$prospero)) x$prospero[[input$version]] else NULL
      if (is.null(status) || identical(status$state, "NOT_STARTED")) return(NULL)

      if (status$state %in% c("QUEUED", "RUNNING")) {
        return(shiny::div(
          class = "srma-prospero-panel",
          shiny::h4("PROSPERO preparation"),
          shiny::p(status$message),
          shiny::div(class = "srma-prospero-metric", paste0("Progress: ", status$progress, "%"))
        ))
      }

      if (identical(status$state, "FAILED")) {
        return(shiny::div(
          class = "srma-protocol-guidance srma-protocol-guidance-warn",
          shiny::strong("PROSPERO draft was not created."),
          shiny::br(),
          "You can try Prepare PROSPERO registration again. If it keeps failing, ask your administrator."
        ))
      }

      counts <- status$counts
      metric <- function(key, label) {
        value <- if (is.list(counts) && !is.null(counts[[key]])) counts[[key]] else 0L
        shiny::span(class = "srma-prospero-metric", paste0(label, ": ", value))
      }
      required <- status$user_required
      required_items <- if (is.list(required) && length(required)) {
        shiny::tags$ul(
          class = "srma-prospero-required",
          lapply(required, function(item) {
            label <- if (!is.null(item$label) && nzchar(item$label)) item$label else item$key
            section <- if (!is.null(item$section) && nzchar(item$section)) paste0(" — ", item$section) else ""
            shiny::tags$li(paste0(label, section))
          })
        )
      } else {
        shiny::p("No fields need your input.")
      }

      shiny::div(
        class = "srma-prospero-panel",
        shiny::h4("PROSPERO draft ready"),
        shiny::p("The toolkit prepared a nearly complete registration form. Check the filled-in fields and complete the ones marked as needing your input before submitting."),
        shiny::div(
          class = "srma-prospero-metrics",
          metric("AUTO_POLICY", "AUTO policy"),
          metric("AUTO_INFERRED", "AUTO inferred"),
          metric("AUTO+EDITED", "AUTO + edited"),
          metric("USER_REQUIRED", "USER REQUIRED"),
          metric("SYSTEM_OUTPUT", "System output")
        ),
        shiny::strong("Items that still need human input"),
        required_items,
        shiny::p(
          "Download the working workbook, complete/verify the marked fields, and submit the registration at PROSPERO. After submission is initiated, select Registration in progress to continue to search preparation; a completed registration can be recorded once the final ID is available."
        ),
        shiny::div(
          class = "srma-prospero-actions",
          if (is.character(status$draft_artifact_id) && length(status$draft_artifact_id) == 1L && nzchar(status$draft_artifact_id)) shiny::downloadButton("prospero_draft_download", "Download PROSPERO draft"),
          shiny::tags$a(
            class = "srma-prospero-link",
            href = "https://www.crd.york.ac.uk/prospero/",
            target = "_blank",
            rel = "noopener noreferrer",
            "Open PROSPERO registration"
          )
        )
      )
    })

    output$prospero_draft_download <- shiny::downloadHandler(
      filename = function() "prospero_autofilled.xlsx",
      content = function(file) {
        shiny::req(input$project, input$version)
        x <- safe(request("view", list(project_id = input$project))); shiny::req(x)
        status <- if (is.list(x$prospero) && input$version %in% names(x$prospero)) x$prospero[[input$version]] else NULL
        shiny::req(status, status$draft_artifact_id)
        ok <- safe(request("download", list(
          project_id = input$project,
          artifact_id = status$draft_artifact_id,
          destination = file
        )))
        if (is.null(ok)) stop("The PROSPERO draft is unavailable.", call. = FALSE)
      }
    )

    # Generic validation submit. Its button was on a hidden, unreachable tab that
    # has been removed; the handler stays because the security contract tests
    # (web/tests/run.R, web/tests/b1_security.R) exercise submit/CSRF through it.
    shiny::observeEvent(input$run, {
      shiny::req(input$project, input$version)
      id <- safe(request("submit", list(project_id = input$project, version_id = input$version)))
      if (!is.null(id)) notice("Request saved. Processing continues when you leave this page.")
    })
    results_operation_label <- function(operation) {
      labels <- c(
        initialize_project = "Review setup",
        prepare_prospero = "PROSPERO",
        generate_search = "Search strategies",
        retrieve_pubmed = "PubMed retrieval",
        validate_database_inputs = "Database search check",
        merge_deduplicate = "Merge & deduplication",
        prepare_screening = "Screening preparation",
        finalize_screening = "Screening finalization",
        find_free_pdfs = "Free PDF search",
        register_fulltext = "Full-text review",
        finalize_included_studies = "Included studies",
        extract_data = "Data extraction",
        assess_risk_of_bias = "Risk of bias",
        run_meta_analysis = "Meta-analysis",
        run_network_meta_analysis = "Network meta-analysis",
        generate_figures = "Figures",
        generate_tables = "Tables",
        generate_manuscript = "Manuscript",
        generate_final_manuscript = "Manuscript",
        generate_manuscript_docx = "Manuscript (Word)",
        validate_bound_r40 = "Manuscript check",
        run_final_qc = "Final QC",
        build_release_package = "Release package"
      )
      operation <- as.character(operation)
      hit <- unname(labels[operation])
      missing <- is.na(hit) | !nzchar(hit)
      hit[missing] <- gsub("_", " ", operation[missing], fixed = TRUE)
      hit
    }

    # Files a researcher opens (Word, Excel, tables, figures, PDFs). Records the
    # toolkit keeps for its own checks stay listed under "Show technical records too".
    results_researcher_file <- srma_researcher_file

    results_rows <- shiny::reactive({
      x <- state()
      shiny::req(x)
      a <- x$artifacts
      if (is.null(a) || !nrow(a)) return(data.frame())

      if (!"job_id" %in% names(a)) a$job_id <- ""
      if (!"version_id" %in% names(a)) a$version_id <- ""
      if (!"type" %in% names(a)) a$type <- ""
      if (!"status" %in% names(a)) a$status <- ""
      if (!"created_at" %in% names(a)) a$created_at <- ""

      operations <- rep("", nrow(a))
      if (!is.null(x$jobs) && nrow(x$jobs) && all(c("id", "operation") %in% names(x$jobs))) {
        idx <- match(a$job_id, x$jobs$id)
        ok <- !is.na(idx)
        operations[ok] <- as.character(x$jobs$operation[idx[ok]])
      }

      version_number <- rep("", nrow(a))
      if (!is.null(x$versions) && nrow(x$versions) && all(c("id", "version") %in% names(x$versions))) {
        idx <- match(a$version_id, x$versions$id)
        ok <- !is.na(idx)
        version_number[ok] <- as.character(x$versions$version[idx[ok]])
      }

      current <- if (srma_has_text(input$version)) {
        as.character(a$version_id) == as.character(input$version[[1L]])
      } else {
        rep(FALSE, nrow(a))
      }
      current[is.na(current)] <- FALSE
      created <- as.character(a$created_at)
      created[is.na(created)] <- ""

      data.frame(
        artifact_id = as.character(a$id),
        current = current,
        stage = results_operation_label(operations),
        file = basename(as.character(a$logical_name)),
        type = as.character(a$type),
        version = ifelse(nzchar(version_number), paste0("v", version_number), ""),
        status = as.character(a$status),
        created = created,
        stringsAsFactors = FALSE
      )
    })

    # The project state is polled every 1.5 s; re-sending this (often very long)
    # list each time kept the browser and server busy. Send it only on change.
    artifact_choices_sent <- NULL
    shiny::observe({
      rows <- results_rows()
      if (nrow(rows) && !isTRUE(input$results_show_all))
        rows <- rows[results_researcher_file(rows$file), , drop = FALSE]
      choices <- if (nrow(rows)) {
        order_idx <- order(!rows$current, -xtfrm(rows$created))
        rows2 <- rows[order_idx, , drop = FALSE]
        labels <- paste0(
          ifelse(rows2$current, "This version · ", ""),
          ifelse(nzchar(rows2$stage), paste0(rows2$stage, " · "), ""), rows2$file,
          ifelse(nzchar(rows2$version), paste0(" · ", rows2$version), "")
        )
        setNames(rows2$artifact_id, labels)
      } else {
        character()
      }

      current_selected <- shiny::isolate(input$artifact)
      selected <- if (!is.null(current_selected) && current_selected %in% unname(choices)) {
        current_selected
      } else if (length(choices)) {
        unname(choices[[1L]])
      } else {
        character()
      }

      if (identical(choices, artifact_choices_sent) && identical(selected, current_selected)) return(invisible(NULL))
      artifact_choices_sent <<- choices
      shiny::updateSelectInput(
        session,
        "artifact",
        choices = choices,
        selected = selected
      )
    })
    output$results_library_header <- shiny::renderUI({
      x <- state()
      shiny::req(x)

      rows <- results_rows()
      if (nrow(rows) && !isTRUE(input$results_show_all))
        rows <- rows[results_researcher_file(rows$file), , drop = FALSE]
      current_rows <- if (nrow(rows)) rows[rows$current, , drop = FALSE] else rows

      version_label <- ""
      if (!is.null(input$version) && nzchar(input$version) &&
          !is.null(x$versions) && nrow(x$versions) &&
          all(c("id", "version") %in% names(x$versions))) {
        hit <- x$versions[x$versions$id == input$version, , drop = FALSE]
        if (nrow(hit)) version_label <- hit$label[[1L]]
      }

      shiny::div(
        class = "srma-results-header",
        shiny::h3("Results Library"),
        shiny::p(
          "Review and download the files produced by the SR-MA workflow. Files for the current version are shown first; files from earlier versions stay available."
        ),
        shiny::div(
          class = "srma-results-summary",
          shiny::div(
            class = "srma-results-metric",
            shiny::strong(nrow(rows)),
            shiny::span("result files")
          ),
          shiny::div(
            class = "srma-results-metric",
            shiny::strong(nrow(current_rows)),
            shiny::span("files in selected version")
          )
        ),
        if (nzchar(version_label)) shiny::div(
          class = "srma-results-current",
          shiny::strong(paste0("Selected: ", version_label)),
          " — its files are marked \u2713 below."
        ),
        if (!nrow(rows)) shiny::div(
          class = "srma-results-empty",
          "No registered result files are available yet."
        )
      )
    })

    output$results_library_table <- shiny::renderTable({
      rows <- results_rows()
      if (!nrow(rows)) return(NULL)

      rows <- rows[order(!rows$current, -xtfrm(rows$created)), , drop = FALSE]
      if (!isTRUE(input$results_show_all))
        rows <- rows[results_researcher_file(rows$file), , drop = FALSE]
      if (!nrow(rows)) return(data.frame(Message = "No result files yet. Tick Show technical records too to see the toolkit's own records."))
      created <- srma_local_time(rows$created)
      out <- data.frame(
        `This version` = ifelse(rows$current, "\u2713", ""),
        Step = rows$stage,
        File = rows$file,
        Type = rows$type,
        Version = rows$version,
        Status = srma_plain_text(rows$status),
        Created = created,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      # Columns with nothing recorded only add noise.
      out[, vapply(out, function(v) any(nzchar(v)), logical(1)) | names(out) %in% c("File", "Created"), drop = FALSE]
    }, striped = TRUE, bordered = FALSE, hover = TRUE, spacing = "s")

    shiny::observeEvent(input$view_pubmed_results, {
      shiny::req(input$project, input$version)
      x <- state()
      shiny::req(x)

      jobs <- x$jobs[
        x$jobs$version_id %in% srma_version_chain(x$versions, input$version) &
          x$jobs$operation == "retrieve_pubmed" &
          x$jobs$state == "COMPLETE",
        , drop = FALSE
      ]

      if (nrow(jobs)) {
        if ("created_at" %in% names(jobs)) {
          jobs <- jobs[order(jobs$created_at, decreasing = TRUE), , drop = FALSE]
        }
        pubmed_job_id <- as.character(jobs$id[[1L]])
        hits <- x$artifacts[
          x$artifacts$job_id == pubmed_job_id,
          , drop = FALSE
        ]
        if (nrow(hits)) {
          shiny::updateSelectInput(
            session,
            "artifact",
            selected = as.character(hits$id[[1L]])
          )
        }
      }

      nav_section("review_export")
      shiny::updateTabsetPanel(session, "page", selected = "Results / Artifacts")
      notice("PubMed results are under Results.")
    }, ignoreInit = TRUE)

    output$download <- shiny::downloadHandler(filename = function() {
      x <- state(); shiny::req(x); name <- x$artifacts$logical_name[x$artifacts$id == input$artifact]
      if (length(name)) basename(name[1]) else "result.txt"
    }, content = function(file) {
      if (is.null(safe(request("download", list(project_id = input$project, artifact_id = input$artifact, destination = file)))))
        stop("This download is unavailable.", call. = FALSE)
    })
    wizard_text <- function(x, fallback = "Not specified") {
      if (is.null(x) || !length(x)) return(fallback)
      value <- paste(as.character(x), collapse = "\n")
      if (!nzchar(trimws(value))) fallback else value
    }

    wizard_multiline <- function(x, fallback = "Not specified") {
      value <- wizard_text(x, "")
      if (!nzchar(value)) return(fallback)
      parts <- trimws(strsplit(value, "\n", fixed = TRUE)[[1L]])
      parts <- parts[nzchar(parts)]
      if (!length(parts)) fallback else paste(parts, collapse = "\n")
    }

    wizard_capture <- function(step = wizard_step()) {
      capture <- function(name, current) {
        value <- input[[name]]
        if (is.null(value)) current else value
      }

      if (identical(step, 1L)) {
        wizard_values$workspace <- capture("workspace", wizard_values$workspace)
        wizard_values$title <- capture("title", wizard_values$title)
        wizard_values$canonical_id <- capture("canonical_id", wizard_values$canonical_id)
        wizard_values$investigator <- capture("investigator", wizard_values$investigator)
        wizard_values$framework <- capture("framework", wizard_values$framework)
        wizard_values$question <- capture("question", wizard_values$question)
      } else if (identical(step, 2L)) {
        wizard_values$population <- capture("population", wizard_values$population)
        wizard_values$intervention <- capture("intervention", wizard_values$intervention)
        wizard_values$comparator <- capture("comparator", wizard_values$comparator)
        wizard_values$primary <- capture("primary", wizard_values$primary)
        wizard_values$secondary <- capture("secondary", wizard_values$secondary)
      } else if (identical(step, 3L)) {
        wizard_values$designs <- capture("designs", wizard_values$designs)
        wizard_values$inclusion <- capture("inclusion", wizard_values$inclusion)
        wizard_values$exclusion <- capture("exclusion", wizard_values$exclusion)
        wizard_values$reason <- capture("reason", wizard_values$reason)
        wizard_values$language <- capture("language", wizard_values$language)
      } else if (identical(step, 4L)) {
        wizard_values$databases <- capture("databases", wizard_values$databases)
        wizard_values$inception <- isTRUE(capture("inception", wizard_values$inception))
        wizard_values$start_date <- capture("start_date", wizard_values$start_date)
        wizard_values$end_date <- capture("end_date", wizard_values$end_date)
      }
      invisible(TRUE)
    }

    reset_wizard <- function(keep_workspace = TRUE) {
      workspace <- if (isTRUE(keep_workspace)) wizard_values$workspace else NULL
      wizard_values$workspace <- workspace
      wizard_values$title <- ""
      wizard_values$topic <- ""
      wizard_values$canonical_id <- paste0("review-", substr(web_id(), 1, 12))
      wizard_values$investigator <- ""
      wizard_values$framework <- "PICO"
      wizard_values$question <- ""
      wizard_values$population <- ""
      wizard_values$intervention <- ""
      wizard_values$comparator <- ""
      wizard_values$primary <- ""
      wizard_values$secondary <- ""
      wizard_values$designs <- ""
      wizard_values$inclusion <- ""
      wizard_values$exclusion <- ""
      wizard_values$reason <- ""
      wizard_values$language <- ""
      wizard_values$databases <- character()
      wizard_values$inception <- TRUE
      wizard_values$start_date <- ""
      wizard_values$end_date <- ""
      wizard_step(1L)
      wizard_errors(character())
      invisible(TRUE)
    }

    wizard_progress_ui <- function(step) {
      labels <- c("Review basics", "Research question", "Eligibility", "Search sources", "Check & save")
      shiny::div(
        class = "srma-wizard-progress",
        lapply(seq_along(labels), function(i) {
          status <- if (i < step) "done" else if (i == step) "active" else ""
          shiny::div(
            class = paste("srma-wizard-step", status),
            paste0(i, ". ", labels[[i]])
          )
        })
      )
    }

    wizard_footer_ui <- function(step) {
      if (identical(step, 1L)) {
        return(shiny::div(
          class = "srma-wizard-footer",
          shiny::actionButton("wizard_cancel", "Cancel", class = "btn-outline-secondary"),
          shiny::div(
            class = "srma-wizard-footer-right",
            shiny::actionButton("wizard_next", "Continue", class = "btn-primary")
          )
        ))
      }

      if (step < 5L) {
        return(shiny::div(
          class = "srma-wizard-footer",
          shiny::actionButton("wizard_back", "Back", class = "btn-outline-secondary"),
          shiny::div(
            class = "srma-wizard-footer-right",
            shiny::actionButton("wizard_next", "Continue", class = "btn-primary")
          )
        ))
      }

      save_label <- if (is.null(editing())) "Create systematic review" else "Save changes"
      shiny::div(
        class = "srma-wizard-footer",
        shiny::actionButton("wizard_back", "Back", class = "btn-outline-secondary"),
        shiny::div(
          class = "srma-wizard-footer-right",
          if (!is.null(editing())) shiny::actionButton("new_draft", "Create as separate review", class = "btn-outline-secondary"),
          shiny::actionButton("save", save_label, class = "btn-primary")
        )
      )
    }

    summary_item <- function(label, value, full = FALSE) {
      shiny::div(
        class = paste("srma-summary-item", if (isTRUE(full)) "full" else ""),
        shiny::span(class = "srma-summary-label", label),
        shiny::div(class = "srma-summary-value", value)
      )
    }

    summary_section <- function(title, ...) {
      shiny::div(
        class = "srma-summary-section",
        shiny::h4(title),
        shiny::div(class = "srma-summary-grid", ...)
      )
    }

    field_error <- function(key, message) {
      if (!key %in% wizard_errors()) return(NULL)
      shiny::div(class = "srma-field-error", message)
    }

    output$wizard <- shiny::renderUI({
      shiny::req(token())
      workspaces <- safe(request("workspaces"))
      shiny::req(!is.null(workspaces), nrow(workspaces) > 0L)

      if (is.null(wizard_values$workspace) || !wizard_values$workspace %in% workspaces$id) {
        wizard_values$workspace <- workspaces$id[[1L]]
      }

      step <- wizard_step()
      workspace_ui <- if (nrow(workspaces) > 1L) {
        shiny::selectInput(
          "workspace", "Workspace",
          choices = setNames(workspaces$id, workspaces$name),
          selected = wizard_values$workspace,
          width = "100%"
        )
      } else {
        shiny::div(
          style = "display:none",
          shiny::selectInput(
            "workspace", NULL,
            choices = setNames(workspaces$id, workspaces$name),
            selected = wizard_values$workspace
          )
        )
      }

      if (is.null(editing())) {
        return(shiny::div(
          class = "srma-wizard-wrap",
          shiny::div(
            class = "srma-wizard-heading",
            shiny::h2("New Systematic Review"),
            shiny::p("Start with your research question. The toolkit will draft the rest of the review plan.")
          ),
          shiny::div(
            class = "srma-wizard-progress",
            shiny::div(class = "srma-wizard-step active", "1. Research question"),
            shiny::div(class = "srma-wizard-step", "2. Toolkit drafts the plan"),
            shiny::div(class = "srma-wizard-step", "3. You approve the plan"),
            shiny::div(class = "srma-wizard-step", "4. Protocol registration")
          ),
          shiny::div(
            class = "srma-wizard-card",
            shiny::div(class = "srma-wizard-kicker", "Your review"),
            shiny::h3("Tell the toolkit what review you want to conduct", class = "srma-wizard-title"),
            shiny::p(
              "You do not need to write the PICO, eligibility criteria, outcomes or search concepts here. The toolkit drafts them from these details and asks you only about open choices.",
              class = "srma-wizard-subtitle"
            ),
            shiny::div(
              class = "srma-form-grid",
              shiny::div(class = "srma-form-full", workspace_ui),
              shiny::div(
                class = "srma-form-full",
                shiny::textAreaInput(
                  "topic",
                  srma_required_label("Research topic / question"),
                  value = wizard_values$topic,
                  rows = 5,
                  width = "100%",
                  placeholder = "Describe the systematic review or meta-analysis you want to conduct."
                ),
                shiny::div(
                  class = "srma-field-help",
                  "The toolkit uses this to draft the framework, eligibility criteria, screening rules and search concepts."
                ),
                field_error("topic", "Enter the research topic or question.")
              ),
              shiny::div(
                class = "srma-form-full",
                shiny::textInput(
                  "title",
                  "Review title (optional)",
                  value = wizard_values$title,
                  width = "100%",
                  placeholder = "Leave blank to use the research topic as the temporary display title."
                )
              ),
              shiny::div(
                class = "srma-form-full",
                shiny::tags$details(
                  shiny::tags$summary("Advanced options"),
                  shiny::textInput(
                    "canonical_id", "Project identifier",
                    value = wizard_values$canonical_id, width = "100%"
                  ),
                  shiny::helpText(
                    "Generated automatically. Use only letters, numbers, hyphens or underscores if you change it."
                  ),
                  field_error("canonical_id", "Enter a valid project identifier.")
                )
              )
            ),
            shiny::div(
              class = "srma-review-note",
              shiny::strong("What happens next: "),
              "the toolkit saves your topic, drafts the review plan in the background, checks it, and then asks you to review the protocol and open decisions."
            ),
            shiny::div(
              class = "srma-wizard-footer",
              shiny::actionButton("wizard_cancel", "Cancel", class = "btn-outline-secondary"),
              shiny::div(
                class = "srma-wizard-footer-right",
                shiny::actionButton("save", "Create review & prepare plan", class = "btn-primary")
              )
            )
          )
        ))
      }

      step_body <- switch(
        as.character(step),
        `1` = shiny::tagList(
          shiny::div(class = "srma-wizard-kicker", "Step 1 of 5"),
          shiny::h3("Review basics", class = "srma-wizard-title"),
          shiny::p(
            "Start with the identity and core question of your review. You can refine scientific details before saving.",
            class = "srma-wizard-subtitle"
          ),
          shiny::div(
            class = "srma-form-grid",
            shiny::div(class = "srma-form-full", workspace_ui),
            shiny::div(
              class = "srma-form-full",
              shiny::textInput("title", srma_required_label("Review title"), value = wizard_values$title, width = "100%"),
              field_error("title", "Enter a review title to continue.")
            ),
            shiny::textInput(
              "investigator", "Principal investigator (optional)",
              value = wizard_values$investigator, width = "100%",
              placeholder = "e.g., J. Smith"
            ),
            shiny::selectInput(
              "framework", "Question framework",
              choices = c("PICO", "PICOS"), selected = wizard_values$framework, width = "100%"
            ),
            shiny::div(
              class = "srma-form-full",
              shiny::textAreaInput(
                "question", srma_required_label("Review question"),
                value = wizard_values$question, rows = 4, width = "100%",
                placeholder = "State the clinical or research question this review will answer."
              ),
              shiny::div(
                class = "srma-field-help",
                "Example: In adults with condition X, does intervention A improve outcome B compared with standard care?"
              ),
              field_error("question", "Enter the review question to continue.")
            ),
            shiny::div(
              class = "srma-form-full",
              shiny::tags$details(
                shiny::tags$summary("Advanced options"),
                shiny::textInput(
                  "canonical_id", "Project identifier",
                  value = wizard_values$canonical_id, width = "100%"
                ),
                shiny::helpText(
                  "This identifier is generated automatically and usually does not need to be changed. ",
                  "Use only letters, numbers, hyphens or underscores if you edit it."
                )
              )
            )
          )
        ),
        `2` = shiny::tagList(
          shiny::div(class = "srma-wizard-kicker", "Step 2 of 5"),
          shiny::h3("Research question", class = "srma-wizard-title"),
          shiny::p(
            "Describe the key elements of the question. Keep each field concise; detailed eligibility rules come next.",
            class = "srma-wizard-subtitle"
          ),
          shiny::div(
            class = "srma-form-grid",
            shiny::div(
              shiny::textAreaInput("population", srma_required_label("Population"), value = wizard_values$population, rows = 4, width = "100%"),
              field_error("population", "Describe the review population.")
            ),
            shiny::div(
              shiny::textAreaInput("intervention", srma_required_label("Intervention or exposure"), value = wizard_values$intervention, rows = 4, width = "100%"),
              field_error("intervention", "Describe the intervention or exposure.")
            ),
            shiny::div(
              shiny::textAreaInput("comparator", srma_required_label("Comparator"), value = wizard_values$comparator, rows = 4, width = "100%"),
              shiny::div(class = "srma-field-help", "If the review has no active comparator, state the intended non-comparative reference explicitly (for example, 'No comparator / single-arm evidence')."),
              field_error("comparator", "Describe the comparator or explicitly state that no comparator applies.")
            ),
            shiny::div(
              shiny::textAreaInput("primary", srma_required_label("Primary outcomes — one per line"), value = wizard_values$primary, rows = 4, width = "100%"),
              field_error("primary", "Enter at least one primary outcome.")
            ),
            shiny::div(
              class = "srma-form-full",
              shiny::textAreaInput(
                "secondary", "Secondary outcomes — optional, one per line",
                value = wizard_values$secondary, rows = 4, width = "100%"
              )
            )
          )
        ),
        `3` = shiny::tagList(
          shiny::div(class = "srma-wizard-kicker", "Step 3 of 5"),
          shiny::h3("Eligibility criteria", class = "srma-wizard-title"),
          shiny::p(
            "Define which studies belong in the review. Enter one study design or criterion per line where requested.",
            class = "srma-wizard-subtitle"
          ),
          shiny::div(
            class = "srma-form-grid",
            shiny::div(
              shiny::textAreaInput("designs", srma_required_label("Eligible study designs — one per line"), value = wizard_values$designs, rows = 4, width = "100%"),
              field_error("designs", "Enter at least one eligible study design.")
            ),
            shiny::textInput("language", "Language restriction (optional)", value = wizard_values$language, width = "100%", placeholder = "e.g., No language restriction"),
            shiny::div(
              shiny::textAreaInput("inclusion", srma_required_label("Inclusion criteria — one per line"), value = wizard_values$inclusion, rows = 5, width = "100%"),
              field_error("inclusion", "Enter the inclusion criteria.")
            ),
            shiny::div(
              shiny::textAreaInput("exclusion", srma_required_label("Exclusion criteria — one per line"), value = wizard_values$exclusion, rows = 5, width = "100%"),
              field_error("exclusion", "Enter the exclusion criteria.")
            ),
            shiny::div(
              class = "srma-form-full",
              shiny::textInput(
                "reason", srma_required_label("Default screening exclusion reason"),
                value = wizard_values$reason, width = "100%",
                placeholder = "e.g., Does not meet eligibility criteria"
              ),
              shiny::div(class = "srma-field-help", "This becomes the first screening exclusion reason. Additional reasons can be added later during screening."),
              field_error("reason", "Enter one default screening exclusion reason.")
            )
          )
        ),
        `4` = shiny::tagList(
          shiny::div(class = "srma-wizard-kicker", "Step 4 of 5"),
          shiny::h3("Search sources", class = "srma-wizard-title"),
          shiny::p(
            "Choose the databases and search date range. Search strategies are generated and reviewed later in the workflow.",
            class = "srma-wizard-subtitle"
          ),
          shiny::div(
            class = "srma-form-grid",
            shiny::div(
              class = "srma-form-full",
              shiny::checkboxGroupInput(
                "databases", srma_required_label("Databases"),
                choices = c("PubMed" = "pubmed", "Embase" = "embase", "CENTRAL" = "central",
                  "Web of Science" = "wos", "Scopus" = "scopus"),
                selected = wizard_values$databases,
                inline = TRUE
              ),
              shiny::div(class = "srma-field-help", "Select at least one database."),
              field_error("databases", "Select at least one database to continue.")
            ),
            shiny::div(
              class = "srma-form-full",
              shiny::checkboxInput("inception", "Search from database inception", value = isTRUE(wizard_values$inception))
            ),
            shiny::conditionalPanel(
              condition = "!input.inception",
              shiny::div(
                shiny::textInput("start_date", srma_required_label("Search start date (YYYY-MM-DD)"), value = wizard_values$start_date, width = "100%"),
                field_error("start_date", "Enter a start date or select database inception.")
              )
            ),
            shiny::textInput("end_date", "Search end date (optional, YYYY-MM-DD)", value = wizard_values$end_date, width = "100%")
          )
        ),
        `5` = {
          db_labels <- c(pubmed = "PubMed", embase = "Embase", central = "CENTRAL", wos = "Web of Science", scopus = "Scopus")
          selected_db <- unname(db_labels[wizard_values$databases])
          selected_db <- selected_db[!is.na(selected_db)]
          date_range <- if (isTRUE(wizard_values$inception)) {
            if (nzchar(trimws(wizard_values$end_date))) paste("Database inception to", wizard_values$end_date) else "Database inception to current search date"
          } else {
            start_value <- wizard_text(wizard_values$start_date)
            end_value <- if (nzchar(trimws(wizard_values$end_date))) wizard_values$end_date else "current search date"
            paste(start_value, "to", end_value)
          }

          shiny::tagList(
            shiny::div(class = "srma-wizard-kicker", "Step 5 of 5"),
            shiny::h3("Check and save", class = "srma-wizard-title"),
            shiny::p(
              "Check your changes below. Saving creates a new version, and the review plan needs approval again.",
              class = "srma-wizard-subtitle"
            ),
            summary_section(
              "Review basics",
              summary_item("Review title", wizard_text(wizard_values$title), TRUE),
              summary_item("Principal investigator", wizard_text(wizard_values$investigator)),
              summary_item("Framework", wizard_text(wizard_values$framework)),
              summary_item("Review question", wizard_text(wizard_values$question), TRUE)
            ),
            summary_section(
              "Research question",
              summary_item("Population", wizard_multiline(wizard_values$population)),
              summary_item("Intervention / exposure", wizard_multiline(wizard_values$intervention)),
              summary_item("Comparator", wizard_multiline(wizard_values$comparator)),
              summary_item("Primary outcomes", wizard_multiline(wizard_values$primary)),
              summary_item("Secondary outcomes", wizard_multiline(wizard_values$secondary), TRUE)
            ),
            summary_section(
              "Eligibility",
              summary_item("Eligible study designs", wizard_multiline(wizard_values$designs)),
              summary_item("Language restriction", wizard_text(wizard_values$language)),
              summary_item("Inclusion criteria", wizard_multiline(wizard_values$inclusion), TRUE),
              summary_item("Exclusion criteria", wizard_multiline(wizard_values$exclusion), TRUE),
              summary_item("Default screening exclusion reason", wizard_text(wizard_values$reason), TRUE)
            ),
            summary_section(
              "Search",
              summary_item("Databases", if (length(selected_db)) paste(selected_db, collapse = ", ") else "Not selected"),
              summary_item("Search period", date_range)
            ),
            shiny::div(
              class = "srma-review-note",
              "You will still approve the scientific choices before searching."
            ),
            shiny::tags$details(
              shiny::tags$summary("Technical details"),
              shiny::p(paste("Project identifier:", wizard_values$canonical_id))
            )
          )
        }
      )

      shiny::div(
        class = "srma-wizard-wrap",
        shiny::div(
          class = "srma-wizard-heading",
          shiny::h2(if (is.null(editing())) "New Systematic Review" else "Edit Review"),
          shiny::p("Complete the setup in five short steps. Your entries are kept while you move between steps.")
        ),
        wizard_progress_ui(step),
        shiny::div(
          class = "srma-wizard-card",
          step_body,
          wizard_footer_ui(step)
        )
      )
    })

    shiny::observeEvent(input$wizard_cancel, {
      wizard_capture(wizard_step())
      editing(NULL)
      reset_wizard(keep_workspace = TRUE)
      wizard_errors(character())
      shiny::updateTabsetPanel(session, "page", selected = "my_projects")
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$wizard_back, {
      step <- wizard_step()
      wizard_capture(step)
      wizard_errors(character())
      wizard_step(max(1L, step - 1L))
      notice("")
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$wizard_next, {
      step <- wizard_step()
      wizard_capture(step)

      errors <- character()

      if (identical(step, 1L)) {
        if (!nzchar(trimws(wizard_values$title))) errors <- c(errors, "title")
        if (!nzchar(trimws(wizard_values$question))) errors <- c(errors, "question")
        if (!nzchar(trimws(wizard_values$canonical_id))) errors <- c(errors, "canonical_id")
      }

      if (identical(step, 2L)) {
        if (!nzchar(trimws(wizard_values$population))) errors <- c(errors, "population")
        if (!nzchar(trimws(wizard_values$intervention))) errors <- c(errors, "intervention")
        if (!nzchar(trimws(wizard_values$comparator))) errors <- c(errors, "comparator")
        if (!nzchar(trimws(wizard_values$primary))) errors <- c(errors, "primary")
      }

      if (identical(step, 3L)) {
        if (!nzchar(trimws(wizard_values$designs))) errors <- c(errors, "designs")
        if (!nzchar(trimws(wizard_values$inclusion))) errors <- c(errors, "inclusion")
        if (!nzchar(trimws(wizard_values$exclusion))) errors <- c(errors, "exclusion")
        if (!nzchar(trimws(wizard_values$reason))) errors <- c(errors, "reason")
      }

      if (identical(step, 4L)) {
        if (!length(wizard_values$databases)) errors <- c(errors, "databases")
        if (!isTRUE(wizard_values$inception) && !nzchar(trimws(wizard_values$start_date))) {
          errors <- c(errors, "start_date")
        }
      }

      wizard_errors(unique(errors))
      if (length(errors)) {
        notice("Complete the required fields marked below before continuing.")
        return()
      }

      wizard_errors(character())
      wizard_step(min(5L, step + 1L))
      notice("")
    }, ignoreInit = TRUE)

    lines <- function(value) as.list(Filter(nzchar, trimws(strsplit(if (is.null(value)) "" else value, "\n", fixed = TRUE)[[1]])))

    shiny::observeEvent(input$new_draft, {
      # Creating a separate review returns to the canonical seed-first path.
      # The prior configured review is not cloned as scientific truth; its
      # question is used only as a convenient starting project seed.
      wizard_capture(wizard_step())
      seed_topic <- trimws(wizard_values$question)
      if (!nzchar(seed_topic)) seed_topic <- trimws(wizard_values$title)
      editing(NULL)
      wizard_values$topic <- seed_topic
      wizard_values$canonical_id <- paste0("review-", substr(web_id(), 1, 12))
      wizard_errors(character())
      wizard_step(1L)
      notice("This will be a separate review. Confirm or change the research topic; the toolkit will draft a new review plan from it.")
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$save, {
      if (is.null(editing())) {
        wizard_values$workspace <- if (is.null(input$workspace)) wizard_values$workspace else input$workspace
        wizard_values$topic <- if (is.null(input$topic)) wizard_values$topic else input$topic
        wizard_values$title <- if (is.null(input$title)) wizard_values$title else input$title
        wizard_values$canonical_id <- if (is.null(input$canonical_id)) wizard_values$canonical_id else input$canonical_id

        errors <- character()
        if (!nzchar(trimws(wizard_values$topic))) errors <- c(errors, "topic")
        if (!nzchar(trimws(wizard_values$canonical_id)) || !grepl("^[A-Za-z0-9_-]+$", wizard_values$canonical_id)) errors <- c(errors, "canonical_id")
        wizard_errors(unique(errors))
        if (length(errors)) {
          notice("Enter the research topic/question and a valid project identifier before creating the review.")
          return()
        }

        notice("Saving the project seed…")
        saved <- safe(request("create_seed_review", list(
          workspace_id = wizard_values$workspace,
          topic = trimws(wizard_values$topic),
          title = trimws(wizard_values$title),
          canonical_id = trimws(wizard_values$canonical_id)
        )))
        if (is.null(saved)) return()

        saved_project_id <- as.character(saved$project_id[[1L]])
        saved_version_id <- as.character(saved$version_id[[1L]])
        pending_project_selection(saved_project_id)
        pending_version_selection(saved_version_id)
        seed_handoff(list(project_id = saved_project_id, version_id = saved_version_id))
        refresh(refresh() + 1L)

        init_id <- safe(request("submit", list(
          project_id = saved_project_id,
          version_id = saved_version_id,
          operation = "initialize_project"
        )))
        if (!is.null(init_id)) {
          seed_handoff(list(project_id = saved_project_id, version_id = saved_version_id, queued = TRUE))
          refresh(refresh() + 1L)
          notice("Research topic saved. The review plan is being prepared in the background.")
        }

        # The review selector lives on the Dashboard. Show it so it re-renders
        # with the new review selected; the seed handoff observer then opens
        # Human Decisions for that review.
        nav_section("dashboard")
        shiny::updateTabsetPanel(session, "page", selected = "my_projects")

        # Navigation occurs only after the new project/version selectors have
        # actually switched to this immutable seed.  If initialization cannot
        # be queued (for example, missing provider credentials), the user's
        # seed remains preserved until that handoff completes.
        return()
      }

      # Save is on the last wizard step; take that step's inputs first, as
      # Continue and Back do, so edits made there are not lost.
      wizard_capture(wizard_step())

      required_values <- c(
        title = wizard_values$title,
        question = wizard_values$question,
        population = wizard_values$population,
        intervention = wizard_values$intervention,
        comparator = wizard_values$comparator,
        primary = wizard_values$primary,
        designs = wizard_values$designs,
        inclusion = wizard_values$inclusion,
        exclusion = wizard_values$exclusion,
        reason = wizard_values$reason
      )
      missing <- names(required_values)[!nzchar(trimws(required_values))]
      if (length(missing)) {
        if (any(missing %in% c("population", "intervention", "comparator", "primary"))) {
          wizard_errors(unique(missing[missing %in% c("population", "intervention", "comparator", "primary")]))
          wizard_step(2L)
        } else if (any(missing %in% c("designs", "inclusion", "exclusion", "reason"))) {
          wizard_errors(unique(missing[missing %in% c("designs", "inclusion", "exclusion", "reason")]))
          wizard_step(3L)
        } else {
          wizard_errors(unique(missing[missing %in% c("title", "question")]))
          wizard_step(1L)
        }
        notice("Complete the required fields marked below before creating the review.")
        return()
      }
      if (!isTRUE(wizard_values$inception) && !nzchar(trimws(wizard_values$start_date))) {
        notice("Enter a search start date or choose database inception.")
        return()
      }
      if (!length(wizard_values$databases)) {
        notice("Select at least one database before creating the review.")
        return()
      }

      values <- list(
        "project.title" = wizard_values$title,
        "project.project_id" = wizard_values$canonical_id,
        "project.principal_investigator" = wizard_values$investigator,
        "research_question.framework" = wizard_values$framework,
        "research_question.question" = wizard_values$question,
        "research_question.population.description" = wizard_values$population,
        "research_question.intervention.description" = wizard_values$intervention,
        "research_question.comparator.description" = wizard_values$comparator,
        "research_question.outcomes.primary" = lines(wizard_values$primary),
        "research_question.outcomes.secondary" = lines(wizard_values$secondary),
        "eligibility.study_designs.include" = lines(wizard_values$designs),
        "eligibility.inclusion" = lines(wizard_values$inclusion),
        "eligibility.exclusion" = lines(wizard_values$exclusion),
        "eligibility.language_restriction" = wizard_values$language,
        "search.search_start_date" = if (isTRUE(wizard_values$inception)) "" else wizard_values$start_date,
        "search.search_end_date" = wizard_values$end_date,
        databases = as.list(wizard_values$databases),
        exclusion_reason = wizard_values$reason
      )

      wizard_errors(character())
      notice("Creating the systematic review…")

      edit <- editing()
      saved <- safe(request(
        "save_configuration",
        list(
          workspace_id = wizard_values$workspace,
          values = values,
          project_id = if (!is.null(edit)) edit$project_id else NULL,
          version_id = if (!is.null(edit)) edit$version_id else NULL
        )
      ))

      if (!is.null(saved)) {
        was_new <- is.null(edit)
        if (!is.null(saved$project_id) && srma_has_text(saved$project_id)) pending_project_selection(as.character(saved$project_id[[1L]]))
        refresh(refresh() + 1L)
        editing(NULL)
        reset_wizard(keep_workspace = TRUE)
        notice(if (was_new) {
          "Review created as a draft. Approve the review plan before searching."
        } else {
          "A new version was saved. Approve the review plan before searching."
        })
        nav_section("dashboard")
        shiny::updateTabsetPanel(session, "page", selected = "my_projects")
      }
    })

    shiny::observeEvent(input$edit, {
      x <- safe(request("view", list(project_id = input$project))); shiny::req(x)
      version_row <- x$versions[x$versions$id == input$version, , drop = FALSE]
      if (nrow(version_row) && "kind" %in% names(version_row) && identical(as.character(version_row$kind[[1L]]), "SEED")) {
        nav_section("review_setup")
        shiny::updateTabsetPanel(session, "page", selected = "Human Review Required")
        notice("This version is a minimal project seed, not an activated review configuration. Prepare or review the toolkit-generated plan instead of editing scientific fields manually.")
        return()
      }
      cfg <- safe(request("configuration", list(project_id = input$project, version_id = input$version)))
      shiny::req(cfg)
      editing(list(project_id = input$project, version_id = input$version))

      description <- function(x) if (is.list(x)) x$description else x
      collapse_value <- function(x) {
        if (is.null(x) || !length(x)) "" else paste(unlist(x), collapse = "\n")
      }

      wizard_values$title <- collapse_value(cfg$project$title)
      wizard_values$canonical_id <- collapse_value(cfg$project$project_id)
      wizard_values$investigator <- collapse_value(cfg$project$principal_investigator)
      wizard_values$framework <- collapse_value(cfg$research_question$framework)
      wizard_values$question <- collapse_value(cfg$research_question$question)
      wizard_values$population <- collapse_value(description(cfg$research_question$population))
      wizard_values$intervention <- collapse_value(description(cfg$research_question$intervention))
      wizard_values$comparator <- collapse_value(description(cfg$research_question$comparator))
      wizard_values$primary <- collapse_value(if (is.list(cfg$research_question$outcomes)) cfg$research_question$outcomes$primary else cfg$research_question$outcomes)
      wizard_values$secondary <- collapse_value(if (is.list(cfg$research_question$outcomes)) cfg$research_question$outcomes$secondary else NULL)
      wizard_values$designs <- collapse_value(cfg$eligibility$study_designs$include)
      wizard_values$inclusion <- collapse_value(cfg$eligibility$inclusion)
      wizard_values$exclusion <- collapse_value(cfg$eligibility$exclusion)
      wizard_values$language <- collapse_value(cfg$eligibility$language_restriction)
      wizard_values$start_date <- collapse_value(cfg$search$search_start_date)
      wizard_values$end_date <- collapse_value(cfg$search$search_end_date)
      wizard_values$inception <- !nzchar(trimws(wizard_values$start_date))

      reasons <- cfg$screening$exclusion_reasons
      wizard_values$reason <- if (!is.null(reasons) && length(reasons) && !is.null(reasons[[1L]]$label)) {
        collapse_value(reasons[[1L]]$label)
      } else {
        ""
      }

      wizard_values$databases <- names(Filter(
        function(x) if (is.list(x)) isTRUE(x$enabled) else isTRUE(x),
        cfg$search$databases
      ))

      projects <- safe(request("projects"))
      if (!is.null(projects) && nrow(projects)) {
        match_idx <- match(input$project, projects$id)
        if (!is.na(match_idx)) wizard_values$workspace <- projects$workspace_id[[match_idx]]
      }

      wizard_step(1L)
      notice("")
      nav_section("review_setup")
      shiny::updateTabsetPanel(session, "page", selected = "new_review")
    })
    search_terminal_key <- shiny::reactiveVal("")
    shiny::observe({
      x <- state()
      shiny::req(x, input$version)
      jobs <- x$jobs[
        x$jobs$version_id == input$version &
          x$jobs$operation %in% c("initialize_project", "generate_search", "retrieve_pubmed", "validate_database_inputs"),
        , drop = FALSE
      ]
      if (!nrow(jobs)) return()
      if ("created_at" %in% names(jobs)) jobs <- jobs[order(jobs$created_at, decreasing = TRUE), , drop = FALSE]
      terminal <- jobs[jobs$state %in% c("COMPLETE", "FAILED", "USER_ACTION_REQUIRED"), , drop = FALSE]
      if (!nrow(terminal)) return()
      key <- paste(as.character(terminal$id[[1L]]), as.character(terminal$state[[1L]]), sep = ":")
      if (!identical(key, search_terminal_key())) {
        search_terminal_key(key)
        refresh(refresh() + 1L)
      }
    })

    database_info <- shiny::reactive({
      refresh()
      shiny::req(token(), input$project, input$version)
      safe(request("database_info", list(project_id = input$project, version_id = input$version)))
    })
    database_uploads <- shiny::reactive({
      refresh()
      shiny::req(token(), input$project, input$version)
      safe(request("database_uploads", list(project_id = input$project, version_id = input$version)))
    })
    output$database_uploads_table <- shiny::renderUI({
      u <- database_uploads()
      if (!is.data.frame(u) || !nrow(u)) return(NULL)
      size_text <- function(b) if (is.na(b)) "" else if (b >= 1024^2) sprintf("%.1f MB", b / 1024^2) else sprintf("%.0f KB", max(1, b / 1024))
      n_text <- function(n) if (is.na(n)) "" else format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
      done <- sum(u$saved)
      shiny::div(class = "srma-saved-exports",
        shiny::strong(paste0("Saved database exports in this version: ", done, " of ", nrow(u))),
        shiny::tags$table(class = "table table-sm srma-saved-exports-table",
          shiny::tags$thead(shiny::tags$tr(
            shiny::tags$th("Database"), shiny::tags$th("Status"), shiny::tags$th("File"),
            shiny::tags$th("Size"), shiny::tags$th("Records"))),
          shiny::tags$tbody(lapply(seq_len(nrow(u)), function(i) shiny::tags$tr(
            class = if (isTRUE(u$saved[[i]])) "srma-export-saved" else "srma-export-missing",
            shiny::tags$td(u$label[[i]]),
            shiny::tags$td(if (isTRUE(u$saved[[i]])) "Saved" else "Not saved yet"),
            shiny::tags$td(if (isTRUE(u$saved[[i]]) && !nzchar(u$files[[i]])) "File name not recorded" else u$files[[i]]),
            shiny::tags$td(size_text(u$size[[i]])),
            shiny::tags$td(n_text(u$records[[i]]))
          )))
        )
      )
    })
    output$search_import <- shiny::renderUI({
      x <- search_view(); shiny::req(x, input$version)
      version_row <- x$versions[x$versions$id == input$version, , drop = FALSE]
      version_kind <- if (nrow(version_row) && "kind" %in% names(version_row)) as.character(version_row$kind[[1L]]) else "CANONICAL"
      origin_kind <- if (nrow(version_row) && "origin_kind" %in% names(version_row)) as.character(version_row$origin_kind[[1L]]) else ""

      if (identical(version_kind, "SEED")) {
        return(shiny::div(
          class = "srma-review-record",
          shiny::h3("Review setup is not complete yet"),
          shiny::p("This version only has the research topic. Prepare and approve the review plan before starting Studies."),
          shiny::actionButton("studies_return_human_review", "Return to Human Review", class = "btn-primary")
        ))
      }
      # Revised search concepts saved but the plan not approved again yet: one
      # clear next step instead of the setup controls of a manual version.
      if (identical(origin_kind, "MANUAL_DRAFT")) {
        return(shiny::div(
          class = "srma-review-record",
          shiny::h3("Next step: approve the revised plan"),
          shiny::tags$ol(
            shiny::tags$li(shiny::strong("Review and approve the revised search concepts in the card below. "),
              "They are saved in this version but are not approved yet."),
            shiny::tags$li("After approval, this page shows Generate database searches. The searches are then created from the revised concepts."),
            shiny::tags$li("Check the result count, then retrieve PubMed and upload the other database exports.")
          )
        ))
      }

      info <- database_info(); shiny::req(info)
      activated <- identical(origin_kind, "ACTIVATED") || srma_plan_approved(x$versions, input$version)

      shiny::tagList(
        if (activated) shiny::div(
          class = "srma-info srma-info-blue",
          shiny::strong("Review plan activated."),
          shiny::br(),
          "The approved plan and search concepts are saved in this version. Next, create and check the database searches."
        ) else shiny::p("This version was set up manually. Prepare and review the search concepts before creating searches."),
        if (!activated) shiny::actionButton("initialize_project", "Prepare draft"),
        if (!activated) shiny::p("Advanced: you can paste your own search concepts instead. The toolkit does not add synonyms to concepts you enter yourself."),
        if (!activated) shiny::textAreaInput("manual_terms", "Your own search concepts (advanced: YAML format)", rows=10),
        if (!activated) shiny::actionButton("save_terms", "Save human-provided draft as new version"),
        shiny::uiOutput("search_actions"),
        shiny::uiOutput("quality_status"),
        shiny::uiOutput("search_import_handoff"),
        lapply(info, function(db) shiny::tagList(
          shiny::h3(db$label),
          shiny::p(if (db$mode == "automated") "Request PubMed retrieval after the search passes the quality check."
            else paste0("Run the displayed ", db$label, " strategy in the database, export all results as ", db$format, ", and upload the export below.")),
          shiny::p(if (db$input_present) "File saved. It will be checked before use." else "Input still required."),
          shiny::tags$label("Saved search strategy — copy it into the database"),
          shiny::tags$textarea(readonly = NA, rows = 6, style = "width:100%", db$strategy),
          if (!nzchar(db$strategy)) shiny::p("No search strategy is saved for this version. Create the database searches first."))),
        # Always open below the created searches: the researcher checks the
        # searches, then changes the search terms right here.
        if (activated) {
          current_terms <- safe(request("search_concepts", list(project_id = input$project, version_id = input$version)))
          shiny::div(
            class = "srma-review-record srma-revise-concepts",
            shiny::h3("Revise search concepts"),
            shiny::p("To change the searches, edit the search terms below and save them. The revised concepts are saved as a new version; approve them there, then create the database searches again. The toolkit does not add synonyms to terms you enter yourself."),
            shiny::textAreaInput("revise_terms", "Search concepts (YAML format)",
              value = if (!is.null(current_terms)) current_terms$terms else "", rows = 14, width = "100%"),
            shiny::actionButton("save_revised_terms", "Save revised concepts for review", class = "btn-primary")
          )
        },
        shiny::selectInput("strategy_database", "Search strategy to download", setNames(
          vapply(info, function(x) x$database, character(1)), vapply(info, function(x) x$label, character(1)))),
        shiny::downloadButton("strategy_download", "Download search strategy"),
        shiny::uiOutput("database_uploads_table"),
        shiny::selectInput("upload_database", "Manual database", setNames(
          vapply(Filter(function(x) x$mode == "guided_manual", info), function(x) x$database, character(1)),
          vapply(Filter(function(x) x$mode == "guided_manual", info), function(x) x$label, character(1)))),
        if (!is.null(upload_root)) shiny::fileInput("export_file", "Database export (RIS; up to 20 MB per file)", accept = ".ris", multiple = TRUE),
        if (!is.null(upload_root)) shiny::p(class = "srma-upload-help",
          "If the database exports only part of the results at a time (for example Web of Science exports up to 1,000 records), export every part and choose all the files together. They are combined into one export, and the total record count is shown so you can compare it with the database."),
        shiny::uiOutput("export_pending_hint"),
        shiny::actionButton("upload_export", "Save export as new version", class = "btn-primary"),
        shiny::uiOutput("preflight_action"),
        shiny::tableOutput("database_validation"),
        shiny::p("Each upload creates a new version. Checking the files does not start screening."),
        shiny::uiOutput("search_next_step"))
    })

    shiny::observeEvent(input$studies_return_human_review, {
      nav_section("review_setup")
      shiny::updateTabsetPanel(session, "page", selected = "Human Review Required")
    }, ignoreInit = TRUE)

    shiny::observeEvent(list(input$project,input$version), {draft_review(NULL)})
    # When canonical initialization reaches COMPLETE, load the generated plan
    # automatically on the current Human Review page. The existing manual button
    # remains only as a fallback if artifact loading ever needs to be retried.
    shiny::observe({
      status <- seed_initialization_status()
      # While a new review is being handed over, do not load (or announce) the
      # plan of the review that is still selected.
      if (!is.null(seed_handoff())) return()
      if (is.null(status) || !identical(status$state, "COMPLETE") || !nrow(status$job)) return()

      job_id <- as.character(status$job$id[[1L]])
      current <- draft_review()
      if (!is.null(current) &&
          identical(current$project_id, input$project) &&
          identical(current$version_id, input$version) &&
          identical(current$job_id, job_id)) {
        return()
      }

      canonical <- safe(request("initialization_review", list(
        project_id = input$project,
        version_id = input$version,
        job_id = job_id
      )))
      if (is.null(canonical)) return()

      cfg <- tryCatch(
        yaml::yaml.load(canonical$config, eval.expr = FALSE),
        error = function(e) NULL
      )
      if (is.null(cfg)) {
        notice("The drafted review plan could not be read. Ask your administrator to check it.")
        return()
      }

      draft_review(list(
        project_id = input$project,
        version_id = input$version,
        job_id = job_id,
        configuration = cfg,
        canonical = canonical,
        agent_driven = TRUE
      ))
      notice("Toolkit-generated review plan is ready and has been loaded for Human Review.")
    })

    output$canonical_review_launcher <- shiny::renderUI({
      shiny::req(input$project, input$version)
      x <- search_view(); shiny::req(x)
      version_row <- x$versions[x$versions$id == input$version, , drop = FALSE]
      if (nrow(version_row) && "kind" %in% names(version_row) && identical(as.character(version_row$kind[[1L]]), "SEED")) return(NULL)
      if (srma_plan_approved(x$versions, input$version)) return(NULL)
      # Search concepts the researcher entered or revised: the draft is in the
      # version itself (no preparation job), ready for review and approval.
      if (nrow(version_row) && "origin_kind" %in% names(version_row) && identical(as.character(version_row$origin_kind[[1L]]), "MANUAL_DRAFT")) {
        return(shiny::div(
          class = "srma-canonical-launcher",
          shiny::div(
            class = "srma-review-record",
            shiny::h3("Review search concepts"),
            shiny::p("Your search concepts are saved in this version. Open them, check the plan, then approve it to create searches from them."),
            shiny::actionButton("load_draft", "Review prepared draft", class = "btn-primary"),
            shiny::uiOutput("canonical_review")
          )
        ))
      }
      jobs <- x$jobs[
        x$jobs$version_id == input$version &
          x$jobs$operation == "initialize_project",
        , drop = FALSE
      ]
      if (nrow(jobs) && "created_at" %in% names(jobs)) {
        jobs <- jobs[order(jobs$created_at, decreasing = TRUE), , drop = FALSE]
      }
      complete <- jobs[jobs$state == "COMPLETE", , drop = FALSE]
      active <- jobs[jobs$state %in% c("QUEUED", "RUNNING"), , drop = FALSE]

      if (!nrow(complete)) {
        status_ui <- if (nrow(active)) {
          shiny::div(
            class = "srma-info srma-info-blue",
            shiny::strong("Search concepts are being prepared."),
            shiny::br(),
            if ("message" %in% names(active) && nzchar(active$message[[1]])) active$message[[1]] else "The draft is being prepared.",
            if ("progress" %in% names(active)) shiny::div(style = "margin-top:6px;", paste0("Progress: ", active$progress[[1]], "%"))
          )
        } else {
          shiny::div(
            class = "srma-info srma-info-amber",
            shiny::strong("Search concepts have not been prepared for this version yet."),
            shiny::br(),
            "Prepare the draft here. When it is ready, this card will switch to explicit concept review and activation."
          )
        }
        return(shiny::div(
          class = "srma-canonical-launcher",
          shiny::div(
            class = "srma-review-record",
            shiny::h3("Search concepts"),
            shiny::p("After the review plan is approved, prepare the search concepts here."),
            status_ui,
            if (!nrow(active)) shiny::actionButton(
              "prepare_canonical_from_launcher",
              "Prepare search concepts",
              class = "btn-primary"
            )
          )
        ))
      }

      shiny::div(
        class = "srma-canonical-launcher",
        shiny::div(
          class = "srma-review-record",
          shiny::h3("Review search concepts"),
          shiny::p("A draft is ready. Check the proposed concepts and open choices, then activate it."),
          shiny::selectInput("draft_job", "Prepared draft", character()),
          shiny::actionButton("load_draft", "Review prepared draft", class = "btn-primary"),
          shiny::uiOutput("canonical_review")
        )
      )
    })

    shiny::observeEvent(input$prepare_canonical_from_launcher, {
      shiny::req(input$project, input$version)
      id <- safe(request("submit", list(
        project_id = input$project,
        version_id = input$version,
        operation = "initialize_project"
      )))
      if (!is.null(id)) {
        refresh(refresh() + 1L)
        notice("Preparing search concepts. You can stay on this page or come back later.")
      }
    }, ignoreInit = TRUE)

    shiny::observe({
      x <- search_view(); shiny::req(x,input$version)
      jobs <- x$jobs[
        x$jobs$version_id == input$version &
          x$jobs$operation == "initialize_project" &
          x$jobs$state == "COMPLETE",
        , drop = FALSE
      ]
      if (nrow(jobs) && "created_at" %in% names(jobs)) {
        jobs <- jobs[order(jobs$created_at, decreasing = TRUE), , drop = FALSE]
      }
      choices <- if(nrow(jobs)) setNames(jobs$id,paste("Prepared draft",jobs$created_at)) else character()
      current <- shiny::isolate(input$draft_job)
      selected <- if (length(choices)) {
        if (!is.null(current) && current %in% unname(choices)) current else unname(choices[[1]])
      } else character()
      shiny::updateSelectInput(session,"draft_job",choices=choices,selected=selected)
    })

    shiny::observeEvent(input$load_draft, {
      shiny::req(input$project,input$version)
      job_id <- if (is.null(input$draft_job)) "" else as.character(input$draft_job)
      if (!nzchar(job_id)) {
        x <- state(); shiny::req(x)
        jobs <- x$jobs[
          x$jobs$version_id == input$version &
            x$jobs$operation == "initialize_project" &
            x$jobs$state == "COMPLETE",
          , drop = FALSE
        ]
        if (nrow(jobs) && "created_at" %in% names(jobs)) jobs <- jobs[order(jobs$created_at, decreasing = TRUE), , drop = FALSE]
        if (nrow(jobs)) job_id <- as.character(jobs$id[[1]])
      }
      # Search concepts the researcher entered (a manual draft version) have no
      # preparation job; the draft is read from the version itself.
      manual <- FALSE
      if (!nzchar(job_id)) {
        x <- safe(request("view", list(project_id = input$project)))
        row <- if (is.list(x) && is.data.frame(x$versions)) x$versions[x$versions$id == input$version, , drop = FALSE] else data.frame()
        manual <- nrow(row) == 1L && "origin_kind" %in% names(row) && identical(as.character(row$origin_kind[[1L]]), "MANUAL_DRAFT")
      }
      if (!nzchar(job_id) && !manual) {
        notice("No draft yet. Use ‘Prepare search concepts’ first.")
        return()
      }
      shiny::withProgress(message = "Loading draft...", value = 0.2, {
        cfg <- safe(request("configuration", list(project_id = input$project, version_id = input$version)))
        if (is.null(cfg)) {
          draft_review(NULL)
          shiny::showNotification("Review details could not be loaded.", type = "error", duration = 5)
          return()
        }
        shiny::incProgress(0.45)
        canonical <- safe(request("initialization_review", list(
          project_id = input$project, version_id = input$version, job_id = job_id
        )))
        if (is.null(canonical)) {
          draft_review(NULL)
          shiny::showNotification("The draft could not be loaded. Try again in a moment.", type = "error", duration = 6)
          return()
        }
        draft_review(list(
          project_id = input$project,
          version_id = input$version,
          job_id = job_id,
          configuration = cfg,
          canonical = canonical
        ))
        shiny::incProgress(0.35)
      })
    })
    plan_edit_target <- shiny::reactiveVal(NULL)

    plan_edit_labels <- c(
      review_title = "Review title",
      framework = "Framework",
      review_question = "Review question",
      population = "Population",
      intervention = "Intervention / exposure",
      comparator = "Comparator",
      primary_outcomes = "Primary outcomes",
      secondary_outcomes = "Secondary outcomes",
      study_designs = "Study designs",
      inclusion_criteria = "Inclusion criteria",
      exclusion_criteria = "Exclusion criteria",
      language_restriction = "Language",
      databases = "Databases",
      search_period = "Search period",
      search_terms = "Prepared search concepts"
    )

    plan_value_text <- function(x, collapse = "\n") {
      if (is.null(x) || !length(x)) return("")
      if (is.list(x) && !is.null(x$description)) x <- x$description
      paste(as.character(unlist(x, use.names = FALSE)), collapse = collapse)
    }

    plan_current_value <- function(r, key) {
      cfg <- r$configuration
      switch(
        key,
        review_title = plan_value_text(cfg$project$title),
        framework = plan_value_text(cfg$research_question$framework),
        review_question = plan_value_text(cfg$research_question$question),
        population = plan_value_text(cfg$research_question$population),
        intervention = plan_value_text(cfg$research_question$intervention),
        comparator = plan_value_text(cfg$research_question$comparator),
        primary_outcomes = plan_value_text(cfg$research_question$outcomes$primary),
        secondary_outcomes = plan_value_text(cfg$research_question$outcomes$secondary),
        study_designs = plan_value_text(cfg$eligibility$study_designs$include),
        inclusion_criteria = plan_value_text(cfg$eligibility$inclusion),
        exclusion_criteria = plan_value_text(cfg$eligibility$exclusion),
        language_restriction = plan_value_text(cfg$eligibility$language_restriction),
        databases = names(Filter(
          function(x) if (is.list(x)) isTRUE(x$enabled) else isTRUE(x),
          cfg$search$databases
        )),
        search_period = list(
          start_date = plan_value_text(cfg$search$search_start_date),
          end_date = plan_value_text(cfg$search$search_end_date)
        ),
        search_terms = if (!is.null(r$canonical)) r$canonical$terms else "",
        ""
      )
    }

    plan_lines <- function(value) {
      if (is.null(value) || !length(value)) return(list())
      values <- trimws(strsplit(as.character(value), "\n", fixed = TRUE)[[1L]])
      as.list(values[nzchar(values)])
    }

    plan_set_description <- function(current, value) {
      if (is.list(current)) {
        current$description <- value
        current
      } else {
        value
      }
    }

    capture_plan_decisions <- function(r) {
      if (is.null(r$canonical) || !length(r$canonical$decisions)) return(r)
      decisions <- r$canonical$decisions
      selections <- lapply(seq_along(decisions), function(i) {
        value <- input[[paste0("canonical_decision_", i)]]
        if (is.null(value)) "" else as.character(value)
      })
      names(selections) <- vapply(decisions, `[[`, character(1), "decision_id")
      r$decision_selections <- selections
      r
    }

    apply_plan_edit_to_review <- function(r, key, value) {
      cfg <- r$configuration
      edits <- if (is.list(r$edits)) r$edits else list()

      if (identical(key, "review_title")) cfg$project$title <- value
      if (identical(key, "framework")) cfg$research_question$framework <- value
      if (identical(key, "review_question")) cfg$research_question$question <- value
      if (identical(key, "population"))
        cfg$research_question$population <- plan_set_description(cfg$research_question$population, value)
      if (identical(key, "intervention"))
        cfg$research_question$intervention <- plan_set_description(cfg$research_question$intervention, value)
      if (identical(key, "comparator"))
        cfg$research_question$comparator <- plan_set_description(cfg$research_question$comparator, value)
      if (identical(key, "primary_outcomes")) cfg$research_question$outcomes$primary <- plan_lines(value)
      if (identical(key, "secondary_outcomes")) cfg$research_question$outcomes$secondary <- plan_lines(value)
      if (identical(key, "study_designs")) cfg$eligibility$study_designs$include <- plan_lines(value)
      if (identical(key, "inclusion_criteria")) cfg$eligibility$inclusion <- plan_lines(value)
      if (identical(key, "exclusion_criteria")) cfg$eligibility$exclusion <- plan_lines(value)
      if (identical(key, "language_restriction")) cfg$eligibility$language_restriction <- value

      if (identical(key, "databases")) {
        selected <- as.character(value)
        for (db in names(cfg$search$databases)) {
          current <- cfg$search$databases[[db]]
          if (is.list(current)) {
            current$enabled <- db %in% selected
            cfg$search$databases[[db]] <- current
          } else {
            cfg$search$databases[[db]] <- db %in% selected
          }
        }
      }

      if (identical(key, "search_period")) {
        cfg$search$search_start_date <- value$start_date
        cfg$search$search_end_date <- value$end_date
      }

      if (identical(key, "search_terms") && !is.null(r$canonical)) {
        r$canonical$terms <- value
      }

      r$configuration <- cfg
      edits[[key]] <- if (key %in% c("primary_outcomes", "secondary_outcomes", "study_designs", "inclusion_criteria", "exclusion_criteria")) {
        plan_lines(value)
      } else {
        value
      }
      r$edits <- edits
      r
    }

    editable_summary_item <- function(label, value, key, full = FALSE) {
      shiny::div(
        class = paste("srma-summary-item", if (isTRUE(full)) "full" else ""),
        shiny::div(
          class = "srma-summary-label-row",
          shiny::span(class = "srma-summary-label", label),
          shiny::actionButton(
            paste0("edit_plan_", key),
            "Edit",
            class = "btn-outline-secondary srma-inline-edit"
          )
        ),
        shiny::div(class = "srma-summary-value", value)
      )
    }

    open_plan_edit <- function(key) {
      r <- draft_review()
      shiny::req(r, key %in% names(plan_edit_labels))
      plan_edit_target(key)
      label <- unname(plan_edit_labels[[key]])
      current <- plan_current_value(r, key)

      control <- if (identical(key, "framework")) {
        choices <- unique(c(as.character(current), "PICO", "PICOS"))
        shiny::selectInput("plan_edit_value", label, choices = choices, selected = as.character(current), width = "100%")
      } else if (identical(key, "databases")) {
        available <- names(r$configuration$search$databases)
        shiny::checkboxGroupInput(
          "plan_edit_databases",
          label,
          choices = setNames(available, srma_database_labels(r$configuration$search$databases, available)),
          selected = as.character(current)
        )
      } else if (identical(key, "search_period")) {
        shiny::tagList(
          shiny::textInput(
            "plan_edit_start_date",
            "Search start date",
            value = current$start_date,
            placeholder = "Leave blank for database inception"
          ),
          shiny::textInput(
            "plan_edit_end_date",
            "Search end date",
            value = current$end_date,
            placeholder = "Leave blank for current / unspecified"
          )
        )
      } else {
        rows <- if (key %in% c(
          "review_question", "population", "intervention", "comparator",
          "primary_outcomes", "secondary_outcomes", "study_designs",
          "inclusion_criteria", "exclusion_criteria", "search_terms"
        )) 8 else 4
        shiny::textAreaInput(
          "plan_edit_value",
          label,
          value = as.character(current),
          rows = rows,
          width = "100%"
        )
      }

      shiny::showModal(shiny::modalDialog(
        title = paste("Edit", label),
        control,
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton("save_plan_edit", "Save", class = "btn-primary")
        ),
        easyClose = FALSE
      ))
    }

    for (field in names(plan_edit_labels)) local({
      key <- field
      shiny::observeEvent(input[[paste0("edit_plan_", key)]], {
        open_plan_edit(key)
      }, ignoreInit = TRUE)
    })

    shiny::observeEvent(input$save_plan_edit, {
      key <- plan_edit_target()
      r <- draft_review()
      shiny::req(r, key %in% names(plan_edit_labels))

      value <- if (identical(key, "databases")) {
        if (is.null(input$plan_edit_databases)) character() else as.character(input$plan_edit_databases)
      } else if (identical(key, "search_period")) {
        list(
          start_date = if (is.null(input$plan_edit_start_date)) "" else trimws(input$plan_edit_start_date),
          end_date = if (is.null(input$plan_edit_end_date)) "" else trimws(input$plan_edit_end_date)
        )
      } else {
        if (is.null(input$plan_edit_value)) "" else trimws(as.character(input$plan_edit_value))
      }

      required_text <- c(
        "review_title", "framework", "review_question", "population",
        "intervention", "comparator", "primary_outcomes", "study_designs",
        "inclusion_criteria", "exclusion_criteria", "search_terms"
      )
      if (key %in% required_text && (!is.character(value) || length(value) != 1L || !nzchar(value))) {
        notice("This review field cannot be blank.")
        return()
      }
      if (identical(key, "databases") && !length(value)) {
        notice("Select at least one database.")
        return()
      }

      r <- capture_plan_decisions(r)
      r <- apply_plan_edit_to_review(r, key, value)
      draft_review(r)
      plan_edit_target(NULL)
      shiny::removeModal()
      notice(paste0(unname(plan_edit_labels[[key]]), " updated for this Human Review."))
    }, ignoreInit = TRUE)

    canonical_review_ui <- function(r) {
      shiny::req(r)
      cfg <- r$configuration
      value_text <- function(x) {
        if (is.null(x) || !length(x)) return("Not specified")
        if (is.list(x) && !is.null(x$description)) x <- x$description
        y <- trimws(paste(unlist(x), collapse = "; "))
        if (nzchar(y)) y else "Not specified"
      }
      enabled_db <- names(Filter(function(x) if (is.list(x)) isTRUE(x$enabled) else isTRUE(x), cfg$search$databases))
      search_start <- value_text(cfg$search$search_start_date)
      search_end <- value_text(cfg$search$search_end_date)
      if (identical(search_start, "Not specified")) search_start <- "Database inception"
      if (identical(search_end, "Not specified")) search_end <- "Current / not specified"

      canonical_block <- if (is.null(r$canonical)) {
        shiny::div(
          class = "srma-review-note",
          shiny::strong("Search concepts have not been prepared for this version yet."),
          shiny::br(),
          "That is expected for a review created in the setup wizard. Search concepts will be prepared and explicitly reviewed before literature search generation."
        )
      } else {
        c <- r$canonical
        shiny::tagList(
          shiny::div(class = "srma-summary-section",
            shiny::div(
              style = "display:flex;align-items:center;justify-content:space-between;gap:12px;",
              shiny::h4("Prepared search concepts"),
              shiny::actionButton(
                "edit_plan_search_terms",
                "Edit",
                class = "btn-outline-secondary srma-inline-edit"
              )
            ),
            shiny::tags$pre(c$terms)
          ),
          lapply(seq_along(c$decisions), function(i) {
            d <- c$decisions[[i]]
            shiny::div(class = "srma-summary-section",
              shiny::h4(d$question),
              shiny::p(d$why_it_matters),
              shiny::p(paste("Recommended:", d$recommended_option)),
              shiny::p(d$recommendation_rationale),
              shiny::selectInput(
                paste0("canonical_decision_", i), "Your explicit choice",
                c("Choose an option" = "", unlist(d$suggested_options)),
                selected = if (
                  is.list(r$decision_selections) &&
                  d$decision_id %in% names(r$decision_selections) &&
                  length(r$decision_selections[[d$decision_id]])
                ) r$decision_selections[[d$decision_id]] else ""
              )
            )
          }),
          shiny::checkboxInput(
            "approve_canonical",
            "I reviewed this configuration, these concepts and all listed decisions",
            FALSE
          ),
          shiny::actionButton("activate_canonical", "Approve and activate as a new saved version")
        )
      }

      shiny::tagList(
        if (isTRUE(r$agent_driven)) shiny::div(
          class = "srma-info srma-info-blue",
          shiny::strong("Toolkit-generated proposal"),
          shiny::br(),
          "Items marked automatic were proposed by the toolkit. Choices that need you are listed below; nothing is approved without you."
        ),
        shiny::div(class = "srma-summary-section",
          shiny::h4(if (isTRUE(r$agent_driven)) "Toolkit-generated review configuration" else "Saved review configuration"),
          shiny::div(class = "srma-summary-grid",
            editable_summary_item("Review title", value_text(cfg$project$title), "review_title", TRUE),
            editable_summary_item("Framework", value_text(cfg$research_question$framework), "framework"),
            summary_item("Project identifier", value_text(cfg$project$project_id)),
            editable_summary_item("Review question", value_text(cfg$research_question$question), "review_question", TRUE),
            editable_summary_item("Population", value_text(cfg$research_question$population), "population", TRUE),
            editable_summary_item("Intervention / exposure", value_text(cfg$research_question$intervention), "intervention", TRUE),
            editable_summary_item("Comparator", value_text(cfg$research_question$comparator), "comparator", TRUE),
            editable_summary_item("Primary outcomes", value_text(cfg$research_question$outcomes$primary), "primary_outcomes", TRUE),
            editable_summary_item("Secondary outcomes", value_text(cfg$research_question$outcomes$secondary), "secondary_outcomes", TRUE)
          )
        ),
        shiny::div(class = "srma-summary-section",
          shiny::h4("Eligibility"),
          shiny::div(class = "srma-summary-grid",
            editable_summary_item("Study designs", value_text(cfg$eligibility$study_designs$include), "study_designs", TRUE),
            editable_summary_item("Inclusion criteria", value_text(cfg$eligibility$inclusion), "inclusion_criteria", TRUE),
            editable_summary_item("Exclusion criteria", value_text(cfg$eligibility$exclusion), "exclusion_criteria", TRUE),
            editable_summary_item("Language", value_text(cfg$eligibility$language_restriction), "language_restriction", TRUE)
          )
        ),
        shiny::div(class = "srma-summary-section",
          shiny::h4("Search scope"),
          shiny::div(class = "srma-summary-grid",
            editable_summary_item("Databases", if (length(enabled_db)) paste(enabled_db, collapse = ", ") else "Not specified", "databases"),
            editable_summary_item("Search period", paste(search_start, "to", search_end), "search_period")
          )
        ),
        canonical_block
      )
    }

    output$canonical_review <- shiny::renderUI({
      canonical_review_ui(draft_review())
    })

    output$seed_canonical_review <- shiny::renderUI({
      shiny::req(input$project, input$version)
      x <- safe(request("view", list(project_id = input$project))); shiny::req(x)
      row <- x$versions[x$versions$id == input$version, , drop = FALSE]
      if (!nrow(row) || !"kind" %in% names(row) || !identical(as.character(row$kind[[1L]]), "SEED")) return(NULL)
      r <- draft_review()
      if (is.null(r) || !identical(r$project_id, input$project) || !identical(r$version_id, input$version)) return(NULL)
      canonical_review_ui(r)
    })

    shiny::observeEvent(input$activate_canonical, {
      r<-draft_review();shiny::req(r,input$project,input$version,r$canonical)
      c <- r$canonical
      if(!identical(r$project_id,input$project)||!identical(r$version_id,input$version)) {notice("Reload the draft for this selected version.");return()}
      # Say what is missing instead of a generic refusal.
      if(!isTRUE(input$approve_canonical)) {notice("Tick the box above the button to confirm that you reviewed the plan, then approve again.");return()}
      selections<-setNames(lapply(seq_along(c$decisions),function(i)input[[paste0("canonical_decision_",i)]]),
        vapply(c$decisions,`[[`,character(1),"decision_id"))
      unchosen<-names(selections)[!vapply(selections,function(x)length(x)==1L&&!is.na(x)&&nzchar(x),logical(1))]
      if(length(unchosen)) {notice(paste0("Choose an option for every decision before approving: ",paste(unchosen,collapse=", "),"."));return()}
      saved<-safe(request("activate_draft",list(
        project_id=r$project_id,
        version_id=r$version_id,
        job_id=r$job_id,
        selections=selections,
        edits=if (is.list(r$edits)) r$edits else list(),
        human_approved=isTRUE(input$approve_canonical)
      )))
      if(!is.null(saved)){
        draft_review(NULL)
        if (!is.null(saved$project_id) && srma_has_text(saved$project_id)) pending_project_selection(as.character(saved$project_id[[1L]]))
        if (!is.null(saved$version_id) && srma_has_text(saved$version_id)) pending_version_selection(as.character(saved$version_id[[1L]]))
        refresh(refresh()+1L)
        notice("The approved plan was saved as a new version. Next, complete protocol registration.")
        nav_section("review_setup")
        shiny::updateTabsetPanel(session, "page", selected = "Human Review Required")
      }
    })

    save_concepts <- function(terms_yaml) {
      saved<-safe(request("manual_concepts",list(project_id=input$project,version_id=input$version,terms_yaml=terms_yaml)))
      if(!is.null(saved)){
        if (srma_has_text(saved$project_id)) pending_project_selection(as.character(saved$project_id[[1L]]))
        if (srma_has_text(saved$version_id)) pending_version_selection(as.character(saved$version_id[[1L]]))
        refresh(refresh()+1L)
        notice("Your search concepts were saved as a new version. Review any open decisions to continue.")
        nav_section("review_setup")
        shiny::updateTabsetPanel(session, "page", selected = "Human Review Required")
      }
    }
    shiny::observeEvent(input$save_terms, {
      shiny::req(input$project,input$version,input$manual_terms)
      save_concepts(input$manual_terms)
    })
    # After activation: the edited copy of the approved concepts.
    shiny::observeEvent(input$save_revised_terms, {
      shiny::req(input$project,input$version,input$revise_terms)
      save_concepts(input$revise_terms)
    })
    # The run buttons and the closing next step follow the polled state, but
    # are drawn again only when a step's state changes (typing elsewhere on
    # the page is not disturbed).
    search_steps <- shiny::reactiveVal(NULL)
    shiny::observe({
      x <- state(); shiny::req(x, input$version)
      info <- database_info(); shiny::req(info)
      st <- srma_search_steps(x, input$version, info)
      st$activated <- srma_plan_approved(x$versions, input$version)
      if (!identical(st, shiny::isolate(search_steps()))) search_steps(st)
    })
    output$search_actions <- shiny::renderUI({
      st <- search_steps(); shiny::req(st)
      shiny::tagList(
        srma_step_button("generate_search", "Generate database searches", "\u2713 Database searches created",
          st$search, st$search_ready, primary = isTRUE(st$activated)),
        srma_step_button("retrieve_pubmed", "Retrieve quality-approved PubMed query", "\u2713 PubMed records retrieved",
          st$pubmed, st$pubmed_ready,
          blocked = if (!st$search_ready) "First create a search that passes the quality check.")
      )
    })
    output$preflight_action <- shiny::renderUI({
      st <- search_steps(); shiny::req(st)
      srma_step_button("preflight", "Check database inputs", "\u2713 Database inputs checked",
        st$preflight, st$preflight_ready,
        blocked = if (!st$all_inputs_ready) "Complete PubMed retrieval and save all required manual database exports first.")
    })
    output$search_next_step <- shiny::renderUI({
      st <- search_steps(); shiny::req(st)
      if (st$preflight_ready) {
        shiny::div(class = "srma-handoff-next srma-search-next",
          shiny::strong("Search & Import is complete for this version."),
          " ", shiny::span("Next: continue to Screening & Evidence. Duplicates are removed there and title/abstract screening begins."),
          shiny::br(),
          shiny::actionButton("continue_to_screening_bottom", "Continue to Screening & Evidence", class = "btn-primary"))
      } else {
        shiny::div(class = "srma-handoff-guidance srma-search-next",
          shiny::strong("Recommended next action: "), srma_search_next_text(st))
      }
    })
    for(op in c("initialize_project","generate_search","retrieve_pubmed")) local({
      operation<-op
      shiny::observeEvent(input[[operation]],{
        shiny::req(input$project,input$version)
        st<-shiny::isolate(search_steps())
        done<-is.list(st)&&((operation=="generate_search"&&isTRUE(st$search_ready))||(operation=="retrieve_pubmed"&&isTRUE(st$pubmed_ready)))
        if(done){notice("This step is already done in this version.");return()}
        id<-safe(request("submit",list(project_id=input$project,version_id=input$version,operation=operation)))
        if(!is.null(id)){
          refresh(refresh()+1L)
          notice("Request saved. Check its status and results.")
        }
      })
    })
    output$search_import_handoff <- shiny::renderUI({
      x <- state()
      shiny::req(x, input$version)

      info <- database_info()
      shiny::req(info)

      # A version saved by an export upload shows the searches and retrieval
      # of the version it was saved from.
      chain <- srma_version_chain(x$versions, input$version)
      latest_job <- function(operation, follow = TRUE) {
        versions_used <- if (follow) chain else input$version
        rows <- x$jobs[x$jobs$operation == operation & x$jobs$version_id %in% versions_used, , drop = FALSE]
        if (nrow(rows)) rows <- rows[rows$version_id == versions_used[versions_used %in% rows$version_id][[1L]], , drop = FALSE]
        if (!nrow(rows)) return(NULL)
        if ("created_at" %in% names(rows)) {
          rows <- rows[order(rows$created_at, decreasing = TRUE), , drop = FALSE]
        }
        rows[1, , drop = FALSE]
      }

      state_of <- function(job) {
        if (is.null(job) || !nrow(job)) return("")
        value <- as.character(job$state[[1L]])
        if (is.na(value)) "" else toupper(value)
      }

      message_of <- function(job, fallback = "") {
        if (is.null(job) || !nrow(job) || !"message" %in% names(job)) return(fallback)
        value <- as.character(job$message[[1L]])
        if (is.na(value) || !nzchar(trimws(value))) return(fallback)
        if (isTRUE(as.character(job$state[[1L]]) %in% c("FAILED", "USER_ACTION_REQUIRED")))
          return(srma_plain_job_failure(if ("error_code" %in% names(job)) job$error_code[[1L]] else "", value))
        srma_plain_text(value)
      }

      step_class <- function(state, complete = FALSE, action = FALSE) {
        if (isTRUE(complete)) return("complete")
        if (state %in% c("QUEUED", "RUNNING")) return("running")
        if (identical(state, "FAILED")) return("failed")
        if (identical(state, "USER_ACTION_REQUIRED") || isTRUE(action)) return("action")
        "pending"
      }

      step_badge <- function(state, complete = FALSE, action = FALSE) {
        if (isTRUE(complete)) return("COMPLETE")
        if (state %in% c("QUEUED", "RUNNING")) return(state)
        if (identical(state, "FAILED")) return("FAILED")
        if (identical(state, "USER_ACTION_REQUIRED") || isTRUE(action)) return("ACTION")
        "PENDING"
      }

      step_ui <- function(title, state, detail, complete = FALSE, action = FALSE) {
        cls <- step_class(state, complete, action)
        shiny::div(
          class = paste("srma-handoff-step", cls),
          shiny::div(
            class = "srma-handoff-step-head",
            shiny::span(title, class = "srma-handoff-step-title"),
            shiny::span(
              if (identical(cls, "running")) shiny::span(class = "srma-badge-spin"),
              step_badge(state, complete, action), class = "srma-handoff-badge")
          ),
          shiny::p(detail)
        )
      }

      search_job <- latest_job("generate_search")
      pubmed_job <- latest_job("retrieve_pubmed")
      # The check applies to this version's own files only.
      preflight_job <- latest_job("validate_database_inputs", follow = FALSE)

      search_state <- state_of(search_job)
      pubmed_state <- state_of(pubmed_job)
      preflight_state <- state_of(preflight_job)

      search_ready <- identical(search_state, "COMPLETE")
      pubmed_ready <- identical(pubmed_state, "COMPLETE")
      preflight_ready <- identical(preflight_state, "COMPLETE")

      manual <- Filter(function(db) identical(db$mode, "guided_manual"), info)
      manual_ready <- length(manual) == 0L || all(vapply(
        manual,
        function(db) isTRUE(db$input_present),
        logical(1)
      ))
      all_inputs_ready <- length(info) > 0L && all(vapply(
        info,
        function(db) isTRUE(db$input_present),
        logical(1)
      ))

      manual_detail <- if (!length(manual)) {
        "No manual database export is required for this review."
      } else {
        paste(
          vapply(
            manual,
            function(db) paste0(
              db$label,
              ": ",
              if (isTRUE(db$input_present)) "saved" else "export required"
            ),
            character(1)
          ),
          collapse = " · "
        )
      }

      search_detail <- if (search_ready) {
        "The database search strategies passed the quality check."
      } else if (search_state %in% c("QUEUED", "RUNNING")) {
        message_of(search_job, "Generating and validating database search strategies.")
      } else if (identical(search_state, "FAILED")) {
        message_of(search_job, "Search generation did not complete.")
      } else if (identical(search_state, "USER_ACTION_REQUIRED")) {
        message_of(search_job, "Search quality needs review before retrieval.")
      } else {
        "Generate and validate the approved database search strategies first."
      }

      pubmed_count <- if (pubmed_ready && is.data.frame(x$pubmed_counts) && nrow(x$pubmed_counts)) {
        x$pubmed_counts[x$pubmed_counts$job_id == pubmed_job$id[[1L]], , drop = FALSE]
      }
      pubmed_detail <- if (pubmed_ready && !is.null(pubmed_count) && nrow(pubmed_count)) {
        n_fmt <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
        retrieved <- pubmed_count$retrieved[[1L]]
        searched <- pubmed_count$searched[[1L]]
        shiny::tagList(
          shiny::strong(paste0(n_fmt(retrieved), " PubMed records retrieved.")),
          shiny::br(),
          if (!is.na(searched) && searched != retrieved) {
            paste0("PubMed reported ", n_fmt(searched), " records for this search; ",
              n_fmt(retrieved), " unique records could be read. See the download report under Results.")
          } else {
            "All records found by the exact quality-approved query were retrieved."
          }
        )
      } else if (pubmed_ready) {
        "PubMed records were retrieved automatically from the exact quality-approved query."
      } else if (pubmed_state %in% c("QUEUED", "RUNNING")) {
        message_of(pubmed_job, "Retrieving PubMed records.")
      } else if (identical(pubmed_state, "FAILED")) {
        message_of(pubmed_job, "PubMed retrieval did not complete.")
      } else if (identical(pubmed_state, "USER_ACTION_REQUIRED")) {
        message_of(pubmed_job, "PubMed retrieval needs attention.")
      } else if (search_ready) {
        "Search quality passed. Run PubMed retrieval next."
      } else {
        "Available after the searches pass the quality check."
      }

      manual_action <- pubmed_ready && !manual_ready
      manual_state <- if (manual_ready) "COMPLETE" else if (manual_action) "USER_ACTION_REQUIRED" else ""

      preflight_detail <- if (preflight_ready) {
        "All database files passed the check."
      } else if (preflight_state %in% c("QUEUED", "RUNNING")) {
        message_of(preflight_job, "Checking enabled database inputs.")
      } else if (identical(preflight_state, "FAILED")) {
        message_of(preflight_job, "The database search check did not finish.")
      } else if (identical(preflight_state, "USER_ACTION_REQUIRED")) {
        message_of(preflight_job, "One or more enabled database inputs still need attention.")
      } else if (all_inputs_ready) {
        "All enabled inputs are present. Run Check database inputs."
      } else {
        "Complete PubMed retrieval and save every required manual database export first."
      }

      next_guidance <- if (!search_ready) {
        "Next: create the database searches and wait for the quality check."
      } else if (!pubmed_ready) {
        "Next: retrieve the quality-approved PubMed query. PubMed records will be collected automatically."
      } else if (!manual_ready) {
        "Next: run each displayed manual-database strategy (such as Embase, CENTRAL, Web of Science or Scopus) in that database, export all results as RIS, and save each export here."
      } else if (!preflight_ready) {
        "Next: all enabled database inputs are present. Run Check database inputs."
      } else {
        "Search/import is complete for this saved version. Continue to Screening & Evidence."
      }

      # A running step shows a spinner, how long it has run and that waiting
      # is expected (state() refreshes every 1.5 seconds, so the time moves).
      running_note <- NULL
      for (rj in list(
        list(job = search_job, state = search_state, title = "Creating and checking the database searches"),
        list(job = pubmed_job, state = pubmed_state, title = "Retrieving PubMed records"),
        list(job = preflight_job, state = preflight_state, title = "Checking the database files")
      )) {
        if (!rj$state %in% c("QUEUED", "RUNNING")) next
        started <- suppressWarnings(as.POSIXct(sub("Z$", "", as.character(rj$job$created_at[[1L]])),
          format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC"))
        mins <- if (is.na(started)) NA_integer_ else
          max(0L, as.integer(floor(as.numeric(difftime(Sys.time(), started, units = "mins")))))
        elapsed <- if (is.na(mins)) "" else if (mins < 1L) "Started less than a minute ago." else
          paste0("Running for ", mins, " min.")
        pct <- suppressWarnings(as.integer(rj$job$progress[[1L]]))
        running_note <- srma_running_note(
          paste0(rj$title, if (!is.na(pct) && pct > 0L) paste0(" (", pct, "%)") else "", "..."),
          shiny::tagList(srma_long_wait_text, if (nzchar(elapsed)) shiny::tagList(shiny::br(), shiny::span(elapsed)))
        )
        break
      }

      shiny::div(
        class = "srma-handoff",
        shiny::h4("Search & import handoff"),
        running_note,
        shiny::p(
          "Follow these four checkpoints. PubMed is retrieved automatically; licensed/manual databases remain user-export steps.",
          class = "srma-handoff-intro"
        ),
        shiny::div(
          class = "srma-handoff-grid",
          step_ui("1. Search quality", search_state, search_detail, complete = search_ready),
          step_ui(
            "2. PubMed retrieval",
            pubmed_state,
            pubmed_detail,
            complete = pubmed_ready,
            action = search_ready && !pubmed_ready &&
              !pubmed_state %in% c("QUEUED", "RUNNING", "FAILED")
          ),
          step_ui("3. Manual databases", manual_state, manual_detail, complete = manual_ready, action = manual_action),
          step_ui(
            "4. Check database inputs",
            preflight_state,
            preflight_detail,
            complete = preflight_ready,
            action = all_inputs_ready && !preflight_ready &&
              !preflight_state %in% c("QUEUED", "RUNNING", "FAILED")
          )
        ),
        if (pubmed_ready) {
          shiny::div(
            class = "srma-pubmed-files-note",
            shiny::strong("PubMed retrieval results are available."),
            shiny::br(),
            "The retrieved records and report are under Results.",
            shiny::br(),
            shiny::actionButton(
              "view_pubmed_results",
              "View PubMed result files"
            )
          )
        },
        if (preflight_ready) {
          shiny::div(
            class = "srma-handoff-next",
            shiny::strong("All database inputs are ready."),
            "PubMed and all required database files passed the check. The next stage will prepare the screening evidence set, merge and deduplicate records, and begin title/abstract screening.",
            shiny::br(),
            shiny::actionButton(
              "continue_to_screening_evidence",
              "Continue to Screening & Evidence",
              class = "btn-primary"
            )
          )
        } else {
          shiny::div(
            class = "srma-handoff-guidance",
            shiny::strong("Recommended next action: "),
            next_guidance
          )
        }
      )
    })

    output$quality_status<-shiny::renderUI({
      x<-state();shiny::req(x,input$version)
      # An export-upload version shows the search of the version it was saved from.
      chain<-srma_version_chain(x$versions,input$version)
      j<-x$jobs[x$jobs$version_id %in% chain & x$jobs$operation=="generate_search",,drop=FALSE]
      if(nrow(j)) j<-j[j$version_id==chain[chain %in% j$version_id][[1L]],,drop=FALSE]

      if(!nrow(j)) {
        return(shiny::div(
          class="srma-search-status status-idle",
          "No generated search quality result for this version."
        ))
      }

      state_value <- toupper(as.character(j$state[[1L]]))
      message_value <- as.character(j$message[[1L]])
      if (is.na(message_value) || !nzchar(trimws(message_value))) message_value <- "Search processing status updated."

      status_class <- switch(
        state_value,
        "QUEUED" = "status-running",
        "RUNNING" = "status-running",
        "COMPLETE" = "status-complete",
        "USER_ACTION_REQUIRED" = "status-action",
        "FAILED" = "status-failed",
        "status-idle"
      )

      shiny::div(
        class=paste("srma-search-status", status_class),
        shiny::strong(state_value),
        shiny::span(message_value)
      )
    })
    output$database_validation <- shiny::renderTable({
      shiny::invalidateLater(2000, session); shiny::req(token(), input$project, input$version)
      safe(request("database_status", list(project_id = input$project, version_id = input$version)))
    })
    output$strategy_download <- shiny::downloadHandler(
      filename = function() paste0(if (input$strategy_database %in% c("pubmed", "embase", "central", "wos", "scopus")) input$strategy_database else "database", "_search.txt"),
      content = function(file) {
        if (is.null(safe(request("download_strategy", list(project_id = input$project, version_id = input$version,
          database = input$strategy_database, destination = file))))) stop("This download is unavailable.", call. = FALSE)
      })
    # A chosen file is only sent to the page; it is saved when the button is
    # clicked. Until then the page says so, naming the file and the database.
    saved_export_path <- shiny::reactiveVal(NULL)
    output$export_pending_hint <- shiny::renderUI({
      f <- input$export_file
      if (!is.data.frame(f) || !nrow(f) || identical(saved_export_path(), paste(f$datapath, collapse = "|"))) return(NULL)
      db <- input$upload_database
      info <- database_info()
      label <- if (is.list(info)) unlist(lapply(info, function(x) if (identical(x$database, db)) x$label)) else NULL
      label <- if (length(label)) label[[1L]] else db
      shiny::div(class = "srma-export-pending", role = "status",
        shiny::strong(paste0("Not saved yet: ", paste(f$name, collapse = ", "), " (", label, ").")),
        " ", shiny::span("Click Save export as new version to save it."))
    })
    shiny::observeEvent(input$upload_export, {
      shiny::req(input$export_file, input$project, input$version, upload_root)
      saved <- safe(request("upload_database", list(project_id = input$project, version_id = input$version,
        database = input$upload_database, upload = input$export_file)))
      if (!is.null(saved)) {
        if (!is.null(saved$project_id) && srma_has_text(saved$project_id)) {
          pending_project_selection(as.character(saved$project_id[[1L]]))
        }
        if (!is.null(saved$version_id) && srma_has_text(saved$version_id)) {
          pending_version_selection(as.character(saved$version_id[[1L]]))
        }
        refresh(refresh() + 1L)
        n_files <- suppressWarnings(as.integer(saved$files %||% 1L))
        n_records <- suppressWarnings(as.numeric(saved$records %||% NA))
        counted <- if (length(n_records) == 1L && !is.na(n_records)) {
          paste0(if (isTRUE(n_files > 1L)) paste0(n_files, " files combined, ") else "",
            format(n_records, big.mark = ",", scientific = FALSE, trim = TRUE), " records. ")
        } else ""
        saved_export_path(paste(input$export_file$datapath, collapse = "|"))
        notice(paste0("Export saved as a new version, which is now selected. ", counted,
          "Continue the remaining imports there."))
      }
    })
    shiny::observeEvent(input$preflight, {
      shiny::req(input$project, input$version)
      st <- shiny::isolate(search_steps())
      if (is.list(st) && isTRUE(st$preflight_ready)) { notice("This step is already done in this version."); return() }
      id <- safe(request("submit", list(project_id = input$project, version_id = input$version, operation = "validate_database_inputs")))
      if (!is.null(id)) {
        refresh(refresh() + 1L)
        notice("Checking the database searches. When the check passes, continue to Screening & Evidence.")
      }
    })

    go_to_screening <- function() {
      shiny::req(input$project, input$version)
      x <- state()
      shiny::req(x)
      rows <- x$jobs[
        x$jobs$version_id == input$version &
          x$jobs$operation == "validate_database_inputs" &
          x$jobs$state == "COMPLETE",
        , drop = FALSE
      ]
      if (!nrow(rows)) {
        notice("The database search check must pass for this version before screening can begin.")
        return()
      }
      nav_section("studies")
      shiny::updateTabsetPanel(session, "page", selected = "Screening / Evidence")
      notice("Search and database import are complete. Continue with screening-set preparation and evidence review.")
    }
    shiny::observeEvent(input$continue_to_screening_evidence, go_to_screening(), ignoreInit = TRUE)
    shiny::observeEvent(input$continue_to_screening_bottom, go_to_screening(), ignoreInit = TRUE)
  }
  shiny::shinyApp(ui, server)
}
