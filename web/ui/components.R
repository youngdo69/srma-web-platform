# Shared researcher-facing UI components (summaries, folded details, step
# cards). Sourced once by web/load.R so every page module, web/qc/runtime.R
# and the tests use the same definitions.
srma_has_text <- function(x) {
  !is.null(x) && length(x) > 0L && nzchar(trimws(as.character(x[[1L]])))
}

# Plain summaries for researchers; raw records stay available but folded away.
srma_details <- function(..., label = "Technical details") {
  shiny::tags$details(class = "srma-details", shiny::tags$summary(label), ...)
}

srma_json_details <- function(x, label = "Technical details") {
  srma_details(shiny::tags$pre(as.character(jsonlite::toJSON(x, auto_unbox = TRUE,
    pretty = TRUE, null = "null", na = "null", digits = NA))), label = label)
}

srma_summary_list <- function(items) {
  items <- Filter(function(v) !is.null(v) && length(v) && any(nzchar(trimws(as.character(unlist(v))))), items)
  if (!length(items)) return(NULL)
  shiny::tags$dl(class = "srma-summary-list", lapply(names(items), function(k)
    shiny::tagList(shiny::tags$dt(k), shiny::tags$dd(paste(as.character(unlist(items[[k]])), collapse = ", ")))))
}

# Display-only rounding; stored results keep full precision.
srma_format_number <- function(x, p_value = FALSE) {
  v <- suppressWarnings(as.numeric(x))
  if (length(x) != 1L || is.na(v)) return(paste(unlist(x), collapse = "; "))
  if (p_value && v < 0.001) return("<0.001")
  if (v == round(v) && abs(v) < 1e6) return(format(v, scientific = FALSE))
  formatC(v, digits = 3, format = "f")
}

# Numbered step cards for multi-step pages, and a banner naming the current step.
srma_step <- function(number, title, ..., hint = NULL) {
  shiny::div(class = "srma-step",
    shiny::div(class = "srma-step-head", shiny::span(number, class = "srma-step-num"), shiny::h4(title)),
    if (!is.null(hint)) shiny::p(hint, class = "srma-step-hint"),
    ...)
}

srma_step_banner <- function(number, total, title, text = NULL, done = FALSE) {
  shiny::div(class = paste("srma-step-banner", if (isTRUE(done)) "done" else ""),
    shiny::strong(if (isTRUE(done)) title else paste0("Step ", number, " of ", total, ": ", title)),
    if (!is.null(text)) shiny::span(text))
}

srma_version_name <- function(versions, id) {
  if (!srma_has_text(id) || is.null(versions) || !nrow(versions) || !"label" %in% names(versions)) return("")
  hit <- versions$label[versions$id == as.character(id[[1L]])]
  if (length(hit)) hit[[1L]] else ""
}
