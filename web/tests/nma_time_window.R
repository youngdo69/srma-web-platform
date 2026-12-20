# Network plan when studies report different time points inside one window
# (for example week 6 and week 8 for "6 to 8 weeks"). Synthetic numbers.
source("web/load.R"); source("web/tests/fixture.R")
reject <- function(expr) { e <- tryCatch({ force(expr); NULL }, error = identity); stopifnot(inherits(e, "error")); invisible(e) }
s <- web_settings(data_root = tempfile("nma-window-")); con <- web_db(s); web_migrate(con, s); web_local_identity(con); actor <- "local-researcher"
source("web/tests/fixtures/nma_project.R")
spec_for <- function(fx) {
  cat0 <- web_nma_catalog(con, s, actor, fx$v$project_id, fx$v$version_id)
  labels <- cat0$data$response$suggestions[c("outcome_row_id", "intervention_label", "comparator_label")]; labels$intervention_label[5] <- "Drug B"
  dict <- data.frame(arm_label = c("Drug A", "Placebo", "Drug B"), treatment = c("Drug A", "Placebo", "Drug B"), rationale = "")
  list(group = "response", row_ids = as.list(fx$rows$outcome_row_id), labels = web_nma_records(labels),
    dictionary = web_nma_records(dict), reference_treatment = "Placebo", small_values = "BAD", method_tau = "REML",
    method_rationale = "", transitivity = "SIMILAR", transitivity_note = "Same synthetic population",
    exclusions = structure(list(), names = character()), rationale = "Synthetic protocol section 5")
}
tp <- c("6 weeks", "8 weeks", "8 weeks", "6 weeks", "6 weeks")
fx <- nma_fixture_project(con, s, actor, timepoints = tp); spec <- spec_for(fx)
e <- reject(web_nma_plan(con, s, actor, fx$v$project_id, fx$v$version_id, spec))
stopifnot(grepl("different time points \\(6 weeks, 8 weeks\\)", conditionMessage(e)))
bad <- spec; bad$time_window <- "  "; reject(web_nma_plan(con, s, actor, fx$v$project_id, fx$v$version_id, bad))
spec$time_window <- "6 to 8 weeks"
plan <- web_nma_plan(con, s, actor, fx$v$project_id, fx$v$version_id, spec)
pv <- web_nma_view(con, s, actor, plan$project_id, plan$version_id)
stopifnot(identical(pv$plan$timepoint, "6 to 8 weeks"), identical(unname(unlist(pv$plan$reported_timepoints)), tp),
  identical(names(pv$plan$reported_timepoints), fx$rows$outcome_row_id))
cat("PASS: different time points need a named time window; the plan keeps each row's reported time point\n")
fx2 <- nma_fixture_project(con, s, actor); spec2 <- spec_for(fx2)
p2 <- web_nma_view(con, s, actor, (x <- web_nma_plan(con, s, actor, fx2$v$project_id, fx2$v$version_id, spec2))$project_id, x$version_id)
stopifnot(identical(p2$plan$timepoint, "8 weeks"), is.null(p2$plan$reported_timepoints))
cat("PASS: one time point needs no window and is used as before\n")
