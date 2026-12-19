# Demo instance for the network meta-analysis browser walk-through.
# Development only: a fresh data folder, the synthetic fixture project of
# web/tests/fixtures/nma_project.R (with its one labelled seam), and the job
# worker running inside this process so the seam applies to it too.
# Never use for real reviews.
#   SRMA_WEB_DATA=<empty folder> SRMA_WEB_PORT=3841 Rscript --vanilla web/tests/fixtures/nma_demo_app.R
# NMA_DEMO_START=results starts at step 5 with a saved result.
source("web/load.R"); source("web/ui/app.R")
source("web/tests/fixture.R"); source("web/tests/fixtures/nma_project.R")
settings <- web_settings()
con <- web_db(settings); web_migrate(con, settings); web_local_identity(con)
stopifnot(!nrow(web_query(con, "SELECT id FROM projects")))   # always a fresh folder
fx <- nma_fixture_project(con, settings, "local-researcher")
message("[NMA DEMO] fixture project ", fx$v$project_id, " version ", fx$v$version_id)
if (identical(Sys.getenv("NMA_DEMO_START"), "results")) {
  # Steps 1-4 done by the service (they were walked in the browser before), so
  # the walk-through starts at step 5 with a saved result.
  actor <- "local-researcher"; v <- fx$v; rows <- fx$rows
  sug <- web_nma_catalog(con, settings, actor, v$project_id, v$version_id)$data$response$suggestions
  labels <- sug[c("outcome_row_id", "intervention_label", "comparator_label")]; labels$intervention_label[5] <- "Drug B"
  dict <- data.frame(arm_label = c("Drug A", "Placebo", "Drug B"), treatment = c("Drug A", "Placebo", "Drug B"), rationale = "")
  spec <- list(group = "response", row_ids = as.list(rows$outcome_row_id), labels = web_nma_records(labels),
    dictionary = web_nma_records(dict), reference_treatment = "Placebo", small_values = "BAD", method_tau = "REML",
    method_rationale = "", transitivity = "SIMILAR", transitivity_note = "Same synthetic population, dose range and follow-up",
    exclusions = structure(list(), names = character()), rationale = "Synthetic protocol section 5")
  plan <- web_nma_plan(con, settings, actor, v$project_id, v$version_id, spec)
  gate <- web_query(con, "SELECT id FROM gates WHERE version_id=?v AND gate_type='nma_plan'", v = plan$version_id)$id
  web_decide_gate(con, actor, plan$project_id, gate, "APPROVED", "Demo: plan checked")
  j <- web_submit(con, settings, actor, plan$project_id, plan$version_id, "run_network_meta_analysis"); web_worker_once(con, settings)
  res <- web_nma_accept(con, settings, actor, plan$project_id, plan$version_id, j)
  message("[NMA DEMO] result version ", res$version_id)
}
web_deployment_preflight(con, settings)
worker_tick <- function() {
  tryCatch(web_worker_once(con, settings), error = function(e) message("[NMA DEMO] worker: ", conditionMessage(e)))
  later::later(worker_tick, 2)
}
later::later(worker_tick, 2)
options(shiny.sanitize.errors = TRUE)
shiny::runApp(web_app(settings), host = settings$host, port = settings$port, launch.browser = FALSE)
