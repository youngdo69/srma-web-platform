# Demo instance for the network meta-analysis browser walk-through.
# Development only: a fresh data folder, the synthetic fixture project of
# web/tests/fixtures/nma_project.R (with its one labelled seam), and the job
# worker running inside this process so the seam applies to it too.
# Never use for real reviews.
#   SRMA_WEB_DATA=<empty folder> SRMA_WEB_PORT=3841 Rscript --vanilla web/tests/fixtures/nma_demo_app.R
source("web/load.R"); source("web/ui/app.R")
source("web/tests/fixture.R"); source("web/tests/fixtures/nma_project.R")
settings <- web_settings()
con <- web_db(settings); web_migrate(con, settings); web_local_identity(con)
stopifnot(!nrow(web_query(con, "SELECT id FROM projects")))   # always a fresh folder
fx <- nma_fixture_project(con, settings, "local-researcher")
message("[NMA DEMO] fixture project ", fx$v$project_id, " version ", fx$v$version_id)
web_deployment_preflight(con, settings)
worker_tick <- function() {
  tryCatch(web_worker_once(con, settings), error = function(e) message("[NMA DEMO] worker: ", conditionMessage(e)))
  later::later(worker_tick, 2)
}
later::later(worker_tick, 2)
options(shiny.sanitize.errors = TRUE)
shiny::runApp(web_app(settings), host = settings$host, port = settings$port, launch.browser = FALSE)
