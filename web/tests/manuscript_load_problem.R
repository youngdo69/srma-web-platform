source("web/load.R"); source("web/ui/app.R")

# A saved manuscript version that cannot be opened (for example, missing saved
# files) must say so plainly instead of asking the user to pick another version.
local({
  versions <- data.frame(id = c("m1", "e1"), manuscript_stage = c("REVIEW_REQUIRED", ""),
    stringsAsFactors = FALSE)
  request <- function(action, args) {
    if (identical(action, "view")) return(list(versions = versions, jobs = data.frame()))
    if (identical(action, "manuscript_catalog") && identical(args$version_id, "e1"))
      return(list(title = "T", pmids = list(), analyses = data.frame(version_id = character(), label = character()),
        artifacts = data.frame(id = character(), logical_name = character(), analysis_version = character())))
    stop("saved file missing")
  }
  notices <- character()
  server <- function(input, output, session)
    web_c2_server(input, output, session, request, safe = function(x) x,
      notice = function(m) notices <<- c(notices, m), refresh = shiny::reactiveVal(0L))
  shiny::testServer(server, {
    session$setInputs(project = "p", version = "m1", page = "Manuscript"); session$flushReact()
    msg <- output$manuscript_production_status
    stopifnot(grepl("could not be opened", msg), !grepl("Evidence Version|PLAN", msg))
    session$setInputs(manuscript_generate = 1); session$flushReact()
    msg <- output$manuscript_production_status
    stopifnot(grepl("could not be made", msg), grepl("could not be opened", msg), !grepl("FAILED", msg))

    # An ordinary study-data version is not reported as broken.
    session$setInputs(version = "e1"); session$flushReact()
    stopifnot(!grepl("could not be opened", output$manuscript_production_status))
  })
  cat("Manuscript load problem message PASS\n")
})
