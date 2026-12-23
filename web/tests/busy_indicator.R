# Slow screens show a "Working..." banner after a short delay instead of looking
# frozen (2026-12-16). Renders the real page and checks the banner and its rule.
if (dir.exists("web/.library")) .libPaths(c(normalizePath("web/.library"), .libPaths()))
source("web/load.R"); source("web/ui/app.R")
local({
  app<-web_app(web_settings(data_root=tempfile("busy-ui-")))
  r<-app$httpHandler(list(PATH_INFO="/",REQUEST_METHOD="GET",HTTP_HOST="127.0.0.1",QUERY_STRING="",rook.input=NULL))
  h<-paste(if(is.list(r))r$content else as.character(r),collapse="")
  stopifnot(grepl('class="srma-busy"',h,fixed=TRUE),grepl('role="status"',h,fixed=TRUE),
    grepl("Working... please wait",h,fixed=TRUE),
    grepl("html.shiny-busy .srma-busy { display:flex; opacity:0; animation:srma-busy-in .2s ease 1.5s forwards; }",h,fixed=TRUE))
  # A moving bar and elapsed time; after 8 s a note says the wait is expected.
  stopifnot(grepl('class="srma-busy-bar"',h,fixed=TRUE),grepl('class="srma-busy-time" data-srma-no-i18n="true"',h,fixed=TRUE),
    grepl("This is taking a while. Please keep this page open; you do not need to click again.",h,fixed=TRUE),
    grepl("if(s>=8)root.classList.add('srma-busy-slow');",h,fixed=TRUE),
    grepl("html.srma-busy-slow .srma-busy-long { display:inline; }",h,fixed=TRUE))
  # One click is enough: a pressed button waits until the server is idle.
  stopifnot(grepl("b.classList.contains('srma-clicked')){ev.preventDefault();ev.stopImmediatePropagation();return;}",h,fixed=TRUE),
    grepl("jQuery(document).on('shiny:idle'",h,fixed=TRUE),grepl(".action-button.srma-clicked { pointer-events:none;",h,fixed=TRUE))
})
# Running steps and failed steps speak plainly.
local({
  n<-as.character(srma_running_note("Checking the manuscript."))
  stopifnot(grepl('class="srma-running" role="status"',n,fixed=TRUE),grepl("Checking the manuscript.",n,fixed=TRUE),
    grepl(srma_long_wait_text,n,fixed=TRUE),grepl("srma-running-dot",n,fixed=TRUE))
  stopifnot(identical(srma_failed_notice("The file could not be read."),"This step did not finish. The file could not be read. Then try again."),
    identical(srma_failed_notice("Reload the page and try again."),"This step did not finish. Reload the page and try again."),
    identical(srma_failed_notice(""),"This step did not finish. Try again; if it happens again, ask your administrator."),
    identical(srma_failed_notice(character()),"This step did not finish. Try again; if it happens again, ask your administrator."))
  ko<-jsonlite::fromJSON("web/ui/i18n_ko.json",simplifyVector=FALSE)$exact
  stopifnot(all(c("This step did not finish.","Then try again.",srma_long_wait_text,"Checking the manuscript.",
    "This is taking a while. Please keep this page open; you do not need to click again.") %in% names(ko)))
})
cat("busy_indicator: PASS\n")
