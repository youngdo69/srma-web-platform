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
})
cat("busy_indicator: PASS\n")
