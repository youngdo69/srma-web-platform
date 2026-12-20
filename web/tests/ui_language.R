# English/Korean display switch (2026-12-20). Korean mode translates the on-screen
# guidance only; manuscripts and generated files stay English. Renders the real
# page and checks the switch, the embedded dictionary and the audit labels.
if (dir.exists("web/.library")) .libPaths(c(normalizePath("web/.library"), .libPaths()))
source("web/load.R"); source("web/ui/app.R")
local({
  d <- web_i18n_dictionary()
  stopifnot(length(d$exact) > 1000L, is.character(unlist(d$exact)),
    identical(d$exact[["Final check"]], "최종 점검"))
  # Every pattern must compile and keep the placeholders its replacement uses.
  for (p in d$patterns) {
    rx <- paste0("^", p[[1]], "$")
    stopifnot(!inherits(tryCatch(grepl(rx, "x", perl = TRUE), error = identity), "error"))
    groups <- lengths(regmatches(p[[1]], gregexpr("(?<!\\\\)\\((?!\\?)", p[[1]], perl = TRUE)))
    used <- as.integer(sub("\\$", "", regmatches(p[[2]], gregexpr("\\$[0-9]", p[[2]]))[[1]]))
    stopifnot(all(used <= groups))
  }
  app <- web_app(web_settings(data_root = tempfile("ui-lang-")))
  r <- app$httpHandler(list(PATH_INFO = "/", REQUEST_METHOD = "GET", HTTP_HOST = "127.0.0.1", QUERY_STRING = "", rook.input = NULL))
  h <- paste(if (is.list(r)) r$content else as.character(r), collapse = "")
  stopifnot(grepl('class="srma-lang"', h, fixed = TRUE), grepl('data-lang="ko"', h, fixed = TRUE),
    grepl('data-lang="en"', h, fixed = TRUE), grepl("window.SRMA_I18N_KO=", h, fixed = TRUE),
    grepl("window.srmaI18n", h, fixed = TRUE))
  # The embedded dictionary cannot close its own script tag.
  js <- regmatches(h, regexpr("window\\.SRMA_I18N_KO=.*?;</script>", h, perl = TRUE))
  js <- sub(";</script>$", "", js)
  stopifnot(length(js) == 1L, !grepl("</", js, fixed = TRUE))
  # NMA activity reads in plain words in both languages.
  a <- srma_audit_display(data.frame(event_type = c("NMA_PLAN_SAVED", "NMA_APPROVED_SAVED"),
    detail = c("{}", "{}"), created_at = c("2026-12-20T00:00:00Z", "2026-12-20T00:00:01Z"), stringsAsFactors = FALSE))
  stopifnot(any(unlist(a) == "Network analysis plan saved"), any(unlist(a) == "Network analysis approved"),
    identical(d$exact[["Network analysis approved"]], "네트워크 분석 승인됨"))
})
cat("ui_language: PASS\n")
