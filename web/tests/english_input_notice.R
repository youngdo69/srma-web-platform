# Typed entries are used as English (searches, protocol, manuscript). While the
# screen is in Korean, a note above every step asks for English input, and the
# plan drafted from the research topic is written in English (2026-12-25).
if (dir.exists("web/.library")) .libPaths(c(normalizePath("web/.library"), .libPaths()))
source("web/load.R"); source("web/ui/app.R")
en <- "Please write all entries in English: research topics, plan edits, screening notes and comments. Searches, protocols and manuscripts are produced in English."
local({
  app <- web_app(web_settings(data_root = tempfile("english-input-ui-")))
  r <- app$httpHandler(list(PATH_INFO = "/", REQUEST_METHOD = "GET", HTTP_HOST = "127.0.0.1", QUERY_STRING = "", rook.input = NULL))
  h <- paste(if (is.list(r)) r$content else as.character(r), collapse = "")
  # In the page shell, so it stays visible on every step; hidden unless Korean.
  stopifnot(grepl('class="srma-english-input" id="srma-english-input" role="note"', h, fixed = TRUE),
    grepl(en, h, fixed = TRUE),
    grepl(".srma-english-input { display:none;", h, fixed = TRUE),
    grepl("html[lang='ko'] .srma-english-input { display:block; }", h, fixed = TRUE),
    regexpr('id="srma-english-input"', h, fixed = TRUE) < regexpr('id="workspace_ui"', h, fixed = TRUE))
  # The language switch sets html[lang], which the rule above follows.
  stopifnot(grepl("document.documentElement.setAttribute('lang', lang);", h, fixed = TRUE))
  # The note itself is not marked as untranslatable.
  stopifnot(!grepl('id="srma-english-input"[^>]*data-srma-no-i18n', h))
})
local({
  ko <- jsonlite::fromJSON("web/ui/i18n_ko.json", simplifyVector = FALSE)$exact
  stopifnot(en %in% names(ko), startsWith(ko[[en]], "모든 입력은 영어로 해 주세요."))
})
local({
  p <- paste(readLines("prompts/project_initialization_prompt.md", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  stopifnot(grepl("OUTPUT LANGUAGE", p, fixed = TRUE),
    grepl("Write every generated text value in English, whatever language the seed is written in", p, fixed = TRUE),
    grepl("do not leave non-English words in any field", p, fixed = TRUE))
})
cat("english_input_notice: PASS\n")
