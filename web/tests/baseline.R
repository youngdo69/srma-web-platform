test_library <- Sys.getenv("SRMA_WEB_LIBRARY", "web/.library")
if (dir.exists(test_library)) .libPaths(c(normalizePath(test_library), .libPaths()))
library(digest)
web_sha <- function(path) digest::digest(file = path, algo = "sha256")
source("web/tests/fixture.R")
engine <- normalizePath(".")
manifest <- jsonlite::read_json("web/docs/engine-source-manifest.json")
# Same rule as web_register_engine(): the frozen manifest pins every file, but a
# Web file listed in the approved development overlay is pinned by the overlay
# instead. The overlay must be bound to this manifest and may only replace
# web/ files, so scientific sources (R/, config/, renv) stay pinned by the
# manifest itself.
overlay <- jsonlite::read_json("web/docs/approved-web-overlay.json")
stopifnot(identical(overlay$base_manifest_sha256, web_sha("web/docs/engine-source-manifest.json")),
  all(startsWith(names(overlay$files), "web/")))
expected <- function(p) if (p %in% names(overlay$files)) overlay$files[[p]] else manifest[[p]]
stopifnot(all(vapply(names(manifest), function(p) identical(web_sha(p), expected(p)), logical(1))))
stopifnot(all(vapply(setdiff(names(overlay$files), names(manifest)),
  function(p) identical(web_sha(p), overlay$files[[p]]), logical(1))))
scientific <- names(manifest)[!startsWith(names(manifest), "web/")]
stopifnot(length(scientific) > 0L, !any(scientific %in% names(overlay$files)))
cat("PASS: scientific source manifest unchanged:", length(scientific), "scientific files;",
  length(overlay$files), "approved Web overlay files\n")
root <- web_fixture(tempfile("canonical-smoke-"), "synthetic_check")
dir.create(file.path(root, "R/utils"), recursive = TRUE)
for (p in c("config_utils.R", "path_utils.R")) file.copy(file.path("R/utils", p), file.path(root, "R/utils", p))
setwd(root)
e <- new.env(parent = globalenv())
capture.output(sys.source(file.path(engine, "R/12_validate_search_strategies.R"), envir = e))
stopifnot(file.exists("results/logs/search_strategy_validation.csv"), file.exists("results/logs/search_strategy_validation_report.txt"))
setwd(engine)
# Regression protects concept-aware duplicate semantics in the actual canonical function.
e <- new.env(parent = globalenv())
expressions <- parse("R/12_validate_search_strategies.R")
for (expr in expressions) if (is.call(expr) && identical(expr[[1L]], as.name("<-")) &&
    is.symbol(expr[[2L]]) && as.character(expr[[2L]]) %in% c("normalize_line", "check_duplicate_lines")) eval(expr, e)
stopifnot(e$check_duplicate_lines('term\nAND\nterm')$passed)
stopifnot(!e$check_duplicate_lines('term\nOR term')$passed)
# R/12 once failed to parse because its CENTRAL regex strings used "\s" instead
# of "\\s". Check both CENTRAL patterns as R evaluates them.
src <- paste(readLines("R/12_validate_search_strategies.R", warn = FALSE), collapse = "\n")
central_pattern <- function(prefix) {
  hit <- regmatches(src, gregexpr(paste0('"', prefix, '[^"\n]*"'), src))[[1L]]
  hit <- hit[grepl("\\", hit, fixed = TRUE)]
  stopifnot(length(hit) == 1L)
  eval(parse(text = hit))
}
free_text <- central_pattern("SEARCH_TEXT:")
stopifnot(grepl(free_text, "SEARCH_TEXT: (heart failure)", perl = TRUE),
  !grepl(free_text, "SEARCH_TEXT: NONE", perl = TRUE))
combine <- central_pattern("COMBINE:")
stopifnot(grepl(combine, "COMBINE: #1 AND #2 AND #3", perl = TRUE),
  !grepl(combine, "COMBINE: #1 OR #2", perl = TRUE))
cat("PASS: real engine smoke; 2 generated artifacts; 2 duplicate-block regression assertions\n")
# Parse actual R sources without executing external API or gated scientific stages.
files <- list.files("R", pattern = "\\.R$", recursive = TRUE, full.names = TRUE)
for (p in files) parse(p)
cat("PASS: canonical R syntax:", length(files), "files\n")
