# PDF result discovery: every result kind offered to the AI in the response
# schema must also pass the row validation. A kind missing from the validation
# list (as "proportion" once was) fails the whole step for single-group reviews.
src <- paste(readLines("web/adapter/pdf_results.R", warn = FALSE), collapse = "\n")
env <- new.env()
sys.source("web/adapter/pdf_results.R", envir = env)
kinds <- env$web_pdf_result_kinds()
stopifnot(is.character(kinds), "proportion" %in% kinds, "binary" %in% kinds,
          !anyDuplicated(kinds))
# Schema enum and validation both use the shared list; no second literal list.
stopifnot(grepl("enum=web_pdf_result_kinds()", src, fixed = TRUE),
          grepl("row$result_kind %in% web_pdf_result_kinds()", src, fixed = TRUE),
          !grepl('c("binary","continuous","time_to_event"', src, fixed = TRUE))
cat("pdf_result_kinds: PASS\n")
