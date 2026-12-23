# Writes the AI Reviewer 1 answers that the C1/C2/C3 fixture chain replays.
#
#   Rscript --vanilla web/tests/fixtures/c1_screening/author_responses.R
#
# These answers are written by this script, not recorded from a real model:
# the chain tests analysis, manuscript and QC, so its four synthetic records
# only need a valid AI Reviewer 1 answer ("Include"). The real AI screening
# path is checked with recorded answers in b2_ai_replay.R.
#
# When a screening prompt or schema changes, the chain stops with "No recorded
# AI response"; the replay server has then saved each new request under
# unmatched/. Run this script to answer them (no network, no cost), then run
# the chain again.
`%||%` <- function(x, y) if (is.null(x)) y else x
dir <- "web/tests/fixtures/c1_screening"
pending <- list.files(file.path(dir, "unmatched"), pattern = "[.]json$", full.names = TRUE)
if (!length(pending)) { cat("No unmatched requests in", dir, "\n"); quit(status = 0L) }
dir.create(file.path(dir, "responses"), showWarnings = FALSE)
sha <- function(x) digest::digest(x, algo = "sha256", serialize = FALSE)
for (f in pending) {
  text <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  req <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  # Same key as ai_replay_server.R request_key().
  k <- sha(as.character(jsonlite::toJSON(req, auto_unbox = TRUE, digits = NA, null = "null")))
  fields <- names(req$text$format$schema$properties %||% list())
  if (!all(c("screening_id", "decision", "rationale") %in% fields))
    stop("Not a title/abstract screening request: ", basename(f), ". Only screening answers are written here.")
  id <- unique(regmatches(text, gregexpr("SCR_[0-9]{6}", text))[[1]])
  stopifnot(length(id) == 1L)
  answer <- list(screening_id = id, decision = "Include", exclusion_reason_code = "",
    exclusion_reason = "", confidence = "High",
    rationale = "Synthetic test answer: the record is an explicitly synthetic eligibility fixture.")
  answer <- answer[intersect(fields, names(answer))]
  body <- list(id = paste0("resp_synthetic_", substr(k, 1L, 24L)), object = "response", status = "completed",
    model = req$model, output = list(list(type = "message", role = "assistant", status = "completed",
      content = list(list(type = "output_text", annotations = list(),
        text = as.character(jsonlite::toJSON(answer, auto_unbox = TRUE)))))),
    usage = list(input_tokens = 0L, output_tokens = 0L, total_tokens = 0L))
  jsonlite::write_json(list(key = k, schema = req$text$format$name, model = req$model,
      origin = "Written by author_responses.R; not a recorded model answer", status = 200L,
      body = as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null"))),
    file.path(dir, "responses", paste0(k, ".json")), auto_unbox = TRUE, pretty = TRUE)
  unlink(f); cat("Answered", id, "->", substr(k, 1L, 12L), "\n")
}
unlink(file.path(dir, "unmatched"), recursive = TRUE)
