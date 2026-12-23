# R/40 semantic AI calls (and AI manuscript drafts) use the same provider
# endpoint rule as the other AI steps: OpenAI by default, or a local
# recording/replay server given as http://127.0.0.1:<port>/v1. Free: the
# answer below is written by this test, not recorded from a model.
source("web/load.R")
source("web/tests/ai_replay_start.R")
Sys.unsetenv("SRMA_AI_REPLAY_URL")
stopifnot(identical(web_ai_responses_url(), "https://api.openai.com/v1/responses"))
for (bad in c("http://example.com/v1", "https://127.0.0.1:443/v1", "http://127.0.0.1:8080/v2")) {
  Sys.setenv(SRMA_AI_REPLAY_URL = bad)
  stopifnot(inherits(tryCatch(web_ai_responses_url(), error = identity), "error"))
}
Sys.unsetenv("SRMA_AI_REPLAY_URL")
cat("PASS: R/40 endpoint is OpenAI by default and accepts only a loopback replay server\n")

recordings <- tempfile("r40-replay-"); dir.create(recordings)
replay <- ai_replay_start(recordings)
tryCatch({
  stopifnot(startsWith(web_ai_responses_url(), "http://127.0.0.1:"))
  body <- list(model = "gpt-5.5-2026-04-23", max_output_tokens = 2000L, service_tier = "default",
    system = "Synthetic R/40 test prompt.", user = "Return JSON {\"claims\":[]}.")
  # No recording yet: the call fails and the server keeps the request.
  stopifnot(inherits(tryCatch(web_r40_ai_openai(body), error = identity), "error"),
    length(replay$unmatched()) == 1L)
  f <- replay$unmatched()[[1]]
  req <- jsonlite::fromJSON(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
    simplifyVector = FALSE)
  stopifnot(identical(req$model, body$model), isFALSE(req$store),
    identical(req$input[[1]]$role, "system"), identical(req$input[[2]]$content, body$user))
  k <- digest::digest(as.character(jsonlite::toJSON(req, auto_unbox = TRUE, digits = NA, null = "null")),
    algo = "sha256", serialize = FALSE)
  answer <- "{\"claims\":[]}"
  reply <- list(id = "resp_synthetic_r40", object = "response", status = "completed", model = body$model,
    service_tier = "default", output = list(list(type = "message", role = "assistant", status = "completed",
      content = list(list(type = "output_text", annotations = list(), text = answer)))),
    usage = list(input_tokens = 12L, output_tokens = 5L, input_tokens_details = list(cached_tokens = 0L)))
  dir.create(file.path(recordings, "responses"))
  jsonlite::write_json(list(key = k, schema = "", model = body$model, status = 200L,
      origin = "Written by r40_ai_replay.R; not a recorded model answer",
      body = as.character(jsonlite::toJSON(reply, auto_unbox = TRUE, null = "null"))),
    file.path(recordings, "responses", paste0(k, ".json")), auto_unbox = TRUE)
  unlink(file.path(recordings, "unmatched"), recursive = TRUE)
  got <- web_r40_ai_openai(body)
  stopifnot(identical(got$text, answer), identical(got$model, body$model), isTRUE(got$completed),
    identical(as.integer(got$usage$input_tokens), 12L), identical(as.integer(got$usage$output_tokens), 5L),
    identical(as.integer(got$usage$cached_input_tokens), 0L), !length(replay$unmatched()))
}, finally = replay$stop())
stopifnot(!nzchar(Sys.getenv("SRMA_AI_REPLAY_URL")))
cat("PASS: R/40 semantic request goes to the replay server and its answer, model and usage are read\n")
