# Starts web/tests/ai_replay_server.R and points the toolkit at it.
#   replay <- ai_replay_start(recordings, mode)   # mode "replay" or "record"
#   ...
#   replay$stop()
# "record" forwards unmatched requests to the real API with the key from the
# repository .env (paid), or from the file named by SRMA_AI_RECORD_ENV_FILE (a
# worktree without its own .env); the key is read by the server only, never here.
ai_replay_start <- function(recordings, mode = "replay") {
  stopifnot(mode %in% c("replay", "record"))
  port <- sample(20000:39999, 1L); ready <- tempfile("replay-ready-")
  log <- file.path(tempdir(), "replay-server.log")
  args <- c("--vanilla", normalizePath("web/tests/ai_replay_server.R"), mode, recordings, port, ready,
    if (identical(mode, "record")) normalizePath(Sys.getenv("SRMA_AI_RECORD_ENV_FILE", ".env"), mustWork = TRUE) else NULL)
  old_libs <- Sys.getenv("R_LIBS"); Sys.setenv(R_LIBS = normalizePath("web/.library"))
  system2(Sys.getenv("SRMA_RSCRIPT", file.path(R.home("bin"), "Rscript")), shQuote(args), wait = FALSE,
    stdout = log, stderr = log)
  Sys.setenv(R_LIBS = old_libs)
  for (i in 1:60) { if (file.exists(ready)) break; Sys.sleep(0.5) }
  stopifnot(file.exists(ready)); pid <- as.integer(readLines(ready))
  Sys.setenv(SRMA_AI_REPLAY_URL = paste0("http://127.0.0.1:", port, "/v1"),
    OPENAI_API_KEY = "replay-placeholder-not-a-key")
  stopped <- FALSE
  list(pid = pid, recordings = recordings,
    stop = function() {  # safe to call more than once
      if (!stopped) { tools::pskill(pid); Sys.unsetenv(c("SRMA_AI_REPLAY_URL", "OPENAI_API_KEY")); stopped <<- TRUE }
      invisible(TRUE)
    },
    unmatched = function() list.files(file.path(recordings, "unmatched"), full.names = TRUE))
}
