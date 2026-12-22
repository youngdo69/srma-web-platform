# Base URL of the AI provider for every call. Tests and the live AI check set
# SRMA_AI_REPLAY_URL to a local recording/replay server; only a loopback
# address is accepted, so the provider key cannot be sent elsewhere.
srma_ai_base_url <- function(configured = "https://api.openai.com/v1") {
  replay <- Sys.getenv("SRMA_AI_REPLAY_URL", "")
  if (!nzchar(replay)) {
    configured <- as.character(configured)
    if (length(configured) != 1L || is.na(configured) || !nzchar(configured))
      configured <- "https://api.openai.com/v1"
    return(sub("/+$", "", configured))
  }
  if (!grepl("^http://127[.]0[.]0[.]1:[0-9]{2,5}/v1$", replay))
    stop("SRMA_AI_REPLAY_URL must be http://127.0.0.1:<port>/v1.", call. = FALSE)
  replay
}
