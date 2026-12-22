# Local stand-in for the OpenAI API, for tests and the live AI check.
#
#   Rscript --vanilla web/tests/ai_replay_server.R <mode> <recordings-dir> <port> <ready-file> [<env-file>]
#
# mode "replay": answer only from saved recordings (no network, no cost); a
#   request without a recording gets an error and is saved under unmatched/.
# mode "record": answer from a saved recording when there is one, otherwise
#   forward the request to the real API with the key from <env-file>
#   (OPENAI_API_KEY line only; never printed or saved) and save the answer.
#
# The toolkit reaches this server through SRMA_AI_REPLAY_URL
# (R/utils/ai_endpoint_utils.R), which accepts only 127.0.0.1.
# Uploaded files get an ID derived from their content, so requests that name
# a file are the same in every run.
args <- commandArgs(TRUE)
stopifnot(length(args) >= 4L, args[[1]] %in% c("replay", "record"))
mode <- args[[1]]; dir <- args[[2]]; port <- as.integer(args[[3]]); ready <- args[[4]]
dir.create(file.path(dir, "responses"), recursive = TRUE, showWarnings = FALSE)
real_base <- "https://api.openai.com/v1"
key <- ""
if (identical(mode, "record")) {
  stopifnot(length(args) >= 5L, file.exists(args[[5]]))
  line <- grep("^\\s*OPENAI_API_KEY\\s*=", readLines(args[[5]], warn = FALSE), value = TRUE)
  stopifnot(length(line) == 1L)
  key <- gsub("^['\"]|['\"]$", "", trimws(sub("^[^=]*=", "", line)))
  rm(line)
}
real_ids <- new.env()  # content-derived ID -> real provider file ID (record mode)

sha <- function(x) digest::digest(x, algo = "sha256", serialize = FALSE)
reply <- function(status, body) list(status = as.integer(status),
  headers = list(`Content-Type` = "application/json"), body = body)
fail <- function(status, message) reply(status,
  as.character(jsonlite::toJSON(list(error = list(message = message, type = "replay_error")), auto_unbox = TRUE)))
# The request as the toolkit built it, independent of key order and spacing.
request_key <- function(text) {
  parsed <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  sha(as.character(jsonlite::toJSON(parsed, auto_unbox = TRUE, digits = NA, null = "null")))
}
with_real_ids <- function(text) {
  for (fake in ls(real_ids)) text <- gsub(fake, get(fake, real_ids), text, fixed = TRUE)
  text
}
forward <- function(method, path, body = NULL, content_type = NULL) {
  h <- curl::new_handle()
  headers <- list(Authorization = paste("Bearer", key))
  if (!is.null(content_type)) headers$`Content-Type` <- content_type
  do.call(curl::handle_setheaders, c(list(h), headers))
  curl::handle_setopt(h, customrequest = method, timeout = 600L, connecttimeout = 30L)
  if (!is.null(body)) curl::handle_setopt(h, postfields = body)
  r <- curl::curl_fetch_memory(paste0(real_base, path), handle = h)
  list(status = r$status_code, body = rawToChar(r$content))
}
summary_of <- function(text) {
  p <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) list())
  list(model = p$model %||% "", schema = p$text$format$name %||% "")
}
`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x

handle <- function(req) {
  method <- req$REQUEST_METHOD; path <- sub("^/v1", "", req$PATH_INFO)
  body <- req$rook.input$read()
  if (identical(method, "POST") && identical(path, "/files")) {
    type <- req$HTTP_CONTENT_TYPE %||% ""
    boundary <- sub(".*boundary=\"?([^\";]+)\"?.*", "\\1", type)
    stable <- gsub(boundary, "", rawToChar(body[body != as.raw(0)]), fixed = TRUE, useBytes = TRUE)
    id <- paste0("file-replay", substr(sha(stable), 1L, 24L))
    if (identical(mode, "record") && !exists(id, real_ids, inherits = FALSE)) {
      r <- forward("POST", "/files", body, type)
      if (r$status < 200L || r$status >= 300L) return(reply(r$status, r$body))
      assign(id, jsonlite::fromJSON(r$body)$id, real_ids)
    }
    return(reply(200L, as.character(jsonlite::toJSON(list(id = id, object = "file",
      purpose = "user_data", status = "processed"), auto_unbox = TRUE))))
  }
  if (identical(method, "DELETE") && startsWith(path, "/files/")) {
    id <- sub("^/files/", "", path)
    if (identical(mode, "record") && exists(id, real_ids, inherits = FALSE)) {
      try(forward("DELETE", paste0("/files/", get(id, real_ids))), silent = TRUE)
      rm(list = id, envir = real_ids)
    }
    return(reply(200L, as.character(jsonlite::toJSON(list(id = id, object = "file", deleted = TRUE), auto_unbox = TRUE))))
  }
  if (identical(method, "POST") && identical(path, "/responses")) {
    text <- rawToChar(body)
    k <- tryCatch(request_key(text), error = function(e) "")
    if (!nzchar(k)) return(fail(400L, "The request body is not JSON."))
    saved <- file.path(dir, "responses", paste0(k, ".json"))
    if (file.exists(saved)) {
      rec <- jsonlite::read_json(saved, simplifyVector = FALSE)
      return(reply(rec$status, rec$body))
    }
    if (identical(mode, "replay")) {
      dir.create(file.path(dir, "unmatched"), showWarnings = FALSE)
      writeLines(text, file.path(dir, "unmatched", paste0(k, ".json")), useBytes = TRUE)
      s <- summary_of(text)
      return(fail(500L, paste0("No recorded AI response for this request (", s$schema, ", key ", substr(k, 1L, 12L),
        "). Re-record with the live AI check.")))
    }
    r <- forward("POST", "/responses", with_real_ids(text), "application/json")
    s <- summary_of(text)
    if (r$status >= 200L && r$status < 300L)
      jsonlite::write_json(list(key = k, schema = s$schema, model = s$model, status = r$status, body = r$body),
        saved, auto_unbox = TRUE, pretty = TRUE)
    return(reply(r$status, r$body))
  }
  fail(404L, paste("Unsupported replay endpoint:", method, req$PATH_INFO))
}

server <- httpuv::startServer("127.0.0.1", port, list(call = function(req)
  tryCatch(handle(req), error = function(e) fail(500L, paste("Replay server error:", conditionMessage(e))))))
writeLines(as.character(Sys.getpid()), ready)
repeat httpuv::service(100)
