web_now <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC")
web_id <- function() paste0(sample(c(letters[1:6], 0:9), 32L, replace = TRUE), collapse = "")
web_json <- function(x) jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", dataframe = "rows")
web_parse <- function(x) jsonlite::fromJSON(x, simplifyVector = FALSE)
web_error <- function(code, message, diagnostic = "") {
  stop(structure(list(message = message, call = NULL, code = code, diagnostic = diagnostic),
                 class = c("srma_web_error", "error", "condition")))
}
web_assert <- function(ok, message = "The requested action is not available.", code = "VALIDATION_FAILED") {
  if (!isTRUE(ok)) web_error(code, message)
}
web_inside <- function(path, root, exists = TRUE) {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  if (!grepl("^(/|[A-Za-z]:|\\\\)", path)) path <- file.path(getwd(), path)
  path <- normalizePath(path, winslash = "/", mustWork = exists)
  # Resolve existing ancestors as well, preventing escapes via symlinked parents.
  parent <- path
  while (!file.exists(parent) && !dir.exists(parent)) {
    next_parent <- dirname(parent)
    if (identical(next_parent, parent)) break
    parent <- next_parent
  }
  parent <- normalizePath(parent, winslash = "/", mustWork = TRUE)
  if (!isTRUE((identical(path, root) || startsWith(path, paste0(root, "/"))) &&
             (identical(parent, root) || startsWith(parent, paste0(root, "/")))))
    web_error("VALIDATION_FAILED", "A project path is outside its permitted location.",
      paste("Path:", path, "Root:", root, "Resolved parent:", parent))
  path
}
# Large files go through openssl, which gives the same SHA-256 about twice as fast.
web_sha <- function(path) {
  if (!isTRUE(file.size(path) > 1048576) || dir.exists(path) || !requireNamespace("openssl", quietly = TRUE))
    return(digest::digest(file = path, algo = "sha256"))
  con <- file(path, "rb"); on.exit(close(con))
  paste(as.character(openssl::sha256(con)), collapse = "")
}
web_settings <- function(engine_root = Sys.getenv("SRMA_ENGINE_ROOT", getwd()),
                         data_root = Sys.getenv("SRMA_WEB_DATA", tools::R_user_dir("srma-web", "data")),
                         backend = Sys.getenv("SRMA_WEB_DB", "sqlite")) {
  dir.create(data_root, recursive = TRUE, showWarnings = FALSE, mode = "0700")
  mode <- tolower(Sys.getenv("SRMA_WEB_MODE", "development"))
  list(engine_root = normalizePath(engine_root, mustWork = TRUE),
       data_root = normalizePath(data_root, mustWork = TRUE), backend = backend, mode = mode,
       sqlite_file = file.path(normalizePath(data_root), "platform.sqlite"),
       rscript = Sys.getenv("SRMA_RSCRIPT", file.path(R.home("bin"), "Rscript")),
       host = Sys.getenv("SRMA_WEB_HOST", "127.0.0.1"), port = as.integer(Sys.getenv("SRMA_WEB_PORT", "3838")),
       public_url = Sys.getenv("SRMA_PUBLIC_URL", ""),
       trusted_auth_proxy = identical(Sys.getenv("SRMA_TRUSTED_AUTH_PROXY"), "1"),
       auth_header = Sys.getenv("SRMA_AUTH_HEADER", "HTTP_X_SRMA_USER"),
       # Background scientific operations such as PubMed EFetch can
       # legitimately take several minutes. Keep the limit operator-configurable
       # while providing a 15-minute local-development default.
       timeout = {
         value <- suppressWarnings(as.integer(Sys.getenv("SRMA_WEB_JOB_TIMEOUT", "900")))
         if (length(value) != 1L || is.na(value) || value < 60L) 900L else value
       },
       max_attempts = 2L)
}
web_registry <- function() {
  names <- c("initialize_project", "prepare_prospero", "generate_search", "retrieve_pubmed", "validate_database_inputs",
    "merge_deduplicate", "prepare_screening", "finalize_screening", "register_fulltext",
    "finalize_included_studies", "extract_data", "assess_risk_of_bias", "run_meta_analysis",
    "generate_figures", "generate_tables", "generate_manuscript", "run_final_qc", "build_release_package",
    "validate_search")
  registry <- setNames(lapply(names, function(n) list(enabled = n %in% c("validate_search", "validate_database_inputs"),
     replay_safe = n %in% c("validate_search", "validate_database_inputs"),
     label = if (n == "validate_search") "Check search strategies" else "Not enabled in this release",
     progress = "Checking search strategies…")), names)
  labels <- c(initialize_project = "Prepare review configuration", prepare_prospero = "Prepare PROSPERO registration",
    generate_search = "Generate database searches", retrieve_pubmed = "Retrieve PubMed records", validate_database_inputs = "Check database inputs")
  for (name in names(labels)) {
    registry[[name]]$label <- labels[[name]]
    registry[[name]]$blocked_reason <- "This step is not set up on this computer yet. Your saved inputs are kept; ask your administrator."
  }
  configured <- nzchar(Sys.getenv("SRMA_SCIENTIFIC_RSCRIPT")) && file.exists(Sys.getenv("SRMA_SCIENTIFIC_RSCRIPT")) &&
    nzchar(Sys.getenv("SRMA_SCIENTIFIC_LIBRARY")) && dir.exists(Sys.getenv("SRMA_SCIENTIFIC_LIBRARY"))
  for(op in c("initialize_project","generate_search","retrieve_pubmed")) {
    registry[[op]]$enabled <- configured
    registry[[op]]$replay_safe <- FALSE
    registry[[op]]$progress <- paste0(registry[[op]]$label,"…")
    registry[[op]]$blocked_reason <- "This step is not set up yet (analysis software or AI service key missing). Your work is saved; ask your administrator."
  }
  registry$prepare_prospero$enabled <- configured
  registry$prepare_prospero$replay_safe <- FALSE
  registry$prepare_prospero$progress <- "Preparing the PROSPERO registration draft…"
  registry$prepare_prospero$blocked_reason <- "This step is not set up yet (analysis software missing). Your work is saved; ask your administrator."
  registry$validate_database_inputs$progress <- "Checking database inputs…"
  if(exists("web_b2_operations",mode="function"))for(op in names(web_b2_operations())) {
    label<-gsub("_"," ",op,fixed=TRUE)
    registry[[op]]<-list(enabled=TRUE,replay_safe=FALSE,label=label,progress=paste0(label,"…"))
  }
  if(exists("web_c1_operations",mode="function"))for(op in names(web_c1_operations()))registry[[op]]<-list(enabled=TRUE,replay_safe=FALSE,label="Run approved analysis and generate figures/tables",progress="Running the approved analysis…")
  if(exists("web_nma_operations",mode="function")){registry$run_network_meta_analysis<-list(enabled=TRUE,replay_safe=FALSE,label="Run the approved network meta-analysis",progress="Running the network meta-analysis… large networks can take a few minutes.");registry$build_nma_report<-list(enabled=TRUE,replay_safe=FALSE,label="Build the network meta-analysis report",progress="Writing the network meta-analysis report and checking its numbers…")}
  if(exists("web_c2_operations",mode="function"))for(op in names(web_c2_operations()))registry[[op]]<-list(enabled=TRUE,replay_safe=FALSE,label=gsub("_"," ",op),progress="Preparing author-review manuscript output…")
  registry$run_final_qc<-list(enabled=TRUE,replay_safe=TRUE,label="Final consistency check",progress="Checking the manuscript against your data and files…")
  if(exists("web_r40_operation",mode="function"))
    registry[[web_r40_operation()]]<-list(enabled=TRUE,replay_safe=FALSE,
      label="Check numbers and citations",progress="Checking numbers and citations…")
  if(exists("web_dossier_operations",mode="function"))for(op in names(web_dossier_operations()))
    registry[[op]]<-list(enabled=TRUE,replay_safe=FALSE,label="Prepare validation files",
      progress="Preparing the validation files from approved records…")
  if(exists("web_r40_full_operation",mode="function"))
    registry[[web_r40_full_operation()]]<-list(enabled=TRUE,replay_safe=TRUE,
      label="Check the manuscript",progress="Checking the manuscript against your approved data…")
  registry
}
web_result <- function(operation, project_id, job_id, status, message, engine_version,
                       code = NULL, diagnostic = NULL, artifacts = list(), started = web_now(), provenance = list()) {
  list(operation = operation, project_id = project_id, job_id = job_id, status = status,
       user_message = message, error_code = code, technical = list(diagnostic = diagnostic),
       engine_version = engine_version, artifacts = artifacts, warnings = list(),
       started_at = started, finished_at = web_now(), provenance = provenance)
}

# Operator credentials never enter requests, snapshots, published results or logs.
web_operator_secrets <- function(engine_root) {
  cfg <- yaml::read_yaml(file.path(engine_root,"config/initialization_agent.yml"))
  screening <- yaml::read_yaml(file.path(engine_root,"config/agent_screening.yml"))
  keys <- unique(c(cfg$initialization_agent$provider$api_key_env,screening$agent_screening$provider$api_key_env,"OPENAI_API_KEY","NCBI_API_KEY"))
  values <- Sys.getenv(keys,unset="")
  unname(values[nzchar(values)])
}
web_redact <- function(value,engine_root) {
  secrets <- web_operator_secrets(engine_root)
  redact <- function(x) {
    if(is.list(x))return(lapply(x,redact))
    if(is.character(x))for(secret in secrets)x<-gsub(secret,"[REDACTED]",x,fixed=TRUE)
    x
  }
  redact(value)
}
web_no_secrets <- function(value,engine_root) {
  text<-as.character(web_json(value))
  web_assert(!any(vapply(web_operator_secrets(engine_root),function(s)grepl(s,text,fixed=TRUE),logical(1))),
    "Remove private credentials from project inputs; credentials belong in the operator environment.")
  invisible(TRUE)
}
# `sha` is the SHA-256 of the file's content: content that was already searched
# for the same private keys in this process is not searched again.
web_secret_free <- new.env(parent = emptyenv())
web_no_file_secrets <- function(path,engine_root,sha=NULL) {
  secrets<-web_operator_secrets(engine_root)
  if(!length(secrets))return(invisible(TRUE))
  seen<-if(!is.null(sha))paste(sha,digest::digest(secrets,algo="sha256"))
  if(!is.null(seen)&&isTRUE(web_secret_free[[seen]]))return(invisible(TRUE))
  con<-file(path,"rb");on.exit(close(con));tail<-raw()
  repeat {
    chunk<-readBin(con,"raw",n=4194304L);if(!length(chunk))break
    bytes<-c(tail,chunk)
    # Compiled byte search: every saved version scans all its files (hundreds
    # of MB), and comparing in R took most of the time of saving a PDF.
    for(secret in secrets)
      web_assert(!length(grepRaw(charToRaw(secret),bytes,fixed=TRUE)),
        "An output contains a private credential and cannot be saved.","SYSTEM_FAILED")
    tail<-tail(bytes,max(nchar(secrets,type="bytes")))
  }
  if(!is.null(seen)) {
    if(length(web_secret_free)>=20000L)rm(list=ls(web_secret_free),envir=web_secret_free)
    assign(seen,TRUE,envir=web_secret_free)
  }
  invisible(TRUE)
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L) y else x
}
