web_database_info_memo <- new.env(parent = emptyenv())
web_database_info <- function(con, settings, actor, project_id, version_id, private = FALSE) {
  version <- web_version_root(con, settings, actor, project_id, version_id)
  sources <- web_pipeline_sources(con,project_id,version_id,"validate_database_inputs")
  # The page asks again for every saved version, and each answer copies all
  # saved files and starts the engine. Evidence decisions and full-text PDFs do
  # not enter it, so versions that differ only in those share one answer. The
  # saved files were verified against this manifest just above.
  key <- NULL
  if (!private) {
    used <- version$manifest[!grepl("^(config/generated/web_evidence[.]json$|data/raw/full_text/pdfs/)", names(version$manifest))]
    key <- digest::digest(list(settings$engine_root, settings$data_root, names(used), unlist(used, use.names = FALSE), sources), algo = "sha256")
    if (!is.null(web_database_info_memo[[key]])) return(web_database_info_memo[[key]])
  }
  # Canonical path construction may create directories; inspect a disposable copy.
  root <- tempfile("database-info-", settings$data_root); dir.create(root, mode = "0700")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  for (p in names(version$manifest)) {
    dest <- file.path(root, p); dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    web_assert(file.copy(file.path(version$root, p), dest), "Inputs could not be prepared.", "SYSTEM_FAILED")
  }
  for(j in sources)
    web_overlay_job(con,settings,actor,project_id,version_id,j,root)
  result <- web_engine_call(settings, list(action = "database_context", project_dir = root))
  if (result$status != "COMPLETE") web_error(result$error_code, result$user_message, result$technical$diagnostic)
  if (!private) result$databases <- lapply(result$databases, function(x) {x$target <- NULL; x})
  if (!is.null(key)) {
    if (length(web_database_info_memo) >= 50L) rm(list = ls(web_database_info_memo), envir = web_database_info_memo)
    assign(key, result$databases, envir = web_database_info_memo)
  }
  result$databases
}
# Number of RIS records (end-of-record tags) in a file.
web_ris_record_count <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  sum(grepl("^ER  -", sub("^\ufeff", "", lines)))
}
# Combine RIS exports that a database split into parts (for example Web of
# Science exports at most 1,000 records at a time) into one file: each part's
# bytes are kept; only a byte-order mark at the start of a later part is
# dropped, and a part that does not end with a line break gets one.
web_combine_ris <- function(paths, target) {
  bom <- as.raw(c(0xef, 0xbb, 0xbf))
  out <- file(target, "wb"); on.exit(close(out), add = TRUE)
  for (i in seq_along(paths)) {
    bytes <- readBin(paths[[i]], "raw", n = file.info(paths[[i]])$size)
    if (i > 1L && length(bytes) >= 3L && identical(bytes[1:3], bom)) bytes <- bytes[-(1:3)]
    if (length(bytes) && bytes[[length(bytes)]] != as.raw(0x0a)) {
      crlf <- any(bytes == as.raw(0x0d))
      bytes <- c(bytes, if (crlf) as.raw(c(0x0d, 0x0a)) else as.raw(0x0a))
    }
    writeBin(bytes, out)
  }
  invisible(target)
}
web_upload_database <- function(con, settings, actor, project_id, version_id, database,
                                 upload, upload_root, max_bytes = 20 * 1024^2, max_files = 20L) {
  project <- web_authorize(con, actor, project_id)
  web_assert(is.data.frame(upload) && nrow(upload) >= 1L && all(c("name", "datapath", "size") %in% names(upload)), "Choose the database export file.")
  web_assert(nrow(upload) <= max_files, paste0("Choose at most ", max_files, " files for one database."))
  sources <- character(); sizes <- numeric(); names_ <- character()
  for (i in seq_len(nrow(upload))) {
    name <- upload$name[[i]]
    web_assert(is.character(name) && nchar(name) <= 200L && grepl("^[A-Za-z0-9][A-Za-z0-9_. ()-]*$", name) && !grepl("..", name, fixed = TRUE), "Use a simple export filename without folders.")
    source <- web_inside(upload$datapath[[i]], upload_root)
    web_assert(!dir.exists(source) && !nzchar(Sys.readlink(upload$datapath[[i]])), "This upload is not available.")
    size <- file.info(source)$size
    web_assert(is.finite(size) && size > 0L && size <= max_bytes && isTRUE(as.numeric(upload$size[[i]]) == size), "Each export file must be nonempty and no larger than 20 MB.")
    sources <- c(sources, source); sizes <- c(sizes, size); names_ <- c(names_, name)
  }
  info <- web_database_info(con, settings, actor, project_id, version_id, private = TRUE)
  spec <- Filter(function(x) identical(x$database, database), info)
  web_assert(length(spec) == 1L && spec[[1]]$mode == "guided_manual", "Choose an enabled database that requires manual export.")
  spec <- spec[[1]]
  web_assert(all(tolower(tools::file_ext(names_)) %in% unlist(spec$extensions)), paste0("Upload the required ", spec$format, " export."))
  hashes <- vapply(sources, web_sha, character(1), USE.NAMES = FALSE)
  multi <- length(sources) > 1L
  if (multi) {
    web_assert(identical(toupper(spec$format), "RIS"), paste0("Upload one ", spec$format, " export for this database."))
    web_assert(!anyDuplicated(hashes), "The same file was chosen more than once. Choose each part once.")
  }
  records <- if (identical(toupper(spec$format), "RIS")) vapply(sources, web_ris_record_count, numeric(1), USE.NAMES = FALSE) else rep(NA_real_, length(sources))
  if (multi) web_assert(all(records > 0), "One of the chosen files has no RIS records. Choose only the database's RIS export files.")
  version <- web_version_root(con, settings, actor, project_id, version_id)
  root <- tempfile("upload-version-", settings$data_root); dir.create(root, mode = "0700")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  for (p in names(version$manifest)) {
    dest <- file.path(root, p); dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    web_assert(file.copy(file.path(version$root, p), dest), "Inputs could not be prepared.", "SYSTEM_FAILED")
  }
  pipeline <- web_pipeline_sources(con,project_id,version_id,"validate_database_inputs")
  for(j in pipeline) web_overlay_job(con,settings,actor,project_id,version_id,j,root)
  if(length(pipeline)) {
    dir.create(file.path(root,"config/generated"),recursive=TRUE,showWarnings=FALSE)
    yaml::write_yaml(list(source_version=version_id,source_jobs=as.list(pipeline),
      reason="Explicit export upload into the selected immutable input version; approvals are not inherited."),
      file.path(root,"config/generated/web_import_provenance.yml"))
  }
  target <- web_inside(file.path(root, spec$target), root, exists = FALSE)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  if (multi) {
    web_combine_ris(sources, target)
    web_assert(identical(vapply(sources, web_sha, character(1), USE.NAMES = FALSE), hashes), "The export changed during upload. Upload it again.")
    web_assert(web_ris_record_count(target) == sum(records), "The export files could not be combined. Upload them again.", "SYSTEM_FAILED")
    hash <- web_sha(target)
  } else {
    hash <- hashes[[1]]
    web_assert(file.copy(sources[[1]], target, overwrite = TRUE) && identical(web_sha(target), hash), "The export changed during upload. Upload it again.")
  }
  saved <- web_import_project(con, settings, actor, project$workspace_id, root, configuration_only = TRUE, draft_gates = TRUE)
  web_audit(con, project, "DATABASE_EXPORT_UPLOADED", saved$version_id, actor,
    list(database = database, sha256 = hash, size = file.info(target)$size, source_version = version_id,
      files = lapply(seq_along(sources), function(i) list(name = names_[[i]], sha256 = hashes[[i]], size = sizes[[i]],
        records = if (is.na(records[[i]])) NULL else records[[i]])),
      validation = "PENDING_CANONICAL_PREFLIGHT"))
  saved$files <- length(sources)
  saved$records <- if (all(!is.na(records))) sum(records) else NULL
  saved
}
# The manual database exports saved in a version: for each manual database,
# whether its export is present and, from the upload record, the file names,
# size and record count. Uploads add one version each, so the record is found
# by following each upload's source version back from the selected version.
web_ris_count_cache <- new.env(parent = emptyenv())
web_has_text1 <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
web_database_uploads <- function(con, settings, actor, project_id, version_id) {
  info <- web_database_info(con, settings, actor, project_id, version_id, private = TRUE)
  manual <- Filter(function(x) identical(x$mode, "guided_manual"), info)
  empty <- data.frame(database = character(), label = character(), saved = logical(), files = character(),
    size = numeric(), records = numeric(), saved_at = character(), stringsAsFactors = FALSE)
  if (!length(manual)) return(empty)
  version <- web_version_root(con, settings, actor, project_id, version_id)
  found <- list(); v <- version_id; seen <- character()
  while (length(found) < length(manual) && web_has_text1(v) && !v %in% seen && length(seen) < 200L) {
    seen <- c(seen, v)
    ev <- web_query(con, paste0("SELECT detail_json,created_at FROM audit_events WHERE project_id=?p ",
      "AND event_type='DATABASE_EXPORT_UPLOADED' AND object_id=?v ORDER BY created_at DESC LIMIT 1"), p = project_id, v = v)
    if (!nrow(ev)) break
    d <- tryCatch(web_parse(ev$detail_json[[1]]), error = function(e) NULL)
    if (!is.list(d)) break
    db <- as.character(d$database %||% "")
    if (nzchar(db) && is.null(found[[db]])) found[[db]] <- list(detail = d, at = ev$created_at[[1]])
    v <- as.character(d$source_version %||% "")
  }
  rows <- lapply(manual, function(db) {
    present <- isTRUE(db$input_present)
    rec <- found[[db$database]]
    path <- file.path(version$root, db$target)
    sha <- version$manifest[[db$target]]
    if (present && !is.null(rec) && !identical(as.character(rec$detail$sha256 %||% ""), as.character(sha %||% ""))) rec <- NULL
    files <- if (!is.null(rec) && length(rec$detail$files)) {
      paste(vapply(rec$detail$files, function(f) as.character(f$name %||% ""), character(1)), collapse = ", ")
    } else ""
    records <- NA_real_
    if (present && identical(toupper(db$format), "RIS") && web_has_text1(sha)) {
      key <- as.character(sha)
      if (is.null(web_ris_count_cache[[key]])) web_ris_count_cache[[key]] <- web_ris_record_count(path)
      records <- web_ris_count_cache[[key]]
    }
    data.frame(database = db$database, label = db$label, saved = present, files = files,
      size = if (present) file.info(path)$size else NA_real_, records = records,
      saved_at = if (!is.null(rec)) as.character(rec$at) else "", stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
# Compatibility boundary pinned to Shiny 1.8.0, with a real upload-context test.
# Place server-created upload files in a session-owned root before accepting any input.
web_bind_upload_root <- function(session, settings) {
  root <- tempfile("session-upload-", settings$data_root); dir.create(root, mode = "0700")
  private <- session$.__enclos_env__$private
  web_assert(is.environment(private) && exists("fileUploadContext", envir = private, inherits = FALSE),
    "Uploads are unavailable in this session.", "SYSTEM_FAILED")
  private$fileUploadContext <- shiny:::FileUploadContext$new(dir = root)
  session$onSessionEnded(function() unlink(root, recursive = TRUE))
  root
}
web_download_strategy <- function(con, settings, actor, project_id, version_id, database, destination) {
  info <- web_database_info(con, settings, actor, project_id, version_id)
  selected <- Filter(function(x) identical(x$database, database), info)
  web_assert(length(selected) == 1L && nzchar(selected[[1]]$strategy), "No canonical search strategy is saved for this database yet.")
  writeLines(selected[[1]]$strategy, destination, useBytes = TRUE)
  invisible(destination)
}
web_database_status <- function(con, settings, actor, project_id, version_id) {
  web_authorize(con, actor, project_id)
  web_assert(nrow(web_query(con,"SELECT id FROM project_versions WHERE id=?v AND project_id=?p",v=version_id,p=project_id))==1L,
    "This project version is not available.")
  job <- web_query(con, "SELECT id,state,message FROM jobs WHERE project_id=?p AND version_id=?v AND operation='validate_database_inputs' ORDER BY created_at DESC LIMIT 1", p = project_id, v = version_id)
  if (!nrow(job)) return(data.frame(Status = "This version has not been checked yet. Click Check database inputs."))
  if (!job$state %in% c("COMPLETE", "USER_ACTION_REQUIRED")) return(data.frame(Status = job$message))
  artifacts <- web_query(con, "SELECT * FROM artifacts WHERE project_id=?p AND version_id=?v AND job_id=?j AND artifact_type='database_preflight' AND status='AVAILABLE'", p = project_id, v = version_id, j = job$id)
  csv <- artifacts[grepl("\\.csv$", artifacts$logical_name), , drop = FALSE]
  if (nrow(csv) != 1L) return(data.frame(Status = job$message))
  path <- web_store(settings)$get(csv$storage_locator, csv$checksum)
  report <- readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE)
  web_assert(all(c("database", "status", "record_count") %in% names(report)), "The preflight report needs operator review.", "SYSTEM_FAILED")
  meanings <- c(READY = "Input passed canonical checks", MISSING_USER_EXPORT = "Search, export and upload this database",
    MISSING_AUTOMATED_OUTPUT = "Automatic retrieval is still required", INVALID_DATABASE_INPUT = "Correct the export and upload a new version")
  message <- unname(meanings[report$status]); message[is.na(message)] <- "Review the canonical preflight report before continuing"
  data.frame(Database = report$database, Validation = report$status, Records = report$record_count, Next = message)
}
