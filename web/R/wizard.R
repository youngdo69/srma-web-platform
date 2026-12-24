# Hash of a saved snapshot file for the manifest check. Status views open the
# same saved versions dozens of times and re-hashing every file took most of
# their time (Manuscript tab about 30 s, 2026-12-16). Like git's index, a hash
# is reused while the file's size and modification time are unchanged; any
# change re-hashes it, and the manifest comparison still runs every time.
# SRMA_WEB_REHASH_SAVED=1 re-hashes on every check.
web_saved_sha_memo <- new.env(parent = emptyenv())
web_saved_sha_state <- new.env(parent = emptyenv()); web_saved_sha_state$loaded <- list()
# The memo is also kept in the data folder, so the first view after an app
# start does not hash every saved file again (2026-12-23). Entries carry the
# same size and modification-time stamp and are reused under the same rule.
web_saved_sha_load <- function(cache_file) {
  if (is.null(cache_file) || isTRUE(web_saved_sha_state$loaded[[cache_file]])) return(invisible(FALSE))
  web_saved_sha_state$loaded[[cache_file]] <- TRUE
  saved <- if (file.exists(cache_file)) tryCatch(suppressWarnings(readRDS(cache_file)), error = function(e) NULL)
  ok <- is.list(saved) && length(saved) <= 20000L && !is.null(names(saved))
  root <- paste0(normalizePath(dirname(dirname(cache_file)), winslash = "/", mustWork = FALSE), "/")
  if (ok) for (k in Filter(function(k) startsWith(k, root), names(saved))) {
    e <- saved[[k]]
    if (is.list(e) && is.character(e$stamp) && is.character(e$sha) && length(e$sha) == 1L &&
        is.null(web_saved_sha_memo[[k]])) assign(k, e, envir = web_saved_sha_memo)
  }
  invisible(ok)
}
web_saved_sha_save <- function(cache_file) {
  if (is.null(cache_file)) return(invisible(FALSE))
  dir.create(dirname(cache_file), recursive = TRUE, showWarnings = FALSE, mode = "0700")
  tmp <- paste0(cache_file, ".tmp-", Sys.getpid())
  # Only this data folder's files go into its cache.
  root <- paste0(normalizePath(dirname(dirname(cache_file)), winslash = "/", mustWork = FALSE), "/")
  keys <- Filter(function(k) startsWith(k, root), ls(web_saved_sha_memo))
  ok <- tryCatch({ saveRDS(mget(keys, envir = web_saved_sha_memo), tmp); file.rename(tmp, cache_file) }, error = function(e) FALSE)
  if (!isTRUE(ok)) unlink(tmp)
  invisible(isTRUE(ok))
}
web_saved_sha_cache_file <- function(settings) file.path(settings$data_root, "cache", "saved-file-hashes.rds")
# Vectorised: one file.info call for all paths; a version has thousands of files
# and per-file calls dominated status views (2026-12-23).
web_saved_sha <- function(path, cache_file = NULL) {
  if (!length(path)) return(character())
  if (identical(Sys.getenv("SRMA_WEB_REHASH_SAVED"), "1")) return(vapply(path, web_sha, "", USE.NAMES = FALSE))
  web_saved_sha_load(cache_file)
  info <- file.info(path, extra_cols = FALSE)
  stamp <- paste(info$size, format(as.numeric(info$mtime), digits = 17), sep = "|")
  hit <- mget(path, envir = web_saved_sha_memo, ifnotfound = list(NULL))
  out <- character(length(path)); added <- FALSE
  for (i in seq_along(path)) {
    h <- hit[[i]]
    if (is.na(info$size[i]) || isTRUE(info$isdir[i])) { out[i] <- web_sha(path[i]); next }
    if (!is.null(h) && identical(h$stamp, stamp[i])) { out[i] <- h$sha; next }
    out[i] <- web_sha(path[i]); added <- TRUE
    if (length(web_saved_sha_memo) >= 20000L) rm(list = ls(web_saved_sha_memo), envir = web_saved_sha_memo)
    assign(path[i], list(stamp = stamp[i], sha = out[i]), envir = web_saved_sha_memo)
  }
  if (added) web_saved_sha_save(cache_file)
  out
}
# Saved files of a version, resolved inside its root. Paths that do not exist
# or resolve outside the root go through web_inside, which raises its error.
web_saved_paths <- function(root, files) {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  paths <- file.path(root, files)
  resolved <- normalizePath(paths, winslash = "/", mustWork = FALSE)
  bad <- !file.exists(resolved) | !startsWith(resolved, paste0(root, "/"))
  for (i in which(bad)) resolved[i] <- web_inside(paths[i], root)
  resolved
}
web_version_root <- function(con, settings, actor, project_id, version_id) {
  web_authorize(con, actor, project_id)
  version <- web_query(con, "SELECT * FROM project_versions WHERE id=?v AND project_id=?p", v = version_id, p = project_id)
  web_assert(nrow(version) == 1L, "This project version is not available.")
  root <- web_inside(file.path(settings$data_root, version$snapshot_locator), settings$data_root)
  manifest <- web_parse(version$manifest_json)
  saved <- web_saved_sha(web_saved_paths(root, names(manifest)), web_saved_sha_cache_file(settings))
  web_assert(identical(saved, as.character(unlist(manifest, use.names = FALSE))),
    "Saved inputs need operator review.", "SYSTEM_FAILED")
  list(root = root, manifest = manifest)
}
web_edit_configuration <- function(con, settings, actor, project_id, version_id) {
  version <- web_version_root(con, settings, actor, project_id, version_id)
  yaml::read_yaml(file.path(version$root, "config/project_config.yml"))
}
web_save_configuration <- function(con, settings, actor, workspace_id, values, project_id = NULL, version_id = NULL) {
  web_assert(nrow(web_query(con, "SELECT user_id FROM workspace_members WHERE workspace_id=?w AND user_id=?u", w = workspace_id, u = actor)) == 1L,
    "This workspace is not accessible.")
  required <- c("project.title", "project.project_id", "research_question.framework", "research_question.question",
    "research_question.population.description", "research_question.intervention.description", "research_question.comparator.description",
    "research_question.outcomes.primary", "eligibility.inclusion", "eligibility.exclusion", "eligibility.study_designs.include", "exclusion_reason")
  web_assert(is.list(values) && all(required %in% names(values)), "Complete the required review fields.")
  for (key in required) web_assert(length(values[[key]]) > 0L && all(nzchar(trimws(unlist(values[[key]])))), "Complete the required review fields.")
  web_assert(all(nchar(unlist(values)) <= 10000L) && sum(nchar(unlist(values))) <= 100000L, "Review metadata is too large.")
  web_assert(values$research_question.framework %in% c("PICO", "PICOS"), "Choose PICO or PICOS.")
  web_assert(length(values$databases) > 0L && all(unlist(values$databases) %in% c("pubmed", "embase", "central", "wos", "scopus")), "Choose at least one supported database.")
  for (key in c("search.search_start_date", "search.search_end_date")) {
    date <- values[[key]]
    web_assert(is.character(date) && length(date) == 1L && (date == "" || (!is.na(suppressWarnings(as.Date(date, "%Y-%m-%d"))) && format(as.Date(date), "%Y-%m-%d") == date)), "Use a valid search date or choose inception.")
  }
  if (nzchar(values$search.search_start_date) && nzchar(values$search.search_end_date))
    web_assert(values$search.search_start_date <= values$search.search_end_date, "The search end date must follow its start date.")
  root <- tempfile("configuration-", tmpdir = settings$data_root)
  dir.create(root, mode = "0700"); on.exit(unlink(root, recursive = TRUE), add = TRUE)
  if (!is.null(project_id)) {
    project <- web_authorize(con, actor, project_id)
    web_assert(project$workspace_id == workspace_id && project$canonical_id == values$project.project_id,
      "Keep the project identifier and workspace when editing a saved review.")
    version <- web_version_root(con, settings, actor, project_id, version_id)
    # A metadata edit starts a fresh scientific draft. Generated queries/raw exports
    # cannot silently survive a change in eligibility or research question.
    web_copy_version(con,settings,actor,project_id,version_id,root,core_only=TRUE)
  } else web_assert(!nrow(web_query(con, "SELECT id FROM projects WHERE workspace_id=?w AND canonical_id=?c", w = workspace_id, c = values$project.project_id)),
    "This project identifier already exists. Open it to create a new version.")
  result <- web_engine_call(settings, list(action = "write_configuration", project_dir = root, values = values))
  if (result$status != "COMPLETE") web_error(result$error_code, result$user_message, result$technical$diagnostic)
  saved <- web_import_project(con, settings, actor, workspace_id, root, configuration_only = TRUE, draft_gates = TRUE)
  saved
}
