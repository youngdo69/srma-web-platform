web_engine_call <- function(settings, request, diagnostic_dir = tempfile("engine-call-")) {
  dir.create(diagnostic_dir, recursive = TRUE, showWarnings = FALSE, mode = "0700")
  request$engine_root <- settings$engine_root
  if (!is.null(settings$engine_library)) request$engine_library <- settings$engine_library
  input <- file.path(diagnostic_dir, "request.json")
  output <- file.path(diagnostic_dir, "result.json")
  web_no_secrets(request, settings$engine_root)
  jsonlite::write_json(request, input, auto_unbox = TRUE, null = "null")
  previous_libs <- Sys.getenv("R_LIBS", unset = NA_character_)
  Sys.setenv(R_LIBS = if (!is.null(settings$engine_library)) settings$engine_library else paste(.libPaths(), collapse = .Platform$path.sep))
  on.exit(if (is.na(previous_libs)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = previous_libs), add = TRUE)
  run <- tryCatch(suppressWarnings(system2(settings$rscript,
     shQuote(c("--vanilla", file.path(settings$engine_root, "web/adapter", if (identical(request$action, "runtime_probe")) "runtime_probe.R" else "engine_entry.R"), input, output)),
     stdout = nullfile(), stderr = nullfile(),
     timeout = settings$timeout)), error = identity)
  if (inherits(run, "error") || !file.exists(output)) {
    return(web_result(request$action, request$project_id, request$job_id, "FAILED",
      "Processing could not finish. Try again; if it happens again, ask your administrator.", request$engine_version,
      "SYSTEM_FAILED", if (inherits(run, "error")) conditionMessage(run) else paste("Subprocess exit", run)))
  }
  result <- jsonlite::read_json(output, simplifyVector = FALSE)
  # Web-only overlay is a separate execution provenance dimension; it does
  # NOT change the original scientific engine ID or Human reviewer verdicts.
  overlay_path <- file.path(settings$engine_root, "web/docs/approved-web-overlay.json")
  if (is.list(result) && identical(as.character(settings$mode), "development") &&
      file.exists(overlay_path)) {
    if (!is.list(result$provenance)) result$provenance <- list()
    result$provenance$web_overlay_sha256 <- web_sha(overlay_path)
    result$provenance$web_overlay_release <- "RC28.19_PDF_DISCOVERY_SIMPLE_UI"
  }
  result
}
web_engine_inspect <- function(settings, root, configuration_only = FALSE) {
  result <- web_engine_call(settings, list(action = if (configuration_only) "inspect_configuration" else "inspect", project_dir = root))
  if (result$status != "COMPLETE") web_error(result$error_code, result$user_message, result$technical$diagnostic)
  result
}
# An evidence edit saves the same review plan again, so the engine has already
# read and accepted that plan. Its answer (identity, title, which files belong to
# a version) is reused only while every file under config/ outside
# config/generated/ is byte-identical; a changed plan goes back to the engine.
# The caller hashes the saved files itself. NULL when there is no answer to reuse.
web_inspect_memo <- new.env(parent = emptyenv())
web_inspect_files <- function(root, lead) {
  files <- list.files(root, recursive = TRUE)
  files <- files[!grepl("^(R/|prompts/)|(^|/)(initialization_agent|human_decision_policy)\\.yml$", files)]
  unique(c(lead, files))
}
web_inspect_key <- function(settings, root) {
  files <- list.files(root, recursive = TRUE)
  files <- files[startsWith(files, "config/") & !startsWith(files, "config/generated/")]
  # The engine never saves these two with a version.
  files <- files[!grepl("(^|/)(initialization_agent|human_decision_policy)\\.yml$", files)]
  paste(c(settings$engine_root, files, vapply(file.path(root, files), web_sha, "")), collapse = "|")
}
web_inspect_remember <- function(key, root, info) {
  inputs <- as.character(unlist(info$inputs, use.names = FALSE)); lead <- utils::head(inputs, 2L)
  # Remember only if the file list worked out here is exactly the engine's.
  if (identical(web_inspect_files(root, lead), inputs)) {
    if (length(web_inspect_memo) >= 50L) rm(list = ls(web_inspect_memo), envir = web_inspect_memo)
    assign(digest::digest(key), list(project_id = info$project_id, title = info$title, lead = lead), envir = web_inspect_memo)
  }
  invisible(NULL)
}
web_inspect_recall <- function(key, root) {
  known <- web_inspect_memo[[digest::digest(key)]]
  if (is.null(known) || !all(file.exists(file.path(root, known$lead)))) return(NULL)
  list(project_id = known$project_id, title = known$title, inputs = as.list(web_inspect_files(root, known$lead)), manifest = NULL)
}
# Semantic operation contract; callers cannot select scripts, paths or shell commands.
srma_run <- function(settings, project_id, operation, payload, job_id, project_dir, engine_version, diagnostic_dir, version_id = NULL) {
  reg <- web_registry()[[operation]]
  if (is.null(reg) || !isTRUE(reg$enabled) || length(payload))
    return(web_result(operation, project_id, job_id, "FAILED", "This operation is not enabled in this release.", engine_version, "VALIDATION_FAILED"))
  if(exists("web_r40_operation",mode="function") && identical(operation,web_r40_operation()))
    return(web_r40_worker_execute(settings,project_id,version_id,job_id,project_dir,engine_version))
  if(exists("web_dossier_operations",mode="function") && operation %in% names(web_dossier_operations()))
    return(web_dossier_worker_execute(settings,project_id,version_id,job_id,project_dir,engine_version))
  if(exists("web_r40_full_operation",mode="function") && identical(operation,web_r40_full_operation()))
    return(web_r40_full_worker_execute(settings,project_id,version_id,job_id,project_dir,engine_version))
  if (operation %in% c("validate_database_inputs","prepare_prospero",web_pipeline_operations())) {
    if(operation %in% web_pipeline_operations() && !web_provider_ready(settings))
      return(web_result(operation,project_id,job_id,"USER_ACTION_REQUIRED",
        "Ask the operator to configure the provider credential. Saved work is retained.",engine_version,"USER_ACTION_REQUIRED"))
    scientific <- tryCatch(web_science_settings(settings), error = identity)
    if (inherits(scientific, "error")) return(web_result(operation, project_id, job_id, "FAILED",
      "The scientific processing environment needs maintenance. Ask your administrator.", engine_version, "DEPENDENCY_FAILED"))
    settings <- scientific
  }
  if(operation %in% names(web_b2_operations())) {
    if(operation %in% names(web_b2_ai_operations())) {
      # Load operator-controlled .env using the same provider path as the rest
      # of the Web application before checking the B2 AI credential.
      web_provider_ready(settings)
      if(!nzchar(Sys.getenv(web_b2_credential_name(settings$engine_root,operation),"")))
        return(web_result(operation,project_id,job_id,"USER_ACTION_REQUIRED","AI assistance requires operator credentials; use manual Human review.",engine_version,"USER_ACTION_REQUIRED"))
    }
    settings<-web_science_settings(settings)
    # Title/abstract AI screening is intentionally long-running.  The canonical
    # R/19 process checkpoints frequently and may legitimately run for hours on
    # large reviews, so it must not inherit the ordinary short Web job timeout.
    if(identical(operation,"recommend_screening")) {
      ai_timeout<-suppressWarnings(as.integer(Sys.getenv("SRMA_WEB_AI_SCREENING_TIMEOUT","43200")))
      if(is.na(ai_timeout)||ai_timeout<3600L)ai_timeout<-43200L
      settings$timeout<-max(as.integer(settings$timeout),ai_timeout)
    }
    if(identical(operation,"recommend_study_design")) {
      # Up to 23 separately checkpointed AI batches for a 182-record Include set.
      ai_timeout<-suppressWarnings(as.integer(Sys.getenv("SRMA_WEB_AI_DESIGN_TIMEOUT","7200")))
      if(is.na(ai_timeout)||ai_timeout<3600L)ai_timeout<-7200L
      settings$timeout<-max(as.integer(settings$timeout),ai_timeout)
    }
  }
  if(operation %in% c(names(web_c1_operations()),if(exists("web_nma_operations",mode="function"))names(web_nma_operations()),names(web_c2_operations()),"run_final_qc"))
    settings<-web_science_settings(settings)
  web_engine_call(settings, list(action = operation, project_id = project_id, job_id = job_id,
    project_dir = project_dir, engine_version = engine_version, version_id=version_id), diagnostic_dir)
}

web_science_settings <- function(settings, verify = TRUE) {
  script <- Sys.getenv("SRMA_SCIENTIFIC_RSCRIPT", "")
  library <- Sys.getenv("SRMA_SCIENTIFIC_LIBRARY", "")
  web_assert(nzchar(script) && file.exists(script) && nzchar(library) && dir.exists(library),
    "The scientific processing environment needs maintenance. Ask your administrator.", "DEPENDENCY_FAILED")

  scientific <- settings
  scientific$rscript <- script
  scientific$engine_library <- normalizePath(library)

  # Local-development UAT seam only.
  #
  # The release/production path remains strict: runtime_probe must match the
  # canonical lock exactly.  For local development, an operator may explicitly
  # permit the already-installed scientific runtime to execute canonical code
  # even when runtime_probe reports DEPENDENCY_FAILED (for example, an R-version
  # mismatch against renv.lock).  The probe must still launch successfully;
  # SYSTEM_FAILED and other failures remain blocked.
  #
  # This seam does NOT constitute canonical-runtime acceptance.  Child-process
  # provenance continues to record the actual R version used, and release gates
  # remain independent.
  dev_runtime_seam <- identical(tolower(as.character(settings$mode)), "development") &&
    identical(Sys.getenv("SRMA_DEV_ALLOW_UNVERIFIED_SCIENTIFIC_RUNTIME", ""), "1")

  if (isTRUE(verify)) {
    probe <- web_engine_call(scientific, list(action = "runtime_probe"))
    exact_runtime <- identical(probe$status, "COMPLETE")
    allowed_dev_mismatch <- isTRUE(dev_runtime_seam) &&
      identical(probe$status, "FAILED") &&
      identical(probe$error_code, "DEPENDENCY_FAILED")

    if (!isTRUE(exact_runtime) && !isTRUE(allowed_dev_mismatch)) {
      diagnostic <- paste(
        "runtime_probe status:", as.character(probe$status %||% "UNKNOWN"),
        "error_code:", as.character(probe$error_code %||% ""),
        "R:", as.character(probe$R %||% "")
      )
      web_error(
        "DEPENDENCY_FAILED",
        "The scientific processing environment needs maintenance. Ask your administrator.",
        diagnostic
      )
    }

    scientific$runtime_acceptance <- if (isTRUE(exact_runtime)) {
      "EXACT_CANONICAL_RUNTIME"
    } else {
      "DEVELOPMENT_UNVERIFIED_RUNTIME"
    }
  }

  scientific
}
