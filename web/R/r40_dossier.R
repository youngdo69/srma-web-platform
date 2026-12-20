# R/40 validation files built from approved Web records.
#
# The pinned R/40 checks read a native R/38 evidence package and an R/39
# manuscript archive. Web reviews create neither, so two Worker jobs build them:
#   build_r38_dossier  stages the approved Protocol, Evidence, analyses, RoB,
#                      certainty, narrative results and PRISMA, then runs the
#                      unchanged canonical R/38 in the scientific runtime;
#   build_r39_dossier  converts the exact Web manuscript archive (Markdown,
#                      citation map, verified reference library) into R/39 form.
# Both outputs stay UNREVIEWED until a Human approves them (web_dossier_approve);
# qc_r40_inputs.R accepts only approved files bound to the exact inputs.
web_dossier_operations <- function() c(build_r38_dossier = "r38", build_r39_dossier = "r39")
web_dossier_labels <- function() c(r38 = "Evidence package", r39 = "Manuscript archive")

# Approved gate ids are the approval records of staged sources.
web_dossier_gate <- function(con, pid, operation, max_version = NULL) {
  rows <- web_query(con, paste0("SELECT g.id,v.version FROM gates g JOIN project_versions v ON v.id=g.version_id ",
    "WHERE g.project_id=?p AND g.required_operation=?o AND g.status='APPROVED' ORDER BY v.version DESC,g.decided_at DESC"),
    p = pid, o = operation)
  if (!is.null(max_version)) rows <- rows[rows$version <= max_version, , drop = FALSE]
  web_assert(nrow(rows) > 0L, paste("Approve the", gsub("_", " ", operation), "step first."), "USER_ACTION_REQUIRED")
  rows$id[[1L]]
}

web_dossier_manifest <- function(con, pid, vid) {
  v <- web_query(con, "SELECT manifest_json,version FROM project_versions WHERE id=?v AND project_id=?p", v = vid, p = pid)
  web_assert(nrow(v) == 1L, "A source version is unavailable.", "STALE_UPSTREAM_VERSION")
  list(files = web_parse(v$manifest_json), number = v$version)
}

# The manuscript archive that R/38 and R/39 read: the dossier origin of a derived
# manuscript (revision or figure refresh), otherwise the manuscript's own archive.
web_dossier_docx <- function(con, settings, actor, pid, x) {
  lineage <- if (web_manuscript_derived(x)) tryCatch(web_manuscript_lineage(con, settings, actor, pid, x), error = function(e) NULL)
  if (is.list(lineage)) lineage$dossier_docx else x$docx
}

# The producer code is part of a dossier's identity: after a producer change
# the earlier dossier is no longer current and can be prepared again.
web_dossier_producer_sha <- function(settings) web_sha(file.path(settings$engine_root, "web/R/r40_dossier.R"))
# R/38 also reads the manuscript archive (PRISMA audit, frozen publication
# tables), so that archive is part of its identity too.
web_dossier_r38_key <- function(settings, prior, docx) paste0("r38-", substr(web_c2_hash(list(prior = prior,
  docx = docx$job_id, sha = docx$docx_sha256, script = web_sha(file.path(settings$engine_root, "R/38_prepare_manuscript_evidence_package.R")),
  producer = web_dossier_producer_sha(settings))), 1L, 40L))
web_dossier_r39_key <- function(settings, r38, docx) paste0("r39-", substr(web_c2_hash(list(r38 = r38, docx = docx$job_id,
  sha = docx$docx_sha256, producer = web_dossier_producer_sha(settings))), 1L, 40L))

# Inputs shared by the producer and the R/40 contract (web_r40_r38_prior_inputs).
web_dossier_r38_prior <- function(con, pid, x) {
  ev <- web_dossier_manifest(con, pid, x$evidence_version)
  pv <- web_dossier_manifest(con, pid, x$source$project_version)
  web_r40_r38_prior_inputs(x, ev$files[["config/generated/web_evidence.json"]], pv$files[["config/project_config.yml"]])
}

web_dossier_latest <- function(con, pid, kind) {
  op <- names(web_dossier_operations())[web_dossier_operations() == kind]
  web_query(con, paste0("SELECT id,version_id,state,message,idempotency_key,result_json,created_at FROM jobs ",
    "WHERE project_id=?p AND operation=?o ORDER BY created_at DESC LIMIT 1"), p = pid, o = op)
}

web_dossier_artifacts <- function(con, pid, job_id)
  web_query(con, "SELECT id,logical_name,checksum,approval_state,version_id FROM artifacts WHERE project_id=?p AND job_id=?j AND status='AVAILABLE'",
    p = pid, j = job_id)

# The approved R/38 job whose provenance matches the current inputs.
web_dossier_r38_current <- function(con, settings, pid, prior, docx) {
  jobs <- web_query(con, paste0("SELECT id,version_id,result_json FROM jobs WHERE project_id=?p AND operation='build_r38_dossier' ",
    "AND state='COMPLETE' ORDER BY created_at DESC"), p = pid)
  for (i in seq_len(nrow(jobs))) {
    prov <- web_parse(jobs$result_json[[i]])$provenance
    if (!identical(prov$producer_sha256, web_dossier_producer_sha(settings)) ||
        !identical(prov$docx_job_id, docx$job_id) ||
        !all(vapply(names(prior), function(k) identical(prov$input_hashes[[k]], prior[[k]]), logical(1)))) next
    a <- web_dossier_artifacts(con, pid, jobs$id[[i]])
    return(list(job = jobs$id[[i]], version = jobs$version_id[[i]], artifacts = a,
      approved = nrow(a) > 0L && all(a$approval_state == "APPROVED")))
  }
  NULL
}

web_dossier_status <- function(con, settings, actor, pid, vid) {
  web_qc_runtime_ensure(settings)
  x <- web_r40_candidate(con, settings, actor, pid, vid)
  # A network-only manuscript is checked by the Web network route: no R/38 or
  # R/39 validation file applies (see web_r40_network_binding).
  if (length(x$source$networks) && !length(x$source$analyses))
    return(list(not_applicable = TRUE, ready = TRUE))
  prior <- web_dossier_r38_prior(con, pid, x)
  docx <- web_dossier_docx(con, settings, actor, pid, x)
  r38 <- web_dossier_r38_current(con, settings, pid, prior, docx)
  one <- function(kind, current) {
    last <- web_dossier_latest(con, pid, kind)
    a <- if (!is.null(current)) current$artifacts else data.frame()
    list(kind = kind, label = web_dossier_labels()[[kind]],
      state = if (!is.null(current)) (if (isTRUE(current$approved)) "APPROVED" else "READY_FOR_REVIEW") else
        if (nrow(last) && last$state %in% c("QUEUED", "RUNNING", "FAILED", "USER_ACTION_REQUIRED")) last$state else "NOT_STARTED",
      message = if (nrow(last)) last$message else "", job_id = if (!is.null(current)) current$job else "",
      files = if (nrow(a)) as.list(a$logical_name) else list())
  }
  r39 <- NULL
  if (isTRUE(r38$approved)) {
    expected <- web_dossier_r38_hashes(con, settings, actor, pid, r38)
    jobs <- web_query(con, paste0("SELECT id,version_id,result_json FROM jobs WHERE project_id=?p AND operation='build_r39_dossier' ",
      "AND state='COMPLETE' ORDER BY created_at DESC"), p = pid)
    for (i in seq_len(nrow(jobs))) {
      prov <- web_parse(jobs$result_json[[i]])$provenance
      if (!identical(prov$docx_job_id, docx$job_id) || !identical(prov$producer_sha256, web_dossier_producer_sha(settings)) ||
          !all(vapply(names(expected), function(k) identical(prov$input_hashes[[k]], expected[[k]]), logical(1)))) next
      a <- web_dossier_artifacts(con, pid, jobs$id[[i]])
      r39 <- list(job = jobs$id[[i]], artifacts = a, approved = nrow(a) > 0L && all(a$approval_state == "APPROVED"))
      break
    }
  }
  list(r38 = one("r38", r38), r39 = one("r39", r39), ready = isTRUE(r38$approved) && isTRUE(r39$approved))
}

web_dossier_r38_hashes <- function(con, settings, actor, pid, r38) {
  paths <- web_r40_cli_paths(settings$engine_root)
  paths <- paths[startsWith(names(paths), "r38_")]
  rows <- r38$artifacts
  setNames(lapply(basename(paths), function(n) rows$checksum[rows$logical_name == n][[1L]]), unname(paths))
}

# The manuscript analysis a GRADE entry applies to. An entry recorded for an
# analysis that was later re-run from the SAME approved plan and re-approved
# with IDENTICAL pooled results (for example after a forest-plot template
# change) still applies and is carried forward to the re-approved analysis,
# under the same rule as the figure refresh (web_refresh_mapping). Any plan or
# numeric difference returns NULL, so GRADE must be re-approved.
web_dossier_grade_analysis <- function(con, settings, actor, pid, x, id) {
  a <- web_manuscript_analysis(x, id)
  if (is.list(a)) return(a)
  old <- tryCatch(web_c1_context(con, settings, actor, pid, id, TRUE)$packet, error = function(e) NULL)
  if (!is.list(old) || !is.list(old$plan)) return(NULL)
  key <- function(z) paste(as.character(z$plan$group %||b2% ""), as.character(z$plan$role %||b2% ""), sep = "\n")
  hit <- Filter(function(k) identical(key(x$source$analyses[[k]]), key(old)), names(x$source$analyses))
  if (length(hit) != 1L) return(NULL)
  plan_sha <- function(v) web_query(con, "SELECT plan_sha256 FROM analysis_versions WHERE project_id=?p AND version_id=?v",
    p = pid, v = v)$plan_sha256
  old_sha <- plan_sha(id); new_sha <- plan_sha(hit[[1L]])
  if (length(old_sha) != 1L || is.na(old_sha) || !identical(old_sha, new_sha)) return(NULL)
  new <- x$source$analyses[[hit[[1L]]]]
  if (!isTRUE(web_refresh_summary_equal(old$result$summary, new$result$summary))) return(NULL)
  new
}

web_dossier_start <- function(con, settings, actor, pid, vid, kind) {
  web_qc_runtime_ensure(settings)
  x <- web_r40_candidate(con, settings, actor, pid, vid)
  docx <- web_dossier_docx(con, settings, actor, pid, x)
  prior <- web_dossier_r38_prior(con, pid, x)
  if (identical(kind, "r38")) {
    key <- web_dossier_r38_key(settings, prior, docx)
    return(web_submit(con, settings, actor, pid, docx$version_id, "build_r38_dossier", idempotency_key = key))
  }
  web_assert(identical(kind, "r39"), "Unknown validation file.", "VALIDATION_FAILED")
  r38 <- web_dossier_r38_current(con, settings, pid, prior, docx)
  web_assert(isTRUE(r38$approved), "Approve the evidence package first.", "USER_ACTION_REQUIRED")
  web_submit(con, settings, actor, pid, docx$version_id, "build_r39_dossier",
    idempotency_key = web_dossier_r39_key(settings, r38$job, docx))
}

# Human approval of every file of one completed dossier job.
web_dossier_approve <- function(con, settings, actor, pid, job_id, rationale) {
  p <- web_authorize(con, actor, pid)
  rationale <- trimws(as.character(rationale %||b2% ""))
  web_assert(nchar(rationale) >= 15L && nchar(rationale) <= 2000L,
    "Describe what you checked (15-2000 characters).", "VALIDATION_FAILED")
  j <- web_query(con, "SELECT id,operation,state FROM jobs WHERE id=?j AND project_id=?p", j = job_id, p = pid)
  web_assert(nrow(j) == 1L && j$operation %in% names(web_dossier_operations()) && identical(j$state, "COMPLETE"),
    "Only a completed validation file can be approved.", "VALIDATION_FAILED")
  # The R/40 contract binds exactly one approved dossier per input set
  # (web_r40_dossier). An earlier approved dossier built from the same inputs
  # (for example by an older producer) is withdrawn, not left to compete.
  same <- function(id) {
    q <- web_query(con, "SELECT result_json FROM jobs WHERE id=?j", j = id)
    prov <- web_parse(q$result_json)$provenance
    # R/40 selects an R/38 dossier by its input hashes alone, and R/39 by its
    # manuscript archive too.
    list(inputs = prov$input_hashes, docx = if (identical(j$operation, "build_r39_dossier")) prov$docx_job_id)
  }
  mine <- same(job_id)
  older <- web_query(con, paste0("SELECT DISTINCT a.job_id FROM artifacts a JOIN jobs j ON j.id=a.job_id ",
    "WHERE a.project_id=?p AND j.operation=?o AND a.job_id<>?j AND a.status='AVAILABLE' AND a.approval_state='APPROVED'"),
    p = pid, o = j$operation, j = job_id)$job_id
  older <- Filter(function(id) identical(same(id), mine), older)
  web_tx(con, function() {
    for (id in older) {
      web_exec(con, "UPDATE artifacts SET status='WITHDRAWN' WHERE project_id=?p AND job_id=?j AND status='AVAILABLE'", p = pid, j = id)
      web_audit(con, p, "R40_DOSSIER_SUPERSEDED", id, actor, detail = list(operation = j$operation, superseded_by = job_id))
    }
    n <- web_exec(con, "UPDATE artifacts SET approval_state='APPROVED' WHERE project_id=?p AND job_id=?j AND status='AVAILABLE' AND approval_state='UNREVIEWED'",
      p = pid, j = job_id)
    web_audit(con, p, "R40_DOSSIER_APPROVED", job_id, actor, detail = list(operation = j$operation, files = n, rationale = rationale))
  })
  invisible(TRUE)
}

# ---------------------------------------------------------------- R/38 staging
web_dossier_csv <- function(rows, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(rows, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  path
}

web_dossier_rbind <- function(files) {
  tabs <- lapply(files, function(f) utils::read.csv(f, check.names = FALSE, colClasses = "character", fileEncoding = "UTF-8-BOM"))
  cols <- unique(unlist(lapply(tabs, names)))
  do.call(rbind, lapply(tabs, function(t) { for (k in setdiff(cols, names(t))) t[[k]] <- ""; t[cols] }))
}

# A narrative-only result's Human verification is the extraction verification
# row with the same source result ID (mirrors the R/38 intake).
web_dossier_narrative_rows <- function(e) {
  plan <- e$synthesis_plan$decisions
  modes <- setNames(vapply(plan, function(d) as.character(d$mode), ""), vapply(plan, function(d) as.character(d$analysis_group), ""))
  rows <- Filter(function(r) identical(unname(modes[as.character(r$analysis_group)]), "NARRATIVE"), e$synthesis_execution$rows)
  tov <- Filter(function(r) isTRUE(r$.web_harmonized_result), e$tables$Target_Outcome_Verification %||b2% list())
  one <- function(v) { v <- as.character(unlist(v, use.names = FALSE)); if (!length(v) || is.na(v[[1L]])) "" else trimws(v[[1L]]) }
  out <- lapply(rows, function(r) {
    hit <- Filter(function(t) identical(one(t$original_pdf_result_id), one(r$result_id)), tov)
    web_assert(length(hit) == 1L && one(hit[[1L]]$verification_status) %in% c("Verified", "Corrected") &&
      nzchar(one(hit[[1L]]$.verified_by)), paste("Narrative result is not Human-verified:", one(r$result_id)), "USER_ACTION_REQUIRED")
    t <- hit[[1L]]
    data.frame(result_id = one(r$result_id), study_id = one(r$study_id), analysis_group = one(r$analysis_group),
      original_outcome = one(r$original_outcome), reported_timepoint = one(r$reported_timepoint),
      analysis_timepoint = one(r$analysis_timepoint),
      decision = if (one(t$verification_status) == "Corrected") "CORRECTED" else "CONFIRMED",
      source_location = one(t$source_location), source_evidence = one(t$source_evidence),
      pdf_sha256 = one(t$.pdf_sha256), source_digest = one(e$synthesis_execution$source_digest),
      verified_by = one(t$.verified_by), stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# Synthesis groups covered by the manuscript's approved networks and by no
# pairwise analysis of it.
web_dossier_network_groups <- function(x, e) {
  nets <- vapply(x$source$networks %||b2% list(), function(n) as.character(n$plan$group %||b2% ""), "")
  pair <- vapply(x$source$analyses %||b2% list(), function(a) as.character(a$plan$group %||b2% ""), "")
  plan <- vapply(e$synthesis_plan$decisions %||b2% list(), function(d) as.character(d$analysis_group %||b2% ""), "")
  intersect(setdiff(nets[nzchar(nets)], pair), plan)
}

web_dossier_stage_r38 <- function(con, settings, actor, pid, canonical, x, root, docx) {
  sources <- list()
  rel <- function(p) substring(chartr("\\", "/", normalizePath(p, winslash = "/")), nchar(normalizePath(root, winslash = "/")) + 2L)
  approve <- function(name, path, version, approval) sources[[name]] <<- list(path = rel(path), source_version = version,
    sha256 = web_sha(path), approval_id = approval, approval_state = "APPROVED")
  ev <- x$evidence_version
  evm <- web_dossier_manifest(con, pid, ev)
  web_copy_version(con, settings, actor, pid, ev, root)
  e_path <- file.path(root, "config/generated/web_evidence.json")
  web_assert(identical(web_sha(e_path), evm$files[["config/generated/web_evidence.json"]]),
    "Saved evidence changed.", "ARTIFACT_INTEGRITY_FAILED")
  e <- jsonlite::read_json(e_path, simplifyVector = FALSE)
  # Groups analysed only by an approved network meta-analysis are not pairwise
  # R/38 groups: R/38 sees the synthesis plan without them (they are reported
  # by the network facts added after R/38). Done after the hash check above,
  # and recorded in the binding.
  network_groups <- web_dossier_network_groups(x, e)
  evidence_original <- web_sha(e_path)
  # PRISMA (before any staged file changes): re-run the same deterministic R/35 staging as the manuscript job and
  # require the identical count audit that the manuscript archived.
  out <- tempfile("r38-prisma-"); dir.create(out)
  prep <- web_c2_9cd_prepare(root, settings$engine_root, out, x)
  web_assert(identical(prep$prisma_status, "CANONICAL_R35_PASS"), paste(c("PRISMA could not be prepared.", prep$messages), collapse = " "),
    "USER_ACTION_REQUIRED")
  archived <- web_parse(web_query(con, "SELECT result_json FROM jobs WHERE id=?j", j = docx$job_id)$result_json)$artifacts
  audit <- Filter(function(a) identical(a$logical_name, "prisma_flow_audit.csv"), archived)
  web_assert(length(audit) == 1L && identical(web_sha(file.path(prep$stage, "results/prisma/prisma_flow_audit.csv")), audit[[1L]]$checksum),
    "PRISMA counts differ from the manuscript's PRISMA.", "ARTIFACT_INTEGRITY_FAILED")
  evidence_gate <- web_dossier_gate(con, pid, "finalize_evidence", evm$number)
  if (length(network_groups)) {
    e$synthesis_plan$decisions <- Filter(function(d) !as.character(d$analysis_group %||b2% "") %in% network_groups, e$synthesis_plan$decisions)
    jsonlite::write_json(e, e_path, auto_unbox = TRUE, null = "null", digits = NA)
  }
  # Protocol: the approved amendment, written into the staged configuration.
  amendment <- x$source$protocol_amendment
  web_assert(is.list(x$source$protocol) && length(x$source$protocol) > 0L,
    "Approve the protocol first (Analysis > Protocol & Certainty).", "USER_ACTION_REQUIRED")
  cfg_path <- file.path(root, "config/project_config.yml")
  cfg <- yaml::read_yaml(cfg_path)
  modes <- unique(vapply(e$synthesis_plan$decisions, function(d) as.character(d$mode), ""))
  protocol <- x$source$protocol
  protocol$synthesis_method <- if (setequal(modes, "NARRATIVE")) "Narrative" else if ("NARRATIVE" %in% modes) "Mixed" else "Pairwise"
  certainty <- x$source$certainty
  labels <- character()
  if (is.list(certainty) && length(certainty$entries)) {
    labels <- vapply(certainty$entries, function(g) {
      a <- web_dossier_grade_analysis(con, settings, actor, pid, x, as.character(g$analysis_version))
      web_assert(is.list(a), "The GRADE assessment names an analysis outside this manuscript. Re-approve GRADE.", "USER_ACTION_REQUIRED")
      as.character(a$plan$group)
    }, "")
    web_assert(!anyDuplicated(labels), "Two GRADE assessments name the same analysis. Re-approve GRADE.", "USER_ACTION_REQUIRED")
    protocol$certainty <- list(required = TRUE, method = "GRADE", outcome_ids = as.list(labels))
  }
  cfg$protocol <- protocol
  yaml::write_yaml(cfg, cfg_path)
  approve("protocol", cfg_path, x$source$project_version, if (is.list(amendment)) amendment$id else
    web_dossier_gate(con, pid, "generate_search"))
  approve("evidence", e_path, ev, evidence_gate)
  # The Final Study Selection names studies by their verified study labels;
  # add that label to each included report (screening ID) for R/38.
  sel_path <- file.path(root, "data/processed/full_text/included_studies.csv")
  sel <- utils::read.csv(sel_path, check.names = FALSE, colClasses = "character", fileEncoding = "UTF-8-BOM")
  label <- vapply(e$tables$Target_Study_Verification %||b2% list(), function(r) as.character(r$study_id %||b2% ""), "")
  names(label) <- vapply(e$tables$Target_Study_Verification %||b2% list(), function(r) as.character(r$screening_id %||b2% ""), "")
  if (!"study_id" %in% names(sel)) sel <- cbind(study_id = unname(label[sel$screening_id]), sel, stringsAsFactors = FALSE)
  web_assert(!anyNA(sel$study_id) && setequal(sel$study_id, unlist(e$final_study_selection$study_ids)),
    "Included reports do not match the Final Study Selection.", "USER_ACTION_REQUIRED")
  web_dossier_csv(sel, sel_path)
  approve("selection", sel_path, ev, web_dossier_gate(con, pid, "finalize_included_studies", evm$number))
  approve("search", file.path(root, "search_strategies/pubmed_search.txt"), ev, web_dossier_gate(con, pid, "generate_search"))
  # RoB: the finalized RoB judgements under the canonical R/37 file name.
  rob <- file.path(root, "results/risk_of_bias/risk_of_bias_final.csv")
  web_assert(file.copy(file.path(root, "results/risk_of_bias/rob_final_combined.csv"), rob, overwrite = TRUE),
    "Finalized risk-of-bias judgements are unavailable.", "USER_ACTION_REQUIRED")
  approve("rob", rob, ev, evidence_gate)
  # Narrative-only results with their Human extraction verification.
  if ("NARRATIVE" %in% modes)
    approve("narrative_results", web_dossier_csv(web_dossier_narrative_rows(e),
      file.path(root, "data/processed/narrative/narrative_results.csv")), ev,
      web_dossier_gate(con, pid, "finalize_extraction", evm$number))
  # Certainty: the approved GRADE assessment, one row per approved analysis.
  if (length(labels)) {
    rows <- do.call(rbind, lapply(seq_along(certainty$entries), function(i) {
      g <- certainty$entries[[i]]
      dn <- vapply(c("risk_of_bias", "inconsistency", "indirectness", "imprecision", "publication_bias"),
        function(k) as.character(g$domains[[k]]$downgrade %||b2% "0"), "")
      data.frame(outcome_id = labels[[i]], outcome = as.character(g$outcome), certainty = as.character(g$certainty),
        risk_of_bias = dn[[1]], inconsistency = dn[[2]], indirectness = dn[[3]], imprecision = dn[[4]],
        publication_bias = dn[[5]], stringsAsFactors = FALSE)
    }))
    approve("certainty", web_dossier_csv(rows, file.path(root, "data/processed/certainty/certainty_of_evidence.csv")),
      ev, certainty$id)
  }
  # Approved analyses: per-group R/27 files and the combined summary tables.
  analyses <- list(); paths <- list(); aggregate <- list()
  for (id in names(x$source$analyses)) {
    a <- x$source$analyses[[id]]
    j <- web_scoped_job(con, actor, pid, a$result$project_version, a$source_job, "run_meta_analysis")
    result <- web_parse(j$result_json)
    hashes <- a$result$output_hashes
    fetch <- function(path) {
      hit <- Filter(function(z) identical(chartr("\\", "/", z$relative_path), path) && identical(z$checksum, hashes[[path]]), result$artifacts)
      web_assert(length(hit) == 1L, paste("Approved analysis output is unavailable:", path), "ARTIFACT_INTEGRITY_FAILED")
      web_c3_artifact(con, settings, actor, pid, hit[[1L]]$artifact_id, hit[[1L]]$checksum, j$id)$path
    }
    forest <- web_c2_r38_forest_path(a)
    web_assert(nzchar(forest), "An approved analysis has no R/27 group output.", "ARTIFACT_INTEGRITY_FAILED")
    dir <- basename(dirname(forest)); label <- as.character(a$plan$group)
    gate <- a$result_review$gate_id
    for (f in c("meta_analysis_summary.csv", "study_effects_used.csv", "forest_plot.pdf", "model_output.txt")) {
      dest <- file.path(root, "results/meta_analysis", dir, f)
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      web_assert(file.copy(fetch(paste("results/meta_analysis", dir, f, sep = "/")), dest, overwrite = TRUE),
        "Could not stage an analysis output.", "SYSTEM_FAILED")
      approve(paste(dir, f, sep = "/"), dest, id, gate)
    }
    analyses[[label]] <- id; paths[[label]] <- dir
    for (p in c("results/meta_analysis/meta_analysis_execution_summary.csv", "results/meta_analysis/tables/meta_analysis_summary.csv",
      "results/meta_analysis/tables/study_level_effects.csv", "results/meta_analysis_diagnostics/meta_analysis_diagnostics_summary.csv"))
      if (!is.null(hashes[[p]])) aggregate[[p]] <- c(aggregate[[p]], fetch(p))
  }
  gates <- paste(vapply(x$source$analyses, function(a) as.character(a$result_review$gate_id), ""), collapse = ";")
  for (p in names(aggregate)) {
    approve(p, web_dossier_csv(web_dossier_rbind(aggregate[[p]]), file.path(root, p)), ev, gates)
  }
  # Workbooks of the same approved tables (R/38 records them by checksum).
  book <- function(path, sheets) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    wb <- openxlsx::createWorkbook()
    for (s in names(sheets)) { openxlsx::addWorksheet(wb, s); openxlsx::writeData(wb, s, sheets[[s]]) }
    openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
    path
  }
  read <- function(p) utils::read.csv(file.path(root, p), check.names = FALSE, colClasses = "character")
  p <- "results/meta_analysis/tables/meta_analysis_outputs.xlsx"
  approve(p, book(file.path(root, p), list(summary = read("results/meta_analysis/tables/meta_analysis_summary.csv"),
    study_effects = read("results/meta_analysis/tables/study_level_effects.csv"))), ev, gates)
  # The manuscript's own numbered tables (frozen with its Word archive), one
  # sheet per table under the label the text cites ("Table 1", ...).
  tables <- web_dossier_tables(con, settings, actor, pid, x, docx)
  p <- "results/manuscript/tables/manuscript_tables_author_editable.xlsx"
  approve(p, book(file.path(root, p), c(list(Titles = data.frame(table = names(tables),
    title = vapply(tables, attr, "", "title"), check.names = FALSE)), tables)), ev, gates)
  prisma_gate <- web_dossier_gate(con, pid, "finalize_included_studies", evm$number)
  for (f in c(prisma_registry = "prisma_source_registry.csv", prisma_audit = "prisma_flow_audit.csv",
    prisma_exclusions = "prisma_full_text_exclusion_reasons.csv", prisma_figure = "prisma_2020_flow_diagram.pdf")) {
    dest <- file.path(root, "results/prisma", f)
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    web_assert(file.copy(file.path(prep$stage, "results/prisma", f), dest, overwrite = TRUE),
      paste("R/35 did not produce", f), "SYSTEM_FAILED")
  }
  for (k in c("prisma_registry", "prisma_audit", "prisma_exclusions", "prisma_figure"))
    approve(k, file.path(root, "results/prisma", c(prisma_registry = "prisma_source_registry.csv",
      prisma_audit = "prisma_flow_audit.csv", prisma_exclusions = "prisma_full_text_exclusion_reasons.csv",
      prisma_figure = "prisma_2020_flow_diagram.pdf")[[k]]), ev, prisma_gate)
  binding <- list(schema = "SRMA_R38_INPUT_BINDING_V1", project_id = canonical,
    protocol_version = x$source$project_version, evidence_version = ev,
    analyses = analyses, analysis_paths = paths, sources = sources,
    origin = "Staged by the Web toolkit from approved records; protocol = approved amendment, aggregate tables combined from the approved analyses.")
  # Recorded only for manuscripts with network-only groups (pairwise bindings unchanged).
  if (length(network_groups)) binding[c("network_groups", "evidence_original_sha256")] <- list(as.list(network_groups), evidence_original)
  yaml::write_yaml(binding, file.path(root, "config/generated/r38_input_binding.yml"))
  binding
}

# Runs one canonical engine script in the scientific runtime from a staged root.
web_dossier_run_script <- function(settings, script, root, log) {
  scientific <- web_science_settings(settings)
  prev <- Sys.getenv("R_LIBS", unset = NA_character_)
  on.exit(if (is.na(prev)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = prev), add = TRUE)
  Sys.setenv(R_LIBS = scientific$engine_library)
  old <- setwd(root); on.exit(setwd(old), add = TRUE)
  status <- suppressWarnings(system2(scientific$rscript, shQuote(c("--vanilla", script)),
    stdout = log, stderr = log, timeout = 900))
  identical(as.integer(status), 0L)
}

web_dossier_r38_execute <- function(con, settings, actor, pid, canonical, vid, job_id, work, engine_id, x, docx) {
  scientific <- web_science_settings(settings)
  # web_c2_9cd_run_script (R/35, R/34) uses the scientific runtime too.
  old_opt <- options(srma.science.rscript = scientific$rscript); on.exit(options(old_opt), add = TRUE)
  prev <- Sys.getenv("R_LIBS", unset = NA_character_)
  on.exit(if (is.na(prev)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = prev), add = TRUE)
  Sys.setenv(R_LIBS = scientific$engine_library)
  # R/38 prepares pairwise and narrative evidence only. A manuscript that
  # reports only network meta-analyses has no R/38 groups.
  if (!length(x$source$analyses) && length(x$source$networks))
    return(web_result("build_r38_dossier", canonical, job_id, "USER_ACTION_REQUIRED",
      paste("This manuscript reports only network meta-analyses. Its numbers were checked against the approved",
        "network results when the manuscript was written; the full manuscript check for network-only reviews is not available yet."),
      engine_id, "USER_ACTION_REQUIRED", "NETWORK_ONLY_NO_R38_GROUPS"))
  root <- web_short_stage_root("r38-")
  binding <- web_dossier_stage_r38(con, settings, actor, pid, canonical, x, root, docx)
  log <- file.path(work, "r38_run.log")
  ok <- web_dossier_run_script(settings, file.path(settings$engine_root, "R/38_prepare_manuscript_evidence_package.R"), root, log)
  tail_log <- paste(utils::tail(readLines(log, warn = FALSE), 6L), collapse = " ")
  paths <- web_r40_cli_paths(settings$engine_root); paths <- paths[startsWith(names(paths), "r38_")]
  state <- tryCatch(yaml::read_yaml(file.path(root, paths[["r38_state"]]))$manuscript_production, error = function(e) NULL)
  if (!ok || !identical(state$status, "FINAL_EVIDENCE_READY"))
    return(web_result("build_r38_dossier", canonical, job_id, "USER_ACTION_REQUIRED",
      paste("The evidence package is not ready:", if (is.list(state)) paste(state$status,
        paste(unlist(state$draft_required_missing), collapse = ", ")) else substr(tail_log, 1L, 600L)),
      engine_id, "USER_ACTION_REQUIRED", tail_log))
  # Approved network meta-analyses: their facts follow the R/38 Results blocks.
  network <- web_dossier_network_facts(con, settings, actor, pid, vid, x, root, paths[["r38_results"]])
  artifacts <- lapply(unname(paths), function(p) {
    dest <- file.path(work, p); dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    web_assert(file.copy(file.path(root, p), dest, overwrite = TRUE), "Could not keep the evidence package.", "SYSTEM_FAILED")
    list(path = dest, logical_name = basename(p), type = "r40_dossier")
  })
  if (is.list(network)) artifacts[[length(artifacts) + 1L]] <- list(path = web_dossier_csv(network$facts,
    file.path(work, "network_meta_analysis/nma_facts.csv")), logical_name = "nma_facts.csv", type = "r40_dossier")
  web_result("build_r38_dossier", canonical, job_id, "COMPLETE",
    "Evidence package prepared. Review and approve it before validation.", engine_id, artifacts = artifacts,
    provenance = list(input_hashes = web_dossier_r38_prior(con, pid, x), evidence_version_id = x$evidence_version,
      protocol_version_id = x$source$project_version, manuscript_version_id = vid,
      binding_sha256 = web_c2_hash(binding), sources = lapply(binding$sources, function(s) s[c("path", "sha256", "approval_id")]),
      r38_script_sha256 = web_sha(file.path(settings$engine_root, "R/38_prepare_manuscript_evidence_package.R")),
      producer_sha256 = web_dossier_producer_sha(settings), docx_job_id = docx$job_id,
      network = if (is.list(network)) network[c("versions", "r38_results_sha256", "block_sha256", "facts_sha256", "groups")],
      R = R.version.string))
}

# Appends the network fact block to the R/38 Results factual blocks (the source
# lines of the pinned R/40 numeric check). Returns NULL without networks.
web_dossier_network_facts <- function(con, settings, actor, pid, vid, x, root, results_rel) {
  if (!length(x$source$networks)) return(NULL)
  web_assert(!is.null(results_rel), "R/38 Results factual blocks are not declared.", "SYSTEM_FAILED")
  mroot <- tempfile("r38-network-", settings$data_root); dir.create(mroot); on.exit(unlink(mroot, recursive = TRUE), add = TRUE)
  web_copy_version(con, settings, actor, pid, vid, mroot)
  web_dossier_append_network(mroot, x, settings$engine_root, file.path(root, results_rel))
}
web_dossier_append_network <- function(mroot, x, engine, path) {
  f <- web_nma_dossier_facts(mroot, x, engine)
  web_assert(file.exists(path), "R/38 did not write its Results factual blocks.", "SYSTEM_FAILED")
  before <- web_sha(path)
  block <- enc2utf8(paste(c("", "", f$lines, ""), collapse = "\n"))
  out <- file(path, open = "ab"); writeBin(charToRaw(block), out); close(out)
  tmp <- tempfile(fileext = ".csv"); on.exit(unlink(tmp), add = TRUE); web_dossier_csv(f$facts, tmp)
  list(facts = f$facts, versions = as.list(names(x$source$networks)), r38_results_sha256 = before,
    block_sha256 = digest::digest(block, algo = "sha256", serialize = FALSE), facts_sha256 = web_sha(tmp),
    groups = as.list(unname(vapply(x$source$networks, function(n) as.character(n$plan$group), ""))))
}

# Numbered tables of the registered manuscript archive, from its frozen layout.
# The archive's manuscript version is the dossier origin (docx$version_id is
# the version its job ran on).
web_dossier_tables <- function(con, settings, actor, pid, x, docx) {
  lineage <- if (web_manuscript_derived(x)) web_manuscript_lineage(con, settings, actor, pid, x)
  origin <- if (is.list(lineage)) web_c2_context(con, settings, actor, pid, lineage$dossier_version)$packet else x
  web_assert(identical(origin$docx$job_id, docx$job_id) && identical(origin$docx$docx_sha256, docx$docx_sha256),
    "The manuscript archive changed. Reload the page.", "STALE_UPSTREAM_VERSION")
  a <- web_revision_archive(con, settings, actor, pid, origin)
  web_assert(!is.null(a[["manuscript_source.json"]]),
    "This manuscript has no frozen table layout. Generate the manuscript again.", "USER_ACTION_REQUIRED")
  layout <- web_c2_source_read(a[["manuscript_source.json"]]$path, origin, a[["manuscript.md"]]$path,
    a[["citation_map.json"]]$path)$layout
  assets <- web_c2_source_assets(list(publication = TRUE, tables = layout$tables, figures = list()), list(), tempdir())
  labels <- vapply(layout$tables, function(t) as.character(t$label), "")
  web_assert(length(labels) > 0L && all(grepl("^Table [0-9]+$", labels)) && !anyDuplicated(labels),
    "The manuscript tables are not numbered uniquely.", "ARTIFACT_INTEGRITY_FAILED")
  setNames(lapply(seq_along(labels), function(i) structure(assets$tables[[i]]$data, title = assets$tables[[i]]$title)), labels)
}

# ---------------------------------------------------------------- R/39 archive
# "[n]" citations become "[[PMID:x]]" tokens (same projection as revisions).
web_r39_token_body <- function(text, pmid, number) {
  for (i in seq_along(pmid)) text <- gsub(paste0("[", number[[i]], "]"), paste0("[[PMID:", pmid[[i]], "]]"), text, fixed = TRUE)
  text
}
web_r39_split <- function(text) {
  cut <- regexpr("(?m)^## References[[:blank:]]*$", text, perl = TRUE)[[1L]]
  web_assert(cut > 0L, "The manuscript has no References section.", "VALIDATION_FAILED")
  list(body = trimws(substr(text, 1L, cut - 1L)), references = trimws(substr(text, cut, nchar(text))))
}

web_dossier_r39_execute <- function(con, settings, actor, pid, canonical, vid, job_id, work, engine_id, x, docx) {
  prior <- web_dossier_r38_prior(con, pid, x)
  r38 <- web_dossier_r38_current(con, settings, pid, prior, docx)
  web_assert(isTRUE(r38$approved), "Approve the evidence package first.", "USER_ACTION_REQUIRED")
  expected <- web_dossier_r38_hashes(con, settings, actor, pid, r38)
  j <- web_scoped_job(con, actor, pid, docx$version_id, docx$job_id, c("generate_final_manuscript", "generate_manuscript_docx"))
  archived <- web_parse(j$result_json)$artifacts
  get <- function(name) {
    a <- Filter(function(z) identical(z$logical_name, name), archived)
    web_assert(length(a) == 1L, paste("The manuscript archive has no", name), "ARTIFACT_INTEGRITY_FAILED")
    web_c3_artifact(con, settings, actor, pid, a[[1L]]$artifact_id, a[[1L]]$checksum, j$id)$path
  }
  paths <- web_r40_cli_paths(settings$engine_root)
  at <- function(k) { p <- file.path(work, paths[[k]]); dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE); p }
  md <- get("manuscript.md")
  web_assert(file.copy(md, at("manuscript"), overwrite = TRUE), "Could not copy the manuscript.", "SYSTEM_FAILED")
  map <- jsonlite::read_json(get("citation_map.json"), simplifyVector = FALSE)
  pmid <- vapply(map, function(m) as.character(m$pmid), ""); number <- vapply(map, function(m) as.character(m$citation_number), "")
  web_assert(length(pmid) > 0L && all(grepl("^[0-9]+$", c(pmid, number))) && !anyDuplicated(pmid) && !anyDuplicated(number),
    "The citation map is incomplete.", "ARTIFACT_INTEGRITY_FAILED")
  text <- paste(readLines(md, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  writeLines(web_r39_token_body(web_r39_split(text)$body, pmid, number), at("token_manuscript"), useBytes = TRUE)
  library <- jsonlite::read_json(get("verified_reference_expansion.json"), simplifyVector = FALSE)$all_records
  field <- function(r, k) { v <- r[[k]]; if (is.null(v) || !length(v)) "" else as.character(v[[1L]]) }
  lit <- do.call(rbind, lapply(library, function(r) data.frame(pmid = field(r, "pmid"), title = field(r, "title"),
    doi = field(r, "doi"), authors = field(r, "authors"), journal = field(r, "journal"), year = field(r, "year"),
    metadata_verified = field(r, "metadata_verified"), stringsAsFactors = FALSE)))
  web_assert(all(pmid %in% lit$pmid) && !anyDuplicated(lit$pmid),
    "A cited reference is missing from the verified library.", "ARTIFACT_INTEGRITY_FAILED")
  # R/39 contract: literature_selected is the cited set, in citation order. R/40
  # re-verifies every row against the archived PubMed records, so uncited
  # library candidates must not be listed.
  lit <- lit[match(pmid, lit$pmid), , drop = FALSE]
  web_dossier_csv(lit, at("literature_selected"))
  web_dossier_csv(data.frame(citation_number = number, pmid = pmid, stringsAsFactors = FALSE), at("citation_map"))
  web_dossier_csv(data.frame(citation_number = number, pmid = pmid, title = lit$title[match(pmid, lit$pmid)],
    metadata_verified = lit$metadata_verified[match(pmid, lit$pmid)], status = "PASS", stringsAsFactors = FALSE), at("citation_audit"))
  # PubMed records of the cited PMIDs, archived for offline R/40 re-verification.
  xml <- file.path(work, web_r40_pubmed_path()); dir.create(dirname(xml), recursive = TRUE, showWarnings = FALSE)
  req <- httr2::request("https://eutils.ncbi.nlm.nih.gov/entrez/eutils/efetch.fcgi") |>
    httr2::req_url_query(db = "pubmed", id = paste(pmid, collapse = ","), retmode = "xml") |>
    httr2::req_timeout(60)
  key <- Sys.getenv("NCBI_API_KEY", unset = "")
  if (nzchar(key)) req <- httr2::req_url_query(req, api_key = key)
  body <- httr2::resp_body_string(httr2::req_perform(req))
  # The web runtime has no xml2; read the citation PMIDs with the same anchor
  # R/40 uses (MedlineCitation/PMID).
  hits <- regmatches(body, gregexpr("<MedlineCitation[^>]*>\\s*<PMID[^>]*>[0-9]+</PMID>", body, perl = TRUE))[[1L]]
  got <- sub(".*>([0-9]+)</PMID>$", "\\1", hits, perl = TRUE)
  web_assert(setequal(got, pmid) && !anyDuplicated(got),
    "PubMed did not return exactly the cited records. Try Prepare again later.", "PROVIDER_UNAVAILABLE")
  writeLines(body, xml, useBytes = TRUE)
  yaml::write_yaml(list(manuscript_drafting = list(project_id = canonical,
    drafting_status = "DRAFT_COMPLETE_READY_FOR_R40_VALIDATION", origin = "WEB_MANUSCRIPT_ARCHIVE",
    manuscript_job_id = docx$job_id, manuscript_sha256 = web_sha(md), docx_sha256 = docx$docx_sha256,
    r38_job_id = r38$job, created_at = web_now())), at("r39_state"))
  keys <- c("r39_state", "manuscript", "token_manuscript", "citation_map", "citation_audit", "literature_selected")
  artifacts <- c(lapply(keys, function(k) list(path = file.path(work, paths[[k]]), logical_name = basename(paths[[k]]), type = "r40_dossier")),
    list(list(path = xml, logical_name = basename(xml), type = "r40_dossier")))
  web_result("build_r39_dossier", canonical, job_id, "COMPLETE",
    "Manuscript archive prepared. Review and approve it before validation.", engine_id, artifacts = artifacts,
    provenance = list(input_hashes = expected, evidence_version_id = x$evidence_version,
      protocol_version_id = x$source$project_version, r38_version_id = r38$version,
      manuscript_version_id = vid, docx_job_id = docx$job_id,
      producer_sha256 = web_dossier_producer_sha(settings), R = R.version.string))
}

web_dossier_worker_execute <- function(settings, canonical_id, version_id, job_id, work, engine_id) {
  operation <- web_query(settings$r40_worker_connection, "SELECT operation FROM jobs WHERE id=?j", j = job_id)$operation
  attempt <- web_r40_worker_scope(settings, canonical_id, version_id, job_id, work, engine_id, operation)
  con <- settings$r40_worker_connection
  web_qc_runtime_ensure(settings)
  j <- attempt$row; actor <- attempt$actor
  # The manuscript under review whose archive was produced on this version.
  m <- web_query(con, paste0("SELECT m.version_id FROM manuscript_versions m JOIN project_versions v ON v.id=m.version_id ",
    "WHERE m.project_id=?p AND m.stage IN ('REVIEW_REQUIRED','APPROVED') ORDER BY v.version DESC"), p = j$project_id)
  x <- NULL
  for (vid in m$version_id) {
    cand <- tryCatch(web_r40_candidate(con, settings, actor, j$project_id, vid), error = function(e) NULL)
    if (is.list(cand) && identical(web_dossier_docx(con, settings, actor, j$project_id, cand)$version_id, version_id)) { x <- cand; break }
  }
  web_assert(is.list(x), "No manuscript under review uses this version.", "STALE_UPSTREAM_VERSION")
  docx <- web_dossier_docx(con, settings, actor, j$project_id, x)
  run <- if (identical(operation, "build_r38_dossier")) web_dossier_r38_execute else web_dossier_r39_execute
  run(con, settings, actor, j$project_id, canonical_id, vid, job_id, work, engine_id, x, docx)
}
