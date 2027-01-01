# Development-only Web source overlay for a previously hash-pinned scientific engine.
# The canonical engine-source-manifest.json remains IDENTICAL and defines the
# registered scientific engine identity. Approved Web-only replacements have
# their own immutable SHA-256 declarations and NEVER exempt R/, config/, renv
# or other scientific files from baseline verification.
web_approved_dev_overlay <- function(settings, manifest_file, manifest) {
  path <- file.path(settings$engine_root, "web/docs/approved-web-overlay.json")
  if (!file.exists(path)) return(list())
  web_assert(identical(as.character(settings$mode), "development"),
    "A development Web overlay cannot be used in release/production mode.", "SYSTEM_FAILED")
  overlay <- tryCatch(jsonlite::read_json(path, simplifyVector = FALSE),
    error = function(e) NULL)
  web_assert(is.list(overlay) &&
    identical(overlay$schema_version, "SRMA_WEB_DEV_OVERLAY_V1") &&
    identical(overlay$release_label, "RC28.19_PDF_DISCOVERY_SIMPLE_UI") &&
    identical(overlay$base_manifest_sha256,
      digest::digest(file = manifest_file, algo = "sha256")),
    "The approved development Web overlay does not match the frozen baseline.",
    "SYSTEM_FAILED")
  baseline_allowed <- c("web/adapter/evidence.R", "web/R/evidence.R", "web/ui/evidence.R", "web/R/service.R")
  # Approved, hash-pinned Web-only Analysis modules. No R/, renv or
  # scientific configuration entries are allowed by this extension.
  analysis_allowed <- c("web/ui/app.R", "web/ui/synthesis_nav.R",
    "web/R/narrative_analysis.R", "web/R/narrative_source_review.R",
    "web/ui/narrative_source_review.R", "web/R/narrative_batch_review.R",
    "web/ui/narrative_batch_review.R", "web/R/narrative_pdf_numbers.R",
    "web/R/manuscript.R", "web/R/manuscript_render.R", "web/R/manuscript_revision.R", "web/R/statistical_methods.R",
    "web/ui/manuscript.R", "web/adapter/manuscript.R")
  allowed <- c(baseline_allowed, "web/R/adapter.R", "web/adapter/pdf_results.R", "web/adapter/free_pdfs.R",
    analysis_allowed)
  files <- overlay$files
  web_assert(is.list(files) && !is.null(names(files)) &&
    identical(sort(names(files)), sort(allowed)) &&
    all(baseline_allowed %in% names(manifest)) &&
    !("web/R/adapter.R" %in% names(manifest)) &&
    !("web/adapter/pdf_results.R" %in% names(manifest)) &&
    !("web/adapter/free_pdfs.R" %in% names(manifest)),
    "The Web overlay has unapproved or missing source entries.", "SYSTEM_FAILED")
  for (p in allowed) {
    sha <- files[[p]]
    web_assert(is.character(sha) && length(sha) == 1L &&
      !is.na(sha) && grepl("^[0-9a-f]{64}$", sha) &&
      (is.null(manifest[[p]]) || !identical(sha, manifest[[p]])),
      "The Web overlay contains an invalid or non-replacement hash.", "SYSTEM_FAILED")
  }
  files
}

web_register_engine <- function(con, settings) {
  baseline <- jsonlite::read_json(file.path(settings$engine_root, "web/docs/engine-baseline.json"))
  manifest_file <- file.path(settings$engine_root, "web/docs/engine-source-manifest.json")
  manifest <- jsonlite::read_json(manifest_file, simplifyVector = FALSE)
  overlay <- web_approved_dev_overlay(settings, manifest_file, manifest)
  for (p in names(manifest)) {
    expected <- if (p %in% names(overlay)) overlay[[p]] else manifest[[p]]
    web_assert(file.exists(file.path(settings$engine_root, p)) &&
      identical(web_sha(file.path(settings$engine_root, p)), expected),
      "The scientific source or approved Web overlay differs from its hash-pinned baseline.",
      "SYSTEM_FAILED")
  }
  # Also pin Web adapter modules absent from the historical manifest.
  for (p in setdiff(names(overlay), names(manifest))) {
    web_assert(file.exists(file.path(settings$engine_root, p)) &&
      identical(web_sha(file.path(settings$engine_root, p)), overlay[[p]]),
      "The supplemental approved Web source failed hash verification.",
      "SYSTEM_FAILED")
  }
  # Preserve the original, already-registered scientific engine ID and its
  # original manifest_json. Do NOT rewrite historical engine or job records.
  hash <- digest::digest(as.character(web_json(manifest)), algo = "sha256", serialize = FALSE)
  id <- paste0("snapshot-", substr(hash, 1, 16))
  if (!nrow(web_query(con, "SELECT id FROM engine_releases WHERE id=?id", id = id)))
    web_exec(con, "INSERT INTO engine_releases VALUES(?id,?commit,?hash,?manifest,?now)",
      id = id, commit = baseline$commit, hash = hash, manifest = as.character(web_json(manifest)), now = web_now())
  id
}
web_local_identity <- function(con) {
  # Explicit development bootstrap only. Never called by a browser request.
  web_tx(con, function() {
    if (!nrow(DBI::dbGetQuery(con, "SELECT id FROM app_users WHERE id='local-researcher'")))
      DBI::dbExecute(con, "INSERT INTO app_users VALUES('local-researcher','Local researcher')")
    if (!nrow(DBI::dbGetQuery(con, "SELECT id FROM workspaces WHERE id='local-workspace'")))
      DBI::dbExecute(con, "INSERT INTO workspaces VALUES('local-workspace','Local workspace')")
    if (!nrow(DBI::dbGetQuery(con, "SELECT user_id FROM workspace_members WHERE workspace_id='local-workspace' AND user_id='local-researcher'")))
      DBI::dbExecute(con, "INSERT INTO workspace_members VALUES('local-workspace','local-researcher')")
  })
}

web_create_seed_review <- function(con, settings, actor, workspace_id, topic, title = "", canonical_id) {
  web_assert(
    nrow(web_query(
      con,
      "SELECT user_id FROM workspace_members WHERE workspace_id=?w AND user_id=?u",
      w = workspace_id,
      u = actor
    )) == 1L,
    "This workspace is not accessible."
  )

  web_assert(
    is.character(topic) && length(topic) == 1L && !is.na(topic) &&
      nzchar(trimws(topic)) && nchar(topic) <= 10000L,
    "Enter the research topic or question before creating the review."
  )
  web_assert(
    is.character(title) && length(title) == 1L && !is.na(title) &&
      nchar(title) <= 1000L,
    "The optional review title is too long."
  )
  web_assert(
    is.character(canonical_id) && length(canonical_id) == 1L &&
      !is.na(canonical_id) && grepl("^[A-Za-z0-9_-]+$", canonical_id) &&
      nchar(canonical_id) <= 128L,
    "Use only letters, numbers, hyphens or underscores for the project identifier."
  )

  topic <- trimws(topic)
  title <- trimws(title)
  canonical_id <- trimws(canonical_id)
  display_title <- if (nzchar(title)) title else topic
  engine <- web_register_engine(con, settings)

  existing <- web_query(
    con,
    "SELECT id,deleted_at FROM projects WHERE workspace_id=?w AND canonical_id=?c",
    w = workspace_id,
    c = canonical_id
  )
  web_assert(
    !nrow(existing),
    "This project identifier is already in use. Use a different identifier."
  )

  project_id <- web_id()
  version_id <- web_id()
  relative <- file.path("snapshots", version_id)
  target <- file.path(settings$data_root, relative)
  seed_file <- file.path(target, "config", "project_seed.yml")

  dir.create(dirname(seed_file), recursive = TRUE, showWarnings = FALSE, mode = "0700")
  seed_fields <- list(
    topic = topic,
    project_id = canonical_id
  )
  if (nzchar(title)) seed_fields$title <- title
  yaml::write_yaml(list(project_seed = seed_fields), seed_file)
  web_no_file_secrets(seed_file, settings$engine_root)
  seed_hash <- web_sha(seed_file)
  manifest <- setNames(list(seed_hash), "config/project_seed.yml")

  web_tx(con, function() {
    web_exec(
      con,
      "INSERT INTO projects(id,workspace_id,canonical_id,title,created_at) VALUES(?id,?w,?c,?t,?now)",
      id = project_id,
      w = workspace_id,
      c = canonical_id,
      t = display_title,
      now = web_now()
    )
    web_exec(
      con,
      "INSERT INTO project_versions VALUES(?id,?p,1,?hash,?locator,?manifest,?now)",
      id = version_id,
      p = project_id,
      hash = seed_hash,
      locator = relative,
      manifest = as.character(web_json(manifest)),
      now = web_now()
    )
    project <- web_authorize(con, actor, project_id)
    web_audit(
      con,
      project,
      "PROJECT_SEED_CREATED",
      version_id,
      actor,
      list(
        engine_release = engine,
        source = "CANONICAL_PROJECT_SEED",
        topic_sha256 = digest::digest(topic, algo = "sha256", serialize = FALSE)
      )
    )
    list(project_id = project_id, version_id = version_id)
  })
}
# Earlier review-setup decisions that still hold for a new version of the same review:
# - registration: a final status (Registered / Not registered) stays true; "in progress" is asked again;
# - configuration review: only when the plan and search concepts are byte-identical to an approved version.
web_carried_decisions <- function(con, project_id, manifest) {
  latest <- function(kind) web_query(con, paste("SELECT g.id,g.version_id,g.reviewer_id,g.rationale,pv.manifest_json FROM gates g",
    "JOIN project_versions pv ON pv.id=g.version_id WHERE g.project_id=?p AND g.gate_type=?k AND g.status='APPROVED'",
    "ORDER BY g.decided_at DESC, g.created_at DESC"), p = project_id, k = kind)
  out <- list()
  reg <- latest("protocol_registration")
  if (nrow(reg) && grepl("^Registration status: (Registered|Not registered)(\\n|$)", reg$rationale[[1L]])) out$protocol_registration <- as.list(reg[1L, ])
  keys <- c("config/project_config.yml", "config/search_terms.yml")
  # Concepts waiting for review are a new decision: the plan review is asked again.
  if (all(keys %in% names(manifest)) && !web_concept_draft_pending(manifest)) {
    cfg <- latest("configuration_human_review")
    same <- vapply(cfg$manifest_json, function(m) { m <- jsonlite::fromJSON(m)
      all(keys %in% names(m)) && identical(unname(unlist(m[keys])), unname(unlist(manifest[keys]))) }, logical(1))
    if (any(same)) out$configuration_human_review <- as.list(cfg[which(same)[1L], ])
  }
  out
}
web_import_project <- function(con, settings, actor, workspace_id, source_root, configuration_only = FALSE, draft_gates = FALSE, transaction = web_tx,
                               parent = NULL) {
  web_assert(nrow(web_query(con, "SELECT user_id FROM workspace_members WHERE workspace_id=?w AND user_id=?u", w = workspace_id, u = actor)) == 1L,
    "This workspace is not accessible.")
  engine <- web_register_engine(con, settings)
  # `parent`: the saved version this folder was copied from (evidence edits).
  # The folder is then a private working copy its caller deletes afterwards, so
  # its files are moved into the new version, not copied a second time.
  # Every file is still hashed where it is saved, and that hash is recorded.
  before <- NULL; info <- NULL
  if (!is.null(parent) && configuration_only) {
    row <- web_query(con, "SELECT manifest_json FROM project_versions WHERE id=?v", v = parent)
    web_assert(nrow(row) == 1L, "This project version is not available.")
    before <- web_parse(row$manifest_json); plan <- web_inspect_key(settings, source_root)
    info <- web_inspect_recall(plan, source_root)
  }
  if (is.null(info)) {
    info <- web_engine_inspect(settings, source_root, configuration_only)
    if (!is.null(before)) web_inspect_remember(plan, source_root, info)
  }
  version_id <- web_id()
  relative <- file.path("snapshots", version_id)
  target <- file.path(settings$data_root, relative)
  dir.create(target, recursive = TRUE, mode = "0700")
  kept <- FALSE; on.exit(if (!kept) unlink(target, recursive = TRUE), add = TRUE)
  manifest <- list()
  # Only canonical config + declared inputs enter an immutable version. Never copy .env.
  for (p in unlist(info$inputs, use.names = FALSE)) {
    source <- web_inside(file.path(source_root, p), source_root)
    dest <- web_inside(file.path(target, p), target, exists = FALSE)
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    moved <- !is.null(parent) && isTRUE(suppressWarnings(file.rename(source, dest)))
    web_assert(moved || file.copy(source, dest), "Project inputs could not be saved.", "SYSTEM_FAILED")
    # Hashes the saved copy and remembers it, so opening the new version does
    # not hash the same unchanged files again.
    sha <- web_saved_sha(dest)
    expected <- if (!is.null(info$manifest)) info$manifest[[p]] else if (moved || identical(sha, before[[p]])) sha else web_sha(source)
    web_assert(identical(sha, expected), "Project input changed during import; import it again.")
    web_no_file_secrets(dest, settings$engine_root, sha)
    manifest[[p]] <- sha
  }
  if (is.null(info$manifest)) {
    web_assert(identical(web_inspect_key(settings, target), plan), "Project input changed during import; import it again.")
    info$manifest <- manifest
  }
  kept <- TRUE
  transaction(con, function() {
    existing <- web_query(con, "SELECT * FROM projects WHERE workspace_id=?w AND canonical_id=?c", w = workspace_id, c = info$project_id)
    if (nrow(existing) && !is.na(existing$deleted_at[[1L]]) && nzchar(existing$deleted_at[[1L]])) {
      web_error("VALIDATION_FAILED", "This project identifier belongs to a deleted review. Use a new project identifier for a new review.")
    }
    if (!nrow(existing)) {
      project_id <- web_id()
      web_exec(con, "INSERT INTO projects(id,workspace_id,canonical_id,title,created_at) VALUES(?id,?w,?c,?t,?now)", id = project_id,
        w = workspace_id, c = info$project_id, t = info$title, now = web_now())
    } else project_id <- existing$id
    # Serialize version allocation on PostgreSQL as well as SQLite BEGIN IMMEDIATE.
    web_exec(con, "UPDATE projects SET title=?t WHERE id=?p", t = info$title, p = project_id)
    n <- web_query(con, "SELECT COALESCE(MAX(version),0)+1 AS n FROM project_versions WHERE project_id=?p", p = project_id)$n
    web_exec(con, "INSERT INTO project_versions VALUES(?id,?p,?n,?hash,?locator,?manifest,?now)",
      id = version_id, p = project_id, n = n, hash = info$manifest[["config/project_config.yml"]],
      locator = relative, manifest = as.character(web_json(info$manifest)), now = web_now())
    project <- web_authorize(con, actor, project_id)
    web_audit(con, project, "PROJECT_VERSION_IMPORTED", version_id, actor, list(version = n, engine_release = engine))
    if (draft_gates) {
      carried <- web_carried_decisions(con, project_id, info$manifest)
      for (op in c("generate_search", "retrieve_pubmed"))
      for (kind in c("protocol_registration", "configuration_human_review")) {
        gate <- web_id(); prior <- carried[[kind]]
        if (is.null(prior)) {
          web_exec(con, "INSERT INTO gates(id,project_id,workspace_id,version_id,gate_type,required_operation,status,created_at) VALUES(?id,?p,?w,?v,?k,?o,'PENDING',?now)",
            id = gate, p = project_id, w = workspace_id, v = version_id, k = kind, o = op, now = web_now())
          web_audit(con, project, "GATE_REQUIRED", gate, actor)
        } else {
          # Minimal Human Decisions: an unchanged decision is carried forward, not asked again.
          web_exec(con, paste("INSERT INTO gates(id,project_id,workspace_id,version_id,gate_type,required_operation,status,decision,reviewer_id,decided_at,rationale,created_at)",
            "VALUES(?id,?p,?w,?v,?k,?o,'APPROVED','APPROVED',?u,?now,?r,?now)"),
            id = gate, p = project_id, w = workspace_id, v = version_id, k = kind, o = op, u = prior$reviewer_id, now = web_now(), r = prior$rationale)
          web_audit(con, project, "GATE_CARRIED_FORWARD", gate, actor, list(source_gate = prior$id, source_version = prior$version_id))
        }
      }
    }
    list(project_id = project_id, version_id = version_id)
  })
}
web_submit <- function(con, settings, actor, project_id, version_id, operation = "validate_search", idempotency_key = web_id(), payload = list()) {
  project <- web_authorize(con, actor, project_id)
  reg <- web_registry()[[operation]]
  if (identical(operation,"recommend_screening"))
    version_id <- web_b2_auto_policy_version(con,settings,actor,project_id,version_id)
  web_b2_guard(con,settings,actor,project_id,version_id,operation)
  web_c1_guard(con,settings,actor,project_id,version_id,operation)
  web_c2_guard(con,settings,actor,project_id,version_id,operation)
  web_c3_guard(con,settings,actor,project_id,version_id,operation)
  web_pipeline_prerequisites(settings, operation)
  if (identical(operation, "prepare_prospero")) {
    pending_config <- web_query(con,
      "SELECT id FROM gates WHERE project_id=?p AND version_id=?v AND gate_type='configuration_human_review' AND status<>'APPROVED'",
      p = project_id, v = version_id)
    web_assert(!nrow(pending_config),
      "Complete the review-configuration Human Gate before preparing the PROSPERO registration.",
      "USER_ACTION_REQUIRED")
  }
  web_require_activated(con,project_id,version_id,operation)
  web_assert(!is.null(reg) && length(payload) == 0L, "This operation is not enabled in this release.")
  web_assert(isTRUE(reg$enabled), if (!is.null(reg$blocked_reason)) reg$blocked_reason else "This operation is not enabled in this release.")
  web_assert(is.character(idempotency_key) && length(idempotency_key) == 1L && nzchar(idempotency_key) && nchar(idempotency_key) <= 128L, "Invalid request identifier.")
  if (operation == "validate_database_inputs") web_science_settings(settings)
  engine <- web_register_engine(con, settings)
  followup_key<-web_qc_followup_job_key(version_id,operation)
  web_tx(con, function() {
    web_exec(con, "UPDATE projects SET title=title WHERE id=?p", p = project_id)
    web_assert(nrow(web_query(con, "SELECT id FROM project_versions WHERE id=?v AND project_id=?p", v = version_id, p = project_id)) == 1L,
      "This project version is not available.")
    existing <- web_query(con,paste0("SELECT id FROM jobs WHERE project_id=?p AND version_id=?v AND operation=?o ",
      "AND (idempotency_key=?k OR state IN ('QUEUED','RUNNING') OR ",
      "(?f<>'' AND state='COMPLETE' AND (idempotency_key=?f OR ?k=?f))) ORDER BY created_at LIMIT 1"),
      p=project_id,v=version_id,o=operation,k=idempotency_key,f=followup_key)
    if (nrow(existing)) return(existing$id)
    sources <- web_pipeline_sources(con,project_id,version_id,operation)
    blocked <- web_gate_open(con, project_id, version_id, operation)
    state <- if (blocked) "USER_ACTION_REQUIRED" else "QUEUED"
    id <- web_id()
    web_exec(con, "INSERT INTO jobs(id,project_id,version_id,engine_id,operation,idempotency_key,state,message,progress,created_at,updated_at) VALUES(?id,?p,?v,?e,?o,?k,?s,?m,0,?now,?now)",
      id = id, p = project_id, v = version_id, e = engine, o = operation, k = idempotency_key, s = state,
      m = if (blocked) "Human review is required before this step can continue." else paste0("Waiting: ", reg$label, "…"), now = web_now())
    for(source in sources) web_exec(con,"INSERT INTO job_sources VALUES(?j,?p,?v,?s)",j=id,p=project_id,v=version_id,s=source)
    web_audit(con, project, paste0("JOB_", state), id, actor)
    id
  })
}
web_require_gate <- function(con, actor, project_id, version_id, gate_type, operation, artifact_id = NA_character_) {
  project <- web_authorize(con, actor, project_id)
  web_tx(con, function() {
    web_exec(con, "UPDATE projects SET title=title WHERE id=?p", p = project_id)
    web_assert(!nrow(web_query(con, "SELECT id FROM jobs WHERE project_id=?p AND state='RUNNING'", p = project_id)),
      "Wait for the current check to finish before recording a new review requirement.")
    id <- web_id()
    web_exec(con, "INSERT INTO gates(id,project_id,workspace_id,version_id,gate_type,required_operation,status,artifact_id,created_at) VALUES(?id,?p,?w,?v,?g,?o,'PENDING',?a,?now)",
      id = id, p = project_id, w = project$workspace_id, v = version_id, g = gate_type, o = operation, a = artifact_id, now = web_now())
    web_audit(con, project, "GATE_REQUIRED", id, actor)
    id
  })
}
web_decide_gate <- function(con, actor, project_id, gate_id, decision, rationale = "") {
  project <- web_authorize(con, actor, project_id)
  web_assert(decision %in% c("APPROVED", "REJECTED"), "A human review decision is required.")
  # Every human decision carries its reason, whichever screen records it.
  web_assert(is.character(rationale) && length(rationale) == 1L && !is.na(rationale) && nzchar(trimws(rationale)),
    "Give the reason for this decision.")
  gate<-web_query(con,"SELECT gate_type FROM gates WHERE id=?g AND project_id=?p",g=gate_id,p=project_id)
  if(nrow(gate)&&startsWith(gate$gate_type,"b2_"))web_assert(is.character(rationale)&&length(rationale)==1L&&!is.na(rationale)&&nzchar(trimws(rationale)),"Provide a rationale for this explicit evidence approval.")
  if(nrow(gate)&&gate$gate_type %in% c("analysis_plan","analysis_results")) {
    a<-web_query(con,"SELECT a.* FROM analysis_versions a JOIN gates g ON g.version_id=a.version_id WHERE g.id=?g AND a.project_id=?p",g=gate_id,p=project_id)
    web_assert(nrow(a)==1L&&nzchar(trimws(rationale)),"Explicit analysis review rationale is required.")
    web_c1_current(con,project_id,a$evidence_version_id)
    web_assert(a$stage==if(gate$gate_type=="analysis_plan")"PLAN" else "RESULT","This gate does not match the analysis stage.")
  }
  if(nrow(gate)&&gate$gate_type %in% c("nma_plan","nma_results")) {
    a<-web_query(con,"SELECT n.* FROM nma_versions n JOIN gates g ON g.version_id=n.version_id WHERE g.id=?g AND n.project_id=?p",g=gate_id,p=project_id)
    web_assert(nrow(a)==1L&&is.character(rationale)&&length(rationale)==1L&&!is.na(rationale)&&nzchar(trimws(rationale)),"Give a reason for this network analysis decision.")
    web_c1_current(con,project_id,a$evidence_version_id)
    web_assert(a$stage==if(gate$gate_type=="nma_plan")"PLAN" else "RESULT","This approval does not match the network analysis stage.")
  }
  if(nrow(gate)&&gate$gate_type %in% c("manuscript_plan","manuscript_review")) {
    m<-web_query(con,"SELECT m.* FROM manuscript_versions m JOIN gates g ON g.version_id=m.version_id WHERE g.id=?g AND m.project_id=?p",g=gate_id,p=project_id)
    web_assert(nrow(m)==1&&nzchar(trimws(rationale)),"Explicit manuscript review rationale required.")
    # Full source guards run in prepare/approve; direct gate action never creates APPROVED manuscripts.
    web_c1_current(con,project_id,m$evidence_version_id)
  }
  web_assert(gate$gate_type!="final_qc","Use the Final QC review screen; generic gate approval cannot bypass checks.")
  web_tx(con, function() {
    count <- web_exec(con, "UPDATE gates SET status=?d,decision=?d,reviewer_id=?u,decided_at=?now,rationale=?r WHERE id=?g AND project_id=?p AND status='PENDING'",
      d = decision, u = actor, now = web_now(), r = rationale, g = gate_id, p = project_id)
    web_assert(count == 1L, "This review is unavailable or already decided.")
    web_audit(con, project, "GATE_DECIDED", gate_id, actor, list(decision = decision, rationale = rationale))
  })
}
web_retry <- function(con, settings, actor, project_id, job_id) {
  project <- web_authorize(con, actor, project_id)
  prior <- web_query(con,"SELECT id,version_id,operation,state FROM jobs WHERE id=?id AND project_id=?p",id=job_id,p=project_id)
  if (nrow(prior)==1L && identical(as.character(prior$operation),"recommend_screening") &&
      prior$state %in% c("FAILED","USER_ACTION_REQUIRED")) {
    current <- web_version_root(con,settings,actor,project_id,as.character(prior$version_id))
    if (!("config/agent_screening.yml" %in% names(current$manifest))) {
      # Route legacy retry through ordinary policy revision and job creation.
      # No historical job state is overwritten or concealed.
      return(web_submit(con,settings,actor,project_id,
        as.character(prior$version_id),"recommend_screening",
        idempotency_key=paste0("legacy-resume-",job_id)))
    }
  }
  web_tx(con, function() {
    web_exec(con, "UPDATE projects SET title=title WHERE id=?p", p = project_id)
    j <- web_query(con, "SELECT * FROM jobs WHERE id=?id AND project_id=?p", id = job_id, p = project_id)
    web_assert(nrow(j) == 1L && j$state %in% c("FAILED", "USER_ACTION_REQUIRED"), "This request cannot be retried.")
    web_assert(isTRUE(web_registry()[[j$operation]]$replay_safe) && j$attempts < settings$max_attempts,
      "Import a corrected version or ask the operator to inspect this request.")
    if (j$state == "FAILED") {
      result <- web_parse(j$result_json)
      web_assert(result$error_code %in% c("SYSTEM_FAILED", "DEPENDENCY_FAILED"), "Import corrected inputs as a new version before running this check again.")
    }
    web_assert(!web_gate_open(con, project_id, j$version_id, j$operation), "Human review is still required.", "USER_ACTION_REQUIRED")
    web_exec(con, "UPDATE jobs SET state='QUEUED',progress=0,message='Waiting to retry search checks…',worker_token=NULL,updated_at=?now WHERE id=?id", now = web_now(), id = job_id)
    web_audit(con, project, "JOB_RETRY_REQUESTED", job_id, actor)
  })
}
web_cancel <- function(con, actor, project_id, job_id) {
  project <- web_authorize(con, actor, project_id)
  web_tx(con, function() {
    count <- web_exec(con, "UPDATE jobs SET state='CANCELLED',message='Request cancelled.',updated_at=?now WHERE id=?id AND project_id=?p AND state='QUEUED'", now = web_now(), id = job_id, p = project_id)
    web_assert(count == 1L, "Only a waiting request can be cancelled.")
    web_audit(con, project, "JOB_CANCELLED", job_id, actor)
  })
}
web_prospero_status <- function(con, actor, project_id, version_id = NULL) {
  web_authorize(con, actor, project_id)
  if (is.null(version_id) || !is.character(version_id) || length(version_id) != 1L || !nzchar(version_id)) {
    return(list(state = "NOT_STARTED", message = "PROSPERO preparation has not been started for this saved version."))
  }
  job <- web_query(con,
    "SELECT id,state,message,progress,result_json,created_at FROM jobs WHERE project_id=?p AND version_id=?v AND operation='prepare_prospero' ORDER BY created_at DESC LIMIT 1",
    p = project_id, v = version_id)
  if (!nrow(job)) return(list(state = "NOT_STARTED", message = "PROSPERO preparation has not been started for this saved version."))
  result <- if (!is.na(job$result_json[[1]]) && nzchar(job$result_json[[1]])) tryCatch(web_parse(job$result_json[[1]]), error = function(e) NULL) else NULL
  artifacts <- web_query(con,
    "SELECT id,logical_name,artifact_type,created_at FROM artifacts WHERE project_id=?p AND version_id=?v AND job_id=?j AND status='AVAILABLE' ORDER BY created_at",
    p = project_id, v = version_id, j = job$id[[1]])
  draft <- artifacts[artifacts$artifact_type == "prospero_draft", , drop = FALSE]
  provenance <- if (is.list(result) && is.list(result$provenance)) result$provenance$prospero else NULL
  list(
    job_id = job$id[[1]], state = job$state[[1]], message = job$message[[1]],
    progress = job$progress[[1]], created_at = job$created_at[[1]],
    counts = if (is.list(provenance)) provenance$counts else NULL,
    user_required = if (is.list(provenance)) provenance$user_required else NULL,
    llm_status = if (is.list(provenance)) provenance$llm_status else NULL,
    draft_artifact_id = if (nrow(draft)) draft$id[[1]] else NULL,
    draft_name = if (nrow(draft)) draft$logical_name[[1]] else NULL
  )
}

web_delete_project <- function(con, actor, project_id, confirmation) {
  project <- web_authorize(con, actor, project_id)
  web_assert(is.character(confirmation) && length(confirmation) == 1L && identical(trimws(confirmation), "DELETE"),
    "Type DELETE exactly to confirm deletion of this review.")
  active <- web_query(con,
    "SELECT id,state FROM jobs WHERE project_id=?p AND state IN ('QUEUED','RUNNING') LIMIT 1",
    p = project_id)
  web_assert(!nrow(active),
    "Wait for the current background task to finish before archiving this review.",
    "USER_ACTION_REQUIRED")
  web_tx(con, function() {
    current <- web_query(con, "SELECT id,title,canonical_id,deleted_at FROM projects WHERE id=?p", p = project_id)
    web_assert(nrow(current) == 1L && (is.na(current$deleted_at[[1L]]) || !nzchar(current$deleted_at[[1L]])),
      "This review is already archived or unavailable.")
    web_audit(con, project, "PROJECT_DELETED", project_id, actor,
      list(title = current$title[[1L]], canonical_id = current$canonical_id[[1L]], retention = "audit_preserved"))
    count <- web_exec(con,
      "UPDATE projects SET deleted_at=?now,deleted_by=?u WHERE id=?p AND deleted_at IS NULL",
      now = web_now(), u = actor, p = project_id)
    web_assert(count == 1L, "This review is already archived or unavailable.")
    list(project_id = project_id, title = current$title[[1L]], deleted = TRUE)
  })
}

# A running job's latest progress from the engine (progress.json next to its
# result, written by srma_report_progress). Read only for RUNNING jobs, only
# inside this job's own folder, and only when it is ahead of the saved value.
web_job_sidecar_progress <- function(settings, jobs, locators) {
  if (is.null(settings) || !nrow(jobs)) return(jobs)
  for (i in which(jobs$state == "RUNNING")) {
    loc <- locators[[i]]
    if (is.na(loc) || !grepl("^jobs/[A-Za-z0-9_-]+/[A-Za-z0-9_-]+$", loc)) next
    file <- file.path(settings$data_root, loc, "engine", "progress.json")
    if (!file.exists(file)) next
    x <- tryCatch(jsonlite::read_json(file, simplifyVector = TRUE), error = function(e) NULL)
    pct <- suppressWarnings(as.numeric(x$percent))
    msg <- x$message
    if (length(pct) != 1L || is.na(pct) || !is.character(msg) || length(msg) != 1L) next
    pct <- max(0, min(99, pct))
    saved <- suppressWarnings(as.numeric(jobs$progress[[i]]))
    if (!is.na(saved) && pct <= saved) next
    jobs$progress[[i]] <- as.integer(pct)
    jobs$message[[i]] <- paste0(gsub("[[:cntrl:]]", " ", substr(msg, 1L, 200L)), "\u2026")
  }
  jobs
}

# Record counts of finished PubMed retrievals, read from each job's stored
# download report (integrity-checked). A report that cannot be read or parsed
# gives no row, so the screen simply shows no count.
web_pubmed_counts <- function(con, settings, project_id) {
  empty <- data.frame(job_id = character(), version_id = character(),
    searched = integer(), retrieved = integer(), stringsAsFactors = FALSE)
  if (is.null(settings)) return(empty)
  a <- web_query(con, paste0(
    "SELECT a.job_id,j.version_id,a.storage_locator,a.checksum FROM artifacts a ",
    "JOIN jobs j ON j.id=a.job_id AND j.project_id=a.project_id ",
    "WHERE a.project_id=?p AND a.status='AVAILABLE' AND j.operation='retrieve_pubmed' ",
    "AND j.state='COMPLETE' AND a.logical_name LIKE '%\\_download\\_report.txt' ESCAPE '\\'"), p = project_id)
  if (!nrow(a)) return(empty)
  store <- web_store(settings)
  rows <- lapply(seq_len(nrow(a)), function(i) {
    path <- tryCatch(store$get(a$storage_locator[[i]], a$checksum[[i]]), error = function(e) NULL)
    if (is.null(path)) return(NULL)
    lines <- tryCatch(readLines(path, n = 200L, warn = FALSE, encoding = "UTF-8"), error = function(e) character())
    count_of <- function(label) {
      hit <- grep(paste0("^", label, ": *[0-9]+ *$"), lines, value = TRUE)
      if (length(hit) != 1L) return(NA_integer_)
      as.integer(sub(".*: *([0-9]+) *$", "\\1", hit))
    }
    searched <- count_of("Pre-download PubMed count")
    retrieved <- count_of("Parsed unique PMID records")
    if (is.na(retrieved)) return(NULL)
    data.frame(job_id = a$job_id[[i]], version_id = a$version_id[[i]],
      searched = searched, retrieved = retrieved, stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows)) do.call(rbind, rows) else empty
}

web_view <- function(con, actor, project_id, settings = NULL) {
  p <- web_authorize(con, actor, project_id)
  versions <- web_query(con, paste0(
    "SELECT pv.id,pv.version,pv.created_at,",
    "CASE WHEN pv.manifest_json LIKE '%config/project_seed.yml%' ",
    "AND pv.manifest_json NOT LIKE '%config/project_config.yml%' THEN 'SEED' ELSE 'CANONICAL' END AS kind,",
    "COALESCE(vo.kind,'') AS origin_kind,",
    "COALESCE(ev.stage,'') AS evidence_stage,COALESCE(ev.parent_version_id,'') AS evidence_parent,COALESCE(av.stage,'') AS analysis_stage,",
    "COALESCE(mv.stage,'') AS manuscript_stage,COALESCE(nv.stage,'') AS nma_stage ",
    "FROM project_versions pv LEFT JOIN version_origins vo ON vo.version_id=pv.id ",
    "LEFT JOIN evidence_versions ev ON ev.version_id=pv.id ",
    "LEFT JOIN analysis_versions av ON av.version_id=pv.id ",
    "LEFT JOIN manuscript_versions mv ON mv.version_id=pv.id ",
    "LEFT JOIN nma_versions nv ON nv.version_id=pv.id ",
    "WHERE pv.project_id=?p ORDER BY pv.version DESC"
  ), p = project_id)
  versions$label <- web_version_label(versions)
  # A version saved from an approved plan without changing it (a database
  # export upload) carries the plan approval; its source is the version it was
  # saved from, so its page can show the searches and retrieval done there.
  cfg_gates <- web_query(con, "SELECT version_id,status FROM gates WHERE project_id=?p AND gate_type='configuration_human_review'", p = project_id)
  versions$plan_approved <- vapply(seq_len(nrow(versions)), function(i) {
    st <- cfg_gates$status[cfg_gates$version_id == versions$id[[i]]]
    identical(versions$kind[[i]], "CANONICAL") && !identical(versions$origin_kind[[i]], "MANUAL_DRAFT") &&
      length(st) > 0L && all(st == "APPROVED")
  }, logical(1))
  uploads <- web_query(con, "SELECT object_id,detail_json FROM audit_events WHERE project_id=?p AND event_type='DATABASE_EXPORT_UPLOADED'", p = project_id)
  src <- vapply(uploads$detail_json, function(d) {
    v <- tryCatch(web_parse(d)$source_version, error = function(e) NULL)
    if (is.character(v) && length(v) == 1L) v else ""
  }, character(1), USE.NAMES = FALSE)
  versions$source_version <- rep("", nrow(versions))
  hit <- match(versions$id, uploads$object_id)
  versions$source_version[!is.na(hit)] <- src[hit[!is.na(hit)]]
  jobs <- web_query(con, "SELECT id,version_id,operation,state,message,progress,created_at,diagnostic_locator FROM jobs WHERE project_id=?p ORDER BY created_at DESC", p = project_id)
  jobs <- web_job_sidecar_progress(settings, jobs, as.character(jobs$diagnostic_locator))
  jobs$diagnostic_locator <- NULL
  # The kind of failure lets the screen say what to do next.
  jobs$error_code <- rep("", nrow(jobs))
  failed <- web_query(con, "SELECT id,result_json FROM jobs WHERE project_id=?p AND state IN ('FAILED','USER_ACTION_REQUIRED')", p = project_id)
  if (nrow(failed)) {
    code <- sub('.*"error_code"[[:space:]]*:[[:space:]]*"([A-Z_]+)".*', "\\1", as.character(failed$result_json))
    code[is.na(failed$result_json) | !grepl("^[A-Z_]+$", code)] <- ""
    jobs$error_code[match(failed$id, jobs$id)] <- code
  }
  prep_versions <- unique(jobs$version_id[jobs$operation == "prepare_prospero"])
  prep_versions <- prep_versions[!is.na(prep_versions) & nzchar(prep_versions)]
  prospero <- if (length(prep_versions)) setNames(
    lapply(prep_versions, function(v) web_prospero_status(con, actor, project_id, v)),
    prep_versions
  ) else list()
  list(project = p[, c("id", "title"), drop = FALSE],
    gates = web_query(con, paste0(
      "SELECT g.id,g.gate_type,g.required_operation,g.status,g.decision,g.version_id,",
      "g.reviewer_id,u.display_name AS reviewer_name,g.decided_at,g.rationale,g.created_at ",
      "FROM gates g LEFT JOIN app_users u ON u.id=g.reviewer_id ",
      "WHERE g.project_id=?p ORDER BY g.created_at DESC"), p = project_id),
    versions = versions,
    jobs = jobs,
    artifacts = web_query(con, "SELECT id,logical_name,version,approval_state,created_at,job_id FROM artifacts WHERE project_id=?p AND status='AVAILABLE' ORDER BY created_at DESC", p = project_id),
    prospero = prospero,
    pubmed_counts = web_pubmed_counts(con, settings, project_id),
    progress = web_project_progress(con, project_id))
}

# Plain-language version names for every screen, e.g.
# "Version 12 · Study data ready · 2026-11-21". Single source of truth.
web_version_label <- function(versions) {
  if (!nrow(versions)) return(character())
  col <- function(name) if (name %in% names(versions)) as.character(versions[[name]]) else rep("", nrow(versions))
  pick <- function(value, map) ifelse(!is.na(value) & value %in% names(map), map[value], "")
  evidence <- pick(col("evidence_stage"), c(INPUT = "Studies imported", SCREENING = "Screening",
    FULLTEXT = "Full-text review", INCLUDED = "Studies included", EXTRACTION = "Data extraction",
    VERIFIED = "Data verified", ROB = "Risk of bias", READY = "Study data ready"))
  analysis <- pick(col("analysis_stage"), c(PLAN = "Analysis plan", RESULT = "Analysis results",
    APPROVED = "Approved results"))
  network <- pick(col("nma_stage"), c(PLAN = "Network analysis plan", RESULT = "Network analysis results",
    APPROVED = "Approved network results"))
  manuscript <- pick(col("manuscript_stage"), c(PLAN = "Manuscript plan", DRAFT = "Manuscript draft",
    HUMAN_EDITED = "Edited manuscript", REVIEW_REQUIRED = "Manuscript for approval",
    APPROVED = "Approved manuscript"))
  origin <- pick(col("origin_kind"), c(ACTIVATED = "Approved review plan", MANUAL_DRAFT = "Review plan draft"))
  what <- ifelse(nzchar(manuscript), manuscript, ifelse(nzchar(network), network, ifelse(nzchar(analysis), analysis,
    ifelse(nzchar(evidence), evidence, ifelse(nzchar(origin), origin,
      ifelse(col("kind") == "SEED", "Research topic", "Review plan"))))))
  # Saved times are UTC; name the day as the researcher's computer sees it.
  created <- col("created_at")
  stamp <- as.POSIXct(sub("Z$", "", created), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
  date <- ifelse(is.na(stamp), substr(created, 1L, 10L), format(stamp, "%Y-%m-%d", tz = ""))
  paste0("Version ", col("version"), " · ", what, ifelse(nzchar(date), paste0(" · ", date), ""))
}

# Read-only summary of how far the review has validly progressed. Each stage
# counts as done only when it is bound to the current result of the stage
# before it, so a newer upstream version (e.g. re-verified evidence) moves the
# review back to the stage that must be redone. Decides nothing; display only.
web_project_progress <- function(con, project_id) {
  stages <- c("setup", "human_review", "studies", "analysis", "manuscript", "final_qc", "export")
  done <- setNames(rep(FALSE, length(stages)), stages)
  q <- function(sql, ...) web_query(con, sql, p = project_id, ...)
  canonical <- q(paste0(
    "SELECT id FROM project_versions WHERE project_id=?p AND NOT ",
    "(manifest_json LIKE '%config/project_seed.yml%' AND manifest_json NOT LIKE '%config/project_config.yml%') ",
    "ORDER BY version DESC"))
  evidence_any <- q("SELECT version_id FROM evidence_versions WHERE project_id=?p")
  done[["setup"]] <- nrow(canonical) > 0L
  if (done[["setup"]]) {
    # The review plan is approved unless the latest plan still has an open approval.
    plan_open <- q(paste0(
      "SELECT id FROM gates WHERE project_id=?p AND version_id=?v ",
      "AND gate_type='configuration_human_review' AND status<>'APPROVED'"), v = canonical$id[[1L]])
    done[["human_review"]] <- nrow(plan_open) == 0L || nrow(evidence_any) > 0L
  }
  evidence <- q("SELECT version_id FROM evidence_versions WHERE project_id=?p AND stage='READY' ORDER BY created_at DESC")
  evidence_id <- if (nrow(evidence)) evidence$version_id[[1L]] else NA_character_
  done[["studies"]] <- done[["human_review"]] && !is.na(evidence_id)
  manuscript_id <- NA_character_
  if (done[["studies"]]) {
    analysis <- q(paste0(
      "SELECT version_id,created_at FROM analysis_versions WHERE project_id=?p AND stage='APPROVED' ",
      "AND evidence_version_id=?e ORDER BY created_at DESC"), e = evidence_id)
    done[["analysis"]] <- nrow(analysis) > 0L
  }
  if (done[["analysis"]]) {
    manuscript <- q(paste0(
      "SELECT version_id FROM manuscript_versions WHERE project_id=?p AND stage='APPROVED' ",
      "AND evidence_version_id=?e AND created_at>=?t ORDER BY created_at DESC"),
      e = evidence_id, t = analysis$created_at[[1L]])
    if (nrow(manuscript)) manuscript_id <- manuscript$version_id[[1L]]
    done[["manuscript"]] <- !is.na(manuscript_id)
  }
  if (done[["manuscript"]]) {
    qc <- q(paste0(
      "SELECT id FROM qc_versions WHERE project_id=?p AND version_id=?v AND status='PASSED' ",
      "ORDER BY created_at DESC"), v = manuscript_id)
    done[["final_qc"]] <- nrow(qc) > 0L
    if (done[["final_qc"]]) {
      package <- web_query(con, paste0(
        "SELECT id FROM release_packages WHERE project_id=?p AND qc_id IN (",
        "SELECT id FROM qc_versions WHERE project_id=?p AND version_id=?v AND status='PASSED')"),
        p = project_id, v = manuscript_id)
      done[["export"]] <- nrow(package) > 0L
    }
  }
  remaining <- stages[!done]
  list(stages = stages, done = as.list(done),
    current = if (length(remaining)) remaining[[1L]] else "complete",
    studies_started = nrow(evidence_any) > 0L,
    evidence_version_id = evidence_id, manuscript_version_id = manuscript_id)
}
