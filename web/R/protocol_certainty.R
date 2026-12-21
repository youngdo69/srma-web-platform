# Protocol amendments and GRADE certainty assessments.
#
# A review's scientific protocol (statistical-methods plan, certainty plan)
# normally lives in config$protocol and is approved with the review plan. Web
# reviews created without that block could never reach Final QC, and adding it
# later through the configuration editor restarts the whole evidence pipeline.
# A protocol amendment is an immutable, Human-approved record bound to the
# exact configuration hash it amends; it never changes earlier evidence, and
# its date, reason and retrospective status are reported in the manuscript
# (PRISMA 2020 item 24b/c). `web_protocol_effective()` is the single source of
# truth used by statistical methods, Final QC and manuscript plans.

web_pc_one <- function(x) {
  x <- as.character(unlist(x %||b2% "", use.names = FALSE))
  if (!length(x) || is.na(x[[1L]])) "" else trimws(x[[1L]])
}

web_pc_config_sha <- function(con, project_id, version_id) {
  row <- web_query(con, "SELECT manifest_json FROM project_versions WHERE project_id=?p AND id=?v",
    p = project_id, v = version_id)
  web_assert(nrow(row) == 1L, "This project version is not available.")
  sha <- web_parse(row$manifest_json[[1L]])[["config/project_config.yml"]]
  web_assert(is.character(sha) && length(sha) == 1L && grepl("^[0-9a-f]{64}$", sha),
    "The configuration of this version cannot be verified.", "SYSTEM_FAILED")
  sha
}

# Validate the protocol content an amendment may carry. Only the protocol
# sections consumed by the toolkit are accepted, so nothing else in the
# frozen configuration can be changed through this route.
web_protocol_validate <- function(protocol) {
  web_assert(is.list(protocol) && length(protocol) > 0L &&
    all(names(protocol) %in% c("statistical_methods", "certainty", "risk_of_bias", "registration", "summary")),
    "A protocol amendment may contain only: statistical_methods, certainty, risk_of_bias, registration, summary.",
    "VALIDATION_FAILED")
  sm <- protocol$statistical_methods
  if (!is.null(sm)) {
    web_assert(is.list(sm), "Invalid statistical-methods plan.", "VALIDATION_FAILED")
    for (g in names(sm$analyses %||b2% list())) {
      a <- sm$analyses[[g]]
      # A single-group review (e.g. prevalence) has no comparator to name.
      single <- is.list(a) && identical(web_pc_one(a$effect_direction), "SINGLE_GROUP")
      web_assert(is.list(a) && nzchar(web_pc_one(a$effect_direction)) && (single || nzchar(web_pc_one(a$reference_group))),
        paste0("Analysis plan '", g, "' needs effect_direction and reference_group."), "VALIDATION_FAILED")
    }
    if (!is.null(sm$narrative)) {
      n <- sm$narrative
      web_assert(nzchar(web_pc_one(n$comparison_method)) && nzchar(web_pc_one(n$rationale)) &&
        identical(web_pc_one(n$missing_data), "PRESERVE_UNREPORTED"),
        "The narrative plan needs comparison_method, rationale and missing_data = PRESERVE_UNREPORTED.",
        "VALIDATION_FAILED")
    }
  }
  ce <- protocol$certainty
  if (!is.null(ce)) web_assert(is.list(ce) && identical(web_pc_one(ce$framework), "GRADE"),
    "The certainty plan must name the GRADE framework.", "VALIDATION_FAILED")
  invisible(TRUE)
}

web_protocol_record_amendment <- function(con, settings, actor, project_id, version_id, protocol,
                                          reason, retrospective) {
  project <- web_authorize(con, actor, project_id)
  web_protocol_validate(protocol)
  reason <- web_pc_one(reason)
  web_assert(nchar(reason) >= 15L && nchar(reason) <= 4000L,
    "Give the reason for the amendment (15-4000 characters).", "VALIDATION_FAILED")
  web_assert(is.logical(retrospective) && length(retrospective) == 1L && !is.na(retrospective),
    "State whether the protocol is written retrospectively.", "VALIDATION_FAILED")
  sha <- web_pc_config_sha(con, project_id, version_id)
  cfg <- web_edit_configuration(con, settings, actor, project_id, version_id)
  web_assert(!(is.list(cfg$protocol) && length(cfg$protocol)),
    "This configuration already contains an approved protocol; amend it through the review plan.",
    "USER_ACTION_REQUIRED")
  content <- list(protocol = protocol)
  json <- as.character(jsonlite::toJSON(content, auto_unbox = TRUE, null = "null", digits = NA))
  id <- web_id()
  web_tx(con, function() {
    web_exec(con, paste("INSERT INTO protocol_amendments(id,project_id,source_version_id,config_sha256,",
      "content_json,content_sha256,retrospective,reason,actor_id,created_at)",
      "VALUES(?i,?p,?v,?c,?j,?h,?r,?why,?a,?now)"), i = id, p = project_id, v = version_id, c = sha,
      j = json, h = digest::digest(json, algo = "sha256", serialize = FALSE),
      r = as.integer(retrospective), why = reason, a = actor, now = web_now())
    web_audit(con, project, "PROTOCOL_AMENDMENT_APPROVED", id, actor,
      list(source_version = version_id, config_sha256 = sha, retrospective = retrospective))
  })
  list(id = id, project_id = project_id, version_id = version_id)
}

web_protocol_latest_amendment <- function(con, project_id, config_sha) {
  a <- web_query(con, paste("SELECT * FROM protocol_amendments WHERE project_id=?p AND config_sha256=?c",
    "ORDER BY created_at DESC LIMIT 1"), p = project_id, c = config_sha)
  if (!nrow(a)) return(NULL)
  json <- as.character(a$content_json[[1L]])
  web_assert(identical(digest::digest(json, algo = "sha256", serialize = FALSE), a$content_sha256[[1L]]),
    "A protocol amendment failed integrity verification.", "SYSTEM_FAILED")
  content <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  list(id = a$id[[1L]], protocol = content$protocol, reason = a$reason[[1L]],
    retrospective = identical(as.integer(a$retrospective[[1L]]), 1L),
    approved_at = a$created_at[[1L]], actor = a$actor_id[[1L]], sha256 = a$content_sha256[[1L]],
    config_sha256 = config_sha)
}

# Single source of truth for the effective protocol of a project version.
web_protocol_effective <- function(con, settings, actor, project_id, version_id) {
  cfg <- web_edit_configuration(con, settings, actor, project_id, version_id)
  if (is.list(cfg$protocol) && length(cfg$protocol))
    return(list(protocol = cfg$protocol, origin = "CONFIGURATION", amendment = NULL))
  amendment <- web_protocol_latest_amendment(con, project_id, web_pc_config_sha(con, project_id, version_id))
  if (is.null(amendment)) return(list(protocol = list(), origin = "NONE", amendment = NULL))
  list(protocol = amendment$protocol, origin = "AMENDMENT", amendment = amendment[setdiff(names(amendment), "protocol")])
}

# ------------------------------------------------------------------ GRADE --
web_grade_levels <- c("High", "Moderate", "Low", "Very low")
web_grade_domains <- c("risk_of_bias", "inconsistency", "indirectness", "imprecision", "publication_bias")

web_grade_compute <- function(start, downgrades) {
  s <- match(start, web_grade_levels)
  web_assert(!is.na(s) && start %in% c("High", "Low"), "Start certainty must be High (RCTs) or Low (observational).",
    "VALIDATION_FAILED")
  web_grade_levels[min(length(web_grade_levels), s + sum(downgrades))]
}

web_grade_validate_entry <- function(e) {
  web_assert(is.list(e) && nzchar(web_pc_one(e$analysis_version)) && nzchar(web_pc_one(e$outcome)),
    "Each GRADE row needs its approved analysis and outcome.", "VALIDATION_FAILED")
  d <- e$domains
  web_assert(is.list(d) && setequal(names(d), web_grade_domains),
    "Rate all five GRADE domains.", "VALIDATION_FAILED")
  down <- vapply(web_grade_domains, function(k) {
    v <- suppressWarnings(as.integer(d[[k]]$downgrade))
    web_assert(length(v) == 1L && !is.na(v) && v %in% 0:2, "Each domain downgrade must be 0, 1 or 2.",
      "VALIDATION_FAILED")
    if (v > 0L) web_assert(nzchar(web_pc_one(d[[k]]$reason)), paste0("Give the reason for downgrading ", k, "."),
      "VALIDATION_FAILED")
    v
  }, integer(1))
  computed <- web_grade_compute(web_pc_one(e$start), down)
  web_assert(identical(web_pc_one(e$certainty), computed),
    paste0("Certainty for ", web_pc_one(e$outcome), " must be ", computed, " given the start level and downgrades."),
    "VALIDATION_FAILED")
  invisible(TRUE)
}

web_certainty_record <- function(con, settings, actor, project_id, evidence_version, entries, rationale) {
  project <- web_authorize(con, actor, project_id)
  rationale <- web_pc_one(rationale)
  web_assert(nchar(rationale) >= 15L, "Give a rationale for the certainty assessment (15+ characters).",
    "VALIDATION_FAILED")
  web_assert(is.list(entries) && length(entries) > 0L, "Rate at least one approved analysis.", "VALIDATION_FAILED")
  approved <- web_query(con, paste("SELECT version_id FROM analysis_versions WHERE project_id=?p",
    "AND evidence_version_id=?e AND stage='APPROVED'"), p = project_id, e = evidence_version)$version_id
  for (e in entries) {
    web_grade_validate_entry(e)
    web_assert(web_pc_one(e$analysis_version) %in% approved,
      "GRADE rows must refer to approved analyses of this evidence version.", "VALIDATION_FAILED")
  }
  ids <- vapply(entries, function(e) web_pc_one(e$analysis_version), character(1))
  web_assert(!anyDuplicated(ids), "Rate each analysis once.", "VALIDATION_FAILED")
  json <- as.character(jsonlite::toJSON(list(framework = "GRADE", entries = entries),
    auto_unbox = TRUE, null = "null", digits = NA))
  id <- web_id()
  web_tx(con, function() {
    web_exec(con, paste("INSERT INTO certainty_assessments(id,project_id,evidence_version_id,content_json,",
      "content_sha256,rationale,actor_id,created_at) VALUES(?i,?p,?e,?j,?h,?r,?a,?now)"),
      i = id, p = project_id, e = evidence_version, j = json,
      h = digest::digest(json, algo = "sha256", serialize = FALSE), r = rationale, a = actor, now = web_now())
    web_audit(con, project, "CERTAINTY_ASSESSMENT_APPROVED", id, actor,
      list(evidence_version = evidence_version, analyses = as.list(ids)))
  })
  list(id = id, project_id = project_id, version_id = evidence_version)
}

web_certainty_latest <- function(con, project_id, evidence_version) {
  a <- web_query(con, paste("SELECT * FROM certainty_assessments WHERE project_id=?p AND evidence_version_id=?e",
    "ORDER BY created_at DESC LIMIT 1"), p = project_id, e = evidence_version)
  if (!nrow(a)) return(NULL)
  json <- as.character(a$content_json[[1L]])
  web_assert(identical(digest::digest(json, algo = "sha256", serialize = FALSE), a$content_sha256[[1L]]),
    "A certainty assessment failed integrity verification.", "SYSTEM_FAILED")
  content <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  c(content, list(id = a$id[[1L]], approved_at = a$created_at[[1L]], actor = a$actor_id[[1L]],
    rationale = a$rationale[[1L]], sha256 = a$content_sha256[[1L]], status = "APPROVED"))
}

# ----------------------------------------------------------- Web service --
# The protocol and certainty belong to the evidence version (the approved
# study data). After the analysis the selected version is usually an analysis
# version (plan or approved results); use the evidence version it analysed,
# so the researcher never has to go back and pick an older version.
web_pc_evidence_version <- function(con, project_id, version_id) {
  a <- web_query(con, "SELECT evidence_version_id FROM analysis_versions WHERE project_id=?p AND version_id=?v",
    p = project_id, v = version_id)
  if (nrow(a) && !is.na(a$evidence_version_id[1]) && nzchar(a$evidence_version_id[1])) a$evidence_version_id[1] else version_id
}
# Approved analyses of an evidence version: latest approval per set (group +
# role), with the inputs a reviewer needs to rate certainty.
web_pc_view <- function(con, settings, actor, project_id, version_id) {
  web_authorize(con, actor, project_id)
  version_id <- web_pc_evidence_version(con, project_id, version_id)
  eff <- web_protocol_effective(con, settings, actor, project_id, version_id)
  a <- web_query(con, paste("SELECT a.version_id FROM analysis_versions a JOIN project_versions v ON v.id=a.version_id",
    "WHERE a.project_id=?p AND a.evidence_version_id=?e AND a.stage='APPROVED' ORDER BY v.version"),
    p = project_id, e = version_id)
  rows <- lapply(a$version_id, function(v) {
    x <- web_c1_context(con, settings, actor, project_id, v)$packet
    s <- x$result$summary
    list(analysis_version = v, group = x$plan$group, role = x$plan$role, outcome = x$plan$outcome,
      timepoint = x$plan$timepoint, design = x$plan$design, studies = s$studies,
      effect_measure = s$effect_measure, pooled_effect = s$pooled_effect, lower_ci = s$lower_ci,
      upper_ci = s$upper_ci, i2 = s$i2, report_ids = x$plan$report_ids,
      effect_unit = as.character(s$effect_unit %||% ""),
      # GRADE for an overall prevalence or incidence estimate, or an
      # association (Iorio et al., BMJ 2015), starts from High with suitable
      # observational studies; for comparative effects only randomized trials
      # start from High.
      start = if (as.character(s$effect_measure) %in% c("PROP", "MEAN", "IR", "COR") ||
        grepl("RCT|random", x$plan$design, ignore.case = TRUE)) "High" else "Low")
  })
  key <- vapply(rows, function(r) paste(r$group, r$role, sep = "\r"), character(1))
  rows <- rows[!duplicated(key, fromLast = TRUE)]
  list(protocol = eff$protocol, origin = eff$origin, amendment = eff$amendment,
    analyses = rows, certainty = web_certainty_latest(con, project_id, version_id))
}

web_pc_amend <- function(con, settings, actor, project_id, version_id, values) {
  v <- function(k) web_pc_one(values[[k]])
  version_id <- web_pc_evidence_version(con, project_id, version_id)
  view <- web_pc_view(con, settings, actor, project_id, version_id)
  alpha <- suppressWarnings(as.numeric(v("alpha")))
  web_assert(length(alpha) == 1L && is.finite(alpha) && alpha > 0 && alpha < 1,
    "Give a significance level between 0 and 1.", "VALIDATION_FAILED")
  web_assert(v("effect_direction") %in% c("INTERVENTION_VS_COMPARATOR", "SINGLE_GROUP") &&
    v("missing_data") %in% c("AVAILABLE_VERIFIED_INPUTS"), "Choose the listed analysis options.", "VALIDATION_FAILED")
  significance <- list(alpha = alpha, sidedness = "TWO_SIDED")
  web_assert(identical(v("effect_direction"), "SINGLE_GROUP") || nzchar(v("reference_group")),
    "Name the reference (comparator) group.", "VALIDATION_FAILED")
  plan <- list(effect_direction = v("effect_direction"),
    reference_group = if (identical(v("effect_direction"), "SINGLE_GROUP")) "" else v("reference_group"),
    missing_data = v("missing_data"), significance = significance)
  analyses <- list(default = plan)
  for (r in view$analyses) analyses[[r$group]] <- plan
  protocol <- list(
    summary = v("summary"),
    statistical_methods = list(analyses = analyses, missing_data = v("missing_data"), significance = significance,
      mixed_synthesis_relationship = v("mixed_relationship"),
      narrative = list(comparison_method = v("narrative_method"), rationale = v("narrative_rationale"),
        missing_data = "PRESERVE_UNREPORTED")),
    certainty = list(framework = "GRADE", outcomes = "All approved quantitative analyses",
      rationale = v("certainty_plan")))
  web_protocol_record_amendment(con, settings, actor, project_id, version_id, protocol,
    v("reason"), isTRUE(values$retrospective) || identical(v("retrospective"), "TRUE"))
}

web_pc_certainty_save <- function(con, settings, actor, project_id, version_id, entries_json, rationale) {
  entries <- tryCatch(jsonlite::fromJSON(as.character(entries_json), simplifyVector = FALSE), error = function(e) NULL)
  web_assert(is.list(entries) && length(entries) > 0L, "No certainty ratings were submitted.", "VALIDATION_FAILED")
  version_id <- web_pc_evidence_version(con, project_id, version_id)
  view <- web_pc_view(con, settings, actor, project_id, version_id)
  known <- stats::setNames(view$analyses, vapply(view$analyses, `[[`, character(1), "analysis_version"))
  entries <- lapply(entries, function(e) {
    r <- known[[web_pc_one(e$analysis_version)]]
    web_assert(!is.null(r), "A rated analysis is not an approved analysis of this version.", "VALIDATION_FAILED")
    down <- vapply(web_grade_domains, function(k) as.integer(e$domains[[k]]$downgrade %||b2% 0L), integer(1))
    e$outcome <- r$outcome; e$start <- r$start; e$design <- r$design; e$studies <- r$studies
    e$certainty <- web_grade_compute(r$start, down)   # computed, never typed
    e
  })
  web_certainty_record(con, settings, actor, project_id, version_id, entries, rationale)
}
