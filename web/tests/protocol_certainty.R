# Protocol amendments (immutable, config-bound, single resolver) and GRADE
# certainty assessments (validated domain downgrades -> computed certainty).
source("web/R/core.R")
`%||b2%` <- function(x, y) if (is.null(x) || !length(x) || is.na(x[1])) y else x
web_query <- function(.connection, .sql, ...) DBI::dbGetQuery(.connection, DBI::sqlInterpolate(conn = .connection, sql = .sql, ...))
web_exec <- function(.connection, .sql, ...) DBI::dbExecute(.connection, DBI::sqlInterpolate(conn = .connection, sql = .sql, ...))
web_parse <- function(x) jsonlite::fromJSON(x, simplifyVector = FALSE)
web_id <- function() paste(sample(c(letters, 0:9), 32, TRUE), collapse = "")
web_now <- function() format(Sys.time() + stats::runif(1), "%Y-%m-%dT%H:%M:%OS6Z")
web_tx <- function(con, f) f()
web_authorize <- function(con, actor, project_id) list(id = project_id)
audits <- list(); web_audit <- function(con, project, event, object, actor, detail) audits[[length(audits) + 1L]] <<- event
cfgs <- list(v1 = list(project = list(title = "t")), v9 = list(protocol = list(summary = "in config")))
web_edit_configuration <- function(con, settings, actor, project_id, version_id) cfgs[[version_id]]
source("web/R/protocol_certainty.R")
fails <- function(expr) inherits(tryCatch({ force(expr); NULL }, error = function(e) e), "error")

con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
DBI::dbExecute(con, "CREATE TABLE projects(id TEXT PRIMARY KEY)")
DBI::dbExecute(con, "INSERT INTO projects VALUES('p')")
DBI::dbExecute(con, "CREATE TABLE project_versions(id TEXT, project_id TEXT, manifest_json TEXT)")
sha <- function(ch) paste(rep(ch, 64), collapse = "")
DBI::dbExecute(con, sprintf("INSERT INTO project_versions VALUES('v1','p','{\"config/project_config.yml\":\"%s\"}'),('v2','p','{\"config/project_config.yml\":\"%s\"}'),('v3','p','{\"config/project_config.yml\":\"%s\"}'),('v9','p','{\"config/project_config.yml\":\"%s\"}')", sha("a"), sha("a"), sha("b"), sha("c")))
cfgs$v2 <- cfgs$v1; cfgs$v3 <- cfgs$v1
DBI::dbExecute(con, "CREATE TABLE analysis_versions(version_id TEXT, project_id TEXT, evidence_version_id TEXT, stage TEXT)")
DBI::dbExecute(con, "INSERT INTO analysis_versions VALUES('a1','p','e1','APPROVED'),('a2','p','e1','PLAN')")
for (f in c("web/db/019_protocol_certainty.sql")) for (sql in strsplit(paste(readLines(f), collapse = "\n"), ";", fixed = TRUE)[[1]]) if (nzchar(trimws(sql))) DBI::dbExecute(con, sql)
for (sql in strsplit(paste(readLines("web/db/020_protocol_certainty_immutability.sqlite.sql"), collapse = "\n"), "-- NEXT", fixed = TRUE)[[1]]) DBI::dbExecute(con, sql)

proto <- list(statistical_methods = list(analyses = list(G = list(effect_direction = "RR<1 favours SGLT2i", reference_group = "control")),
  narrative = list(comparison_method = "vote-free tabulation", rationale = "too few studies", missing_data = "PRESERVE_UNREPORTED")),
  certainty = list(framework = "GRADE"))
# validation
stopifnot(fails(web_protocol_validate(list(eligibility = list()))),
  fails(web_protocol_validate(list(statistical_methods = list(analyses = list(G = list(effect_direction = "x")))))),
  fails(web_protocol_validate(list(certainty = list(framework = "Other")))))
stopifnot(fails(web_protocol_record_amendment(con, NULL, "u", "p", "v1", proto, "short", TRUE)))
stopifnot(fails(web_protocol_record_amendment(con, NULL, "u", "p", "v9", proto, "a sufficiently long reason", TRUE)))   # config already has protocol
# resolver
stopifnot(identical(web_protocol_effective(con, NULL, "u", "p", "v1")$origin, "NONE"))
r <- web_protocol_record_amendment(con, NULL, "u", "p", "v1", proto, "Written retrospectively after analysis.", TRUE)
e1 <- web_protocol_effective(con, NULL, "u", "p", "v1"); e2 <- web_protocol_effective(con, NULL, "u", "p", "v2")
stopifnot(identical(e1$origin, "AMENDMENT"), isTRUE(e1$amendment$retrospective),
  identical(e2$origin, "AMENDMENT"),                                             # same config hash -> same amendment
  identical(web_protocol_effective(con, NULL, "u", "p", "v3")$origin, "NONE"),   # different config hash -> not applied
  identical(web_protocol_effective(con, NULL, "u", "p", "v9")$origin, "CONFIGURATION"),
  identical(e1$protocol$certainty$framework, "GRADE"))
stopifnot(fails(DBI::dbExecute(con, "UPDATE protocol_amendments SET reason='x'")),
          fails(DBI::dbExecute(con, "DELETE FROM protocol_amendments")))           # immutable
# GRADE
stopifnot(identical(web_grade_compute("High", c(1, 0, 0, 1, 0)), "Low"),
  identical(web_grade_compute("Low", c(1, 1, 0, 0, 0)), "Very low"),
  identical(web_grade_compute("High", c(2, 2, 0, 0, 0)), "Very low"),
  fails(web_grade_compute("Moderate", 0)))
dom <- function(rob = 0, inc = 0, ind = 0, imp = 0, pub = 0) {
  mk <- function(v, k) list(downgrade = v, reason = if (v > 0) paste("reason", k) else "")
  list(risk_of_bias = mk(rob, 1), inconsistency = mk(inc, 2), indirectness = mk(ind, 3), imprecision = mk(imp, 4), publication_bias = mk(pub, 5))
}
ok <- list(analysis_version = "a1", outcome = "AKI", start = "High", domains = dom(1, 1, 0, 1, 0), certainty = "Very low")
stopifnot(fails(web_grade_validate_entry(modifyList(ok, list(certainty = "Low")))))      # wrong computed level
bad <- ok; bad$domains$inconsistency$reason <- ""; stopifnot(fails(web_grade_validate_entry(bad)))  # downgrade without reason
stopifnot(fails(web_certainty_record(con, NULL, "u", "p", "e1", list(modifyList(ok, list(analysis_version = "a2"))), "rationale long enough")))  # not approved
web_certainty_record(con, NULL, "u", "p", "e1", list(ok), "Assessed per GRADE handbook domains.")
g <- web_certainty_latest(con, "p", "e1")
stopifnot(identical(g$framework, "GRADE"), identical(g$entries[[1]]$certainty, "Very low"), identical(g$status, "APPROVED"))
stopifnot(fails(DBI::dbExecute(con, "DELETE FROM certainty_assessments")))
stopifnot(all(c("PROTOCOL_AMENDMENT_APPROVED", "CERTAINTY_ASSESSMENT_APPROVED") %in% unlist(audits)))
# An analysis version (plan or approved results) is read as the evidence
# version it analysed; any other version is used as given.
stopifnot(identical(web_pc_evidence_version(con, "p", "a1"), "e1"),
  identical(web_pc_evidence_version(con, "p", "a2"), "e1"),
  identical(web_pc_evidence_version(con, "p", "e1"), "e1"),
  identical(web_pc_evidence_version(con, "other", "a1"), "a1"))
pcs <- paste(readLines("web/R/protocol_certainty.R", warn = FALSE), collapse = "\n")
stopifnot(lengths(regmatches(pcs, gregexpr("version_id <- web_pc_evidence_version(con, project_id, version_id)", pcs, fixed = TRUE))) == 3L)
DBI::dbDisconnect(con)
# Single-group reviews (prevalence): no comparator is needed in the plan, and a
# pooled proportion starts at High certainty (GRADE for prevalence estimates).
stopifnot(!fails(web_protocol_validate(list(statistical_methods = list(analyses = list(G = list(effect_direction = "SINGLE_GROUP", reference_group = "")))))),
  fails(web_protocol_validate(list(statistical_methods = list(analyses = list(G = list(effect_direction = "INTERVENTION_VS_COMPARATOR", reference_group = "")))))))
pc_src <- paste(readLines("web/R/protocol_certainty.R", warn = FALSE), collapse = "\n")
stopifnot(grepl('as.character(s$effect_measure) %in% c("PROP", "MEAN", "IR", "COR")', pc_src, fixed = TRUE),
  grepl('"SINGLE_GROUP"', paste(readLines("web/ui/protocol_certainty.R", warn = FALSE), collapse = "\n"), fixed = TRUE),
  # A review of diagnostic accuracy has no comparison group either.
  grepl('c("PROP", "MEAN", "IR", "COR", "DTA", "SENS", "SPEC")', paste(readLines("web/ui/protocol_certainty.R", warn = FALSE), collapse = "\n"), fixed = TRUE),
  grepl("pooled proportion %.1f%%", paste(readLines("web/ui/protocol_certainty.R", warn = FALSE), collapse = "\n"), fixed = TRUE))
ms <- new.env()
for (e in parse("web/R/manuscript.R", keep.source = FALSE))
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && is.name(e[[2]]) &&
      as.character(e[[2]]) %in% c("web_c2_9b_one", "web_c2_9b_measure", "web_c2_9b_rob_certainty_methods",
        "web_c2_9b_is_dta", "web_c2_9b_dta_analyses")) eval(e, ms)
g_prev <- list(certainty = list(entries = list(list(start = "High", design = "Observational"))))
g_mix <- list(certainty = list(entries = list(list(start = "High", design = "RCT"), list(start = "Low", design = "Observational"))))
t_prev <- ms$web_c2_9b_rob_certainty_methods(g_prev)
t_mix <- ms$web_c2_9b_rob_certainty_methods(g_mix)
stopifnot(grepl("pooled prevalence estimates from observational studies started at high certainty", t_prev, fixed = TRUE),
  !grepl("prevalence", t_mix), grepl("non-randomized studies at low certainty, and was assessed for downgrading", t_mix, fixed = TRUE))
cat("protocol_certainty: PASS\n")
