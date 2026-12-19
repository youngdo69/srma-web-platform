# Minimal Human Decisions: a new version of the same review does not ask again
# for decisions that still hold (final registration status; a configuration
# review of byte-identical plan and concepts; activation of unchanged concepts).
source("web/load.R")
source("web/tests/fixture.R")
s <- web_settings(data_root = tempfile("min-decisions-")); con <- web_db(s); web_migrate(con, s); web_local_identity(con)
actor <- "local-researcher"; ws <- "local-workspace"
gates <- function(v) web_query(con, "SELECT gate_type,status,rationale FROM gates WHERE version_id=?v ORDER BY gate_type", v = v)
approve <- function(v, kind, why) for (id in web_query(con, "SELECT id FROM gates WHERE version_id=?v AND gate_type=?k AND status='PENDING'",
  v = v$version_id, k = kind)$id) web_decide_gate(con, actor, v$project_id, id, "APPROVED", why)

f <- web_fixture(tempfile("source-"))
v1 <- web_import_project(con, s, actor, ws, f, draft_gates = TRUE)
stopifnot(nrow(gates(v1$version_id)) == 4L, all(gates(v1$version_id)$status == "PENDING"))
approve(v1, "protocol_registration", "Registration status: Not registered\nReason: Synthetic pilot")
approve(v1, "configuration_human_review", "Checked the synthetic plan")

# Same plan and concepts again: nothing is asked; the earlier decisions are carried with their reasons.
v2 <- web_import_project(con, s, actor, ws, f, draft_gates = TRUE)
g <- gates(v2$version_id)
stopifnot(nrow(g) == 4L, all(g$status == "APPROVED"), any(grepl("Synthetic pilot", g$rationale)), any(g$rationale == "Checked the synthetic plan"),
  nrow(web_query(con, "SELECT id FROM audit_events WHERE event_type='GATE_CARRIED_FORWARD'")) == 4L)
cat("PASS: unchanged registration and configuration decisions are carried to a new version\n")

# A changed plan is reviewed again; the final registration status is still carried.
cfg <- yaml::read_yaml(file.path(f, "config/project_config.yml")); cfg$project$title <- "Synthetic changed title"
yaml::write_yaml(cfg, file.path(f, "config/project_config.yml"))
v3 <- web_import_project(con, s, actor, ws, f, draft_gates = TRUE)
g <- gates(v3$version_id)
stopifnot(all(g$status[g$gate_type == "configuration_human_review"] == "PENDING"), all(g$status[g$gate_type == "protocol_registration"] == "APPROVED"))
cat("PASS: a changed plan needs a new configuration review; registration is not asked again\n")

# Activation: unchanged concepts of an activated version are not activated again,
# but only after this version's own configuration review.
web_exec(con, "INSERT INTO version_origins VALUES(?v,?p,?parent,'ACTIVATED','synthetic',NULL,?a,?now)",
  v = v1$version_id, p = v1$project_id, parent = v1$version_id, a = actor, now = web_now())
stopifnot(!web_concepts_already_activated(con, v3$project_id, v3$version_id))
approve(v3, "configuration_human_review", "Checked the changed title")
stopifnot(web_concepts_already_activated(con, v3$project_id, v3$version_id))
web_require_activated(con, v3$project_id, v3$version_id, "generate_search")
writeLines("synthetic_fixture: changed", file.path(f, "config/search_terms.yml"))
v4 <- web_import_project(con, s, actor, ws, f, draft_gates = TRUE)
approve(v4, "configuration_human_review", "Checked the changed concepts")
stopifnot(!web_concepts_already_activated(con, v4$project_id, v4$version_id),
  inherits(tryCatch(web_require_activated(con, v4$project_id, v4$version_id, "generate_search"), error = identity), "error"))
cat("PASS: unchanged concepts need no new activation; changed concepts still do\n")

# "Registration in progress" may have changed since, so it is asked again.
f2 <- web_fixture(tempfile("source2-"))
w1 <- web_import_project(con, s, actor, ws, f2, draft_gates = TRUE)
approve(w1, "protocol_registration", "Registration status: Registration in progress\nReason: Submitted")
w2 <- web_import_project(con, s, actor, ws, f2, draft_gates = TRUE)
stopifnot(all(gates(w2$version_id)$status[gates(w2$version_id)$gate_type == "protocol_registration"] == "PENDING"))
cat("PASS: a registration still in progress is asked again\n")
DBI::dbDisconnect(con)
