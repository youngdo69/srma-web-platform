source("web/load.R"); source("web/tests/fixture.R"); source("web/ui/app.R")
s <- web_settings(data_root = tempfile("review-ui-")); con <- web_db(s)
web_migrate(con, s); web_local_identity(con)
Sys.setenv(SRMA_WEB_TEST_IDP="1")
DBI::dbExecute(con,"INSERT INTO external_identities VALUES('local-test','reviewer','local-researcher')")
p <- web_test_provider("reviewer"); login_token <- web_sign_in(con,p$provider,p$credential)
v <- web_import_project(con,s,"local-researcher","local-workspace",web_fixture(tempfile("review-fixture-"), id="review-ui-fixture"),draft_gates=TRUE)
gate <- web_view(con,"local-researcher",v$project_id)$gates$id[1]
reject <- function(expr) {e<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(e,"srma_web_error"))}
reject(web_request(con,login_token,"decide_gate",list(project_id=v$project_id,gate_id=gate,decision="APPROVED",rationale="Synthetic review"),"wrong","expected",s))
# The version review is recorded through the authenticated request API (the
# separate review form was replaced by in-page approvals in v1.0.10).
decide <- function(rationale, decision = "APPROVED") web_request(con, login_token, "decide_gate",
  list(project_id = v$project_id, gate_id = gate, decision = decision, rationale = rationale), "ok", "ok", s)
reject(decide(""))
stopifnot(web_query(con,"SELECT status FROM gates WHERE id=?g",g=gate)$status=="PENDING")
decide("Explicit synthetic human review; no clinical approval")
stopifnot(web_query(con,"SELECT status FROM gates WHERE id=?g",g=gate)$status=="APPROVED")
reject(web_request(con,login_token,"decide_gate",list(project_id=v$project_id,gate_id=gate,decision="REJECTED",rationale="Cannot overwrite"),"ok","ok",s))
stopifnot(web_query(con,"SELECT COUNT(*) AS n FROM audit_events WHERE event_type='GATE_DECIDED' AND object_id=?g",g=gate)$n==1L,
 nrow(DBI::dbGetQuery(con,"SELECT id FROM jobs"))==0L)
# Without a configured scientific runtime the search steps stay disabled.
science <- Sys.getenv(c("SRMA_SCIENTIFIC_RSCRIPT","SRMA_SCIENTIFIC_LIBRARY"), unset = NA_character_)
Sys.unsetenv(names(science))
stopifnot(!web_registry()$generate_search$enabled, !web_registry()$retrieve_pubmed$enabled)
for (k in names(science)) if (!is.na(science[[k]])) do.call(Sys.setenv, setNames(list(science[[k]]), k))
v2 <- web_import_project(con,s,"local-researcher","local-workspace",web_fixture(tempfile("new-review-fixture-"), id="review-ui-fixture"),draft_gates=TRUE)
# Minimal Human Decisions: an unchanged approved configuration review is carried
# forward to the new version; every other gate of the new version is pending.
decided_type <- web_query(con,"SELECT gate_type FROM gates WHERE id=?g",g=gate)$gate_type
g2 <- web_query(con,"SELECT gate_type,status FROM gates WHERE version_id=?v",v=v2$version_id)
carried <- identical(decided_type, "configuration_human_review")
stopifnot(v2$project_id == v$project_id, v2$version_id != v$version_id,
 all(g2$status[g2$gate_type != "configuration_human_review"] == "PENDING"),
 all(g2$status[g2$gate_type == "configuration_human_review"] == if (carried) "APPROVED" else "PENDING"))
DBI::dbDisconnect(con)
cat("PASS: authenticated request records explicit version review with rationale; CSRF, immutable decision and audit verified; new gates pending; no scientific job enabled\n")
