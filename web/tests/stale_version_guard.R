# Lost-update guard: a browser Human edit must start from the newest evidence
# version of the same stage; revising an earlier stage remains allowed.
source("web/R/core.R")
web_query <- function(.connection, .sql, ...) DBI::dbGetQuery(.connection, DBI::sqlInterpolate(conn = .connection, sql = .sql, ...))
src <- readLines("web/R/evidence.R", warn = FALSE)
start <- grep("^web_b2_assert_latest_evidence <- function", src)
end <- start + which(src[(start + 1):length(src)] == "}")[1]
eval(parse(text = src[start:end]), envir = globalenv())
con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
DBI::dbExecute(con, "CREATE TABLE project_versions(id TEXT, project_id TEXT, version INTEGER)")
DBI::dbExecute(con, "CREATE TABLE evidence_versions(version_id TEXT, project_id TEXT, parent_version_id TEXT, stage TEXT)")
DBI::dbExecute(con, "INSERT INTO project_versions VALUES('e1','p',1),('e2','p',2),('v3','p',3),('r4','p',4),('a5','p',5),('o1','other',9)")
DBI::dbExecute(con, "INSERT INTO evidence_versions VALUES('e1','p','s0','EXTRACTION'),('e2','p','e1','EXTRACTION'),('v3','p','e2','VERIFIED'),('r4','p','v3','ROB'),('o1','other','x','EXTRACTION')")
fails <- function(expr) inherits(tryCatch({ force(expr); NULL }, error = function(e) e), "error")
stopifnot(fails(web_b2_assert_latest_evidence(con, "p", "e1")))       # stale: newer EXTRACTION e2 exists
stopifnot(isTRUE(web_b2_assert_latest_evidence(con, "p", "e2")))      # deliberate revision of earlier stage allowed
stopifnot(isTRUE(web_b2_assert_latest_evidence(con, "p", "r4")))      # newest ROB; analysis version a5 ignored
DBI::dbExecute(con, "INSERT INTO project_versions VALUES('r6','p',6)"); DBI::dbExecute(con, "INSERT INTO evidence_versions VALUES('r6','p','r4','ROB')")
stopifnot(fails(web_b2_assert_latest_evidence(con, "p", "r4")))
# Revising the earlier extraction e2 starts a new branch (v7 -> r8). The newer
# ROB versions of the old branch (r4, r6) do not block edits on the new branch,
# but a stale page of the new branch is still refused.
DBI::dbExecute(con, "INSERT INTO project_versions VALUES('v7','p',7),('r8','p',8),('r9','p',9)")
DBI::dbExecute(con, "INSERT INTO evidence_versions VALUES('v7','p','e2','VERIFIED'),('r8','p','v7','ROB')")
stopifnot(isTRUE(web_b2_assert_latest_evidence(con, "p", "r8")))
DBI::dbExecute(con, "INSERT INTO evidence_versions VALUES('r9','p','r8','ROB')")
stopifnot(fails(web_b2_assert_latest_evidence(con, "p", "r8")), isTRUE(web_b2_assert_latest_evidence(con, "p", "r9")))
msg <- tryCatch(web_b2_assert_latest_evidence(con, "p", "e1"), error = conditionMessage)
stopifnot(grepl("Nothing was saved", msg, fixed = TRUE))
id <- paste(readLines("web/R/identity.R", warn = FALSE), collapse = "\n")
stopifnot(grepl("evidence_edit={web_b2_assert_latest_evidence(", id, fixed = TRUE),
          grepl("evidence_verify={web_b2_assert_latest_evidence(", id, fixed = TRUE))
DBI::dbDisconnect(con)
cat("stale_version_guard: PASS\n")
