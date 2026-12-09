source("web/load.R"); source("web/ui/app.R")

# Dashboard workflow map / next action follow the review's real, valid progress.
local({
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  run <- function(...) for (s in c(...)) DBI::dbExecute(con, s)
  run(
    "CREATE TABLE project_versions(id,project_id,version,manifest_json)",
    "CREATE TABLE gates(id,project_id,version_id,gate_type,status)",
    "CREATE TABLE evidence_versions(version_id,project_id,stage,created_at)",
    "CREATE TABLE analysis_versions(version_id,project_id,evidence_version_id,stage,created_at)",
    "CREATE TABLE manuscript_versions(version_id,project_id,evidence_version_id,stage,created_at)",
    "CREATE TABLE qc_versions(id,project_id,version_id,status,created_at)",
    "CREATE TABLE release_packages(id,project_id,version_id,qc_id,created_at)")
  progress <- function() web_project_progress(con, "p")
  expect <- function(stage, started = NULL) {
    x <- progress()
    if (!identical(x$current, stage)) stop("expected stage ", stage, " but got ", x$current)
    if (!is.null(started)) stopifnot(identical(x$studies_started, started))
    classes <- srma_workflow_classes(x)
    stopifnot(length(classes) == 7L, sum(classes == "current") == as.integer(stage != "complete"))
    if (stage == "complete") stopifnot(all(classes == "complete"))
    step <- srma_stage_step(x$current, x$studies_started)
    stopifnot(srma_has_text(step$title), srma_has_text(step$button), srma_has_text(step$target))
    invisible(x)
  }

  run("INSERT INTO project_versions VALUES('seed','p',1,'[\"config/project_seed.yml\"]')",
    "INSERT INTO project_versions VALUES('other','q',1,'[\"config/project_config.yml\"]')")
  expect("setup")
  run("INSERT INTO project_versions VALUES('v1','p',2,'[\"config/project_config.yml\"]')",
    "INSERT INTO gates VALUES('g1','p','v1','configuration_human_review','PENDING')")
  expect("human_review")
  run("UPDATE gates SET status='APPROVED' WHERE id='g1'")
  expect("studies", FALSE)
  # An edited plan needs its own approval; the earlier approval is not inherited.
  run("INSERT INTO project_versions VALUES('v2','p',3,'[\"config/project_config.yml\"]')",
    "INSERT INTO gates VALUES('g2','p','v2','configuration_human_review','PENDING')")
  expect("human_review")
  run("UPDATE gates SET status='APPROVED' WHERE id='g2'")
  expect("studies", FALSE)
  # A plan with no approval step (e.g. an imported review) is not held at Human review.
  run("INSERT INTO project_versions VALUES('v3','p',4,'[\"config/project_config.yml\"]')")
  expect("studies", FALSE)
  stopifnot(identical(srma_stage_step("studies", FALSE)$target, "Search / Study Import"))
  run("INSERT INTO evidence_versions VALUES('e0','p','EXTRACTION','2026-01-01T00:00:00Z')")
  expect("studies", TRUE)
  stopifnot(identical(srma_stage_step("studies", TRUE)$target, "Screening / Evidence"))
  run("INSERT INTO evidence_versions VALUES('e1','p','READY','2026-01-02T00:00:00Z')",
    "INSERT INTO evidence_versions VALUES('eq','q','READY','2026-01-09T00:00:00Z')")
  expect("analysis")
  run("INSERT INTO analysis_versions VALUES('a0','p','e1','PLAN','2026-01-03T00:00:00Z')")
  expect("analysis")
  run("INSERT INTO analysis_versions VALUES('a1','p','e1','APPROVED','2026-01-04T00:00:00Z')")
  expect("manuscript")
  # A manuscript approved before the current analysis result does not count.
  run("INSERT INTO manuscript_versions VALUES('m0','p','e1','APPROVED','2026-01-03T12:00:00Z')")
  expect("manuscript")
  run("INSERT INTO manuscript_versions VALUES('m1','p','e1','APPROVED','2026-01-05T00:00:00Z')")
  x <- expect("final_qc")
  stopifnot(identical(x$manuscript_version_id, "m1"))
  run("INSERT INTO qc_versions VALUES('q0','p','m1','USER_ACTION_REQUIRED','2026-01-06T00:00:00Z')")
  expect("final_qc")
  run("INSERT INTO qc_versions VALUES('q1','p','m1','PASSED','2026-01-07T00:00:00Z')")
  expect("export")
  run("INSERT INTO release_packages VALUES('r1','p','m1','q1','2026-01-08T00:00:00Z')")
  expect("complete")
  stopifnot(identical(srma_stage_step("complete")$target, "Download Center"))
  # Newer verified study data invalidate the downstream analysis, manuscript and export.
  run("INSERT INTO evidence_versions VALUES('e2','p','READY','2026-01-10T00:00:00Z')")
  x <- expect("analysis")
  stopifnot(isTRUE(x$done$studies), !isTRUE(x$done$manuscript), !isTRUE(x$done$export))
  stopifnot(identical(srma_workflow_classes(x), c("complete", "complete", "complete", "current", "upcoming", "upcoming", "upcoming")))
  # Every target is a real page in the navigation.
  pages <- c("Human Review Required", "Search / Study Import", "Screening / Evidence",
    "Synthesis Overview", "Manuscript", "Final QC", "Download Center")
  for (s in c("setup", "human_review", "studies", "analysis", "manuscript", "final_qc", "export", "complete"))
    stopifnot(srma_stage_step(s)$target %in% pages)
  cat("Dashboard workflow progress, invalidation and next-action targets PASS\n")
})

# The real dashboard renders the computed stage and a consistent next action.
local({
  source("web/tests/fixture.R")
  s <- web_settings(data_root = tempfile("dash-ui-")); con <- web_db(s); web_migrate(con, s); web_local_identity(con)
  DBI::dbExecute(con, "INSERT INTO external_identities VALUES('local-test','dash-test','local-researcher')")
  Sys.setenv(SRMA_WEB_TEST_IDP = "1"); provider <- web_test_provider("dash-test")
  login_token <- web_sign_in(con, provider$provider, provider$credential)
  p <- web_import_project(con, s, "local-researcher", "local-workspace", web_fixture(tempfile("dash-")))
  shiny::testServer(web_app(s), {
    session$setInputs(credential = login_token, login = 1); session$flushReact()
    session$setInputs(csrf = csrf, project = p$project_id, version = p$version_id); session$flushReact()
    map <- output$dashboard_workflow$html; cards <- output$dashboard_cards$html
    stopifnot(grepl("srma-workflow-node current\">[^<]*<span class=\"dot\"></span>[^<]*<span class=\"label\">Studies", map),
      lengths(regmatches(map, gregexpr("srma-workflow-node current", map))) == 1L,
      grepl("Find studies", cards), grepl("Go to search", cards), !grepl("immutable", cards))
    session$setInputs(dashboard_continue = 1); session$flushReact()
  })
  cat("Dashboard Shiny rendering PASS\n")
})
