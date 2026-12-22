source("web/load.R");source("web/ui/app.R")
s<-web_settings(data_root=tempfile("b1-ui-"));con<-web_db(s);web_migrate(con,s);web_local_identity(con)
DBI::dbExecute(con,"INSERT INTO external_identities VALUES('local-test','wizard-test','local-researcher')")
Sys.setenv(SRMA_WEB_TEST_IDP="1");provider<-web_test_provider("wizard-test");login_token<-web_sign_in(con,provider$provider,provider$credential)
n<-function(sql,...)web_query(con,sql,...)$n
shiny::testServer(web_app(s), {
 session$setInputs(credential=login_token,login=1);session$flushReact()
 # A new review starts from the research topic only; the toolkit drafts the plan.
 session$setInputs(csrf=csrf,workspace="local-workspace",topic="",title="Synthetic UI review",canonical_id="synthetic-ui",save=1)
 session$flushReact()
 stopifnot(grepl("Enter the research topic",output$notice),n("SELECT COUNT(*) AS n FROM projects")==0L)
 session$setInputs(topic="Synthetic research question",save=2);session$flushReact()
 stopifnot(n("SELECT COUNT(*) AS n FROM projects")==1L)
 project<-DBI::dbGetQuery(con,"SELECT id FROM projects")$id
 version<-DBI::dbGetQuery(con,"SELECT id, manifest_json FROM project_versions")
 stopifnot(nrow(version)==1L,!grepl("config/project_config.yml",version$manifest_json,fixed=TRUE))
 # The seed is not an editable configuration, and no plan job ran (the worker is not started here).
 session$setInputs(project=project,version=version$id);session$flushReact()
 session$setInputs(edit=1);session$flushReact()
 stopifnot(grepl("minimal project seed",output$notice),n("SELECT COUNT(*) AS n FROM project_versions")==1L,
  n("SELECT COUNT(*) AS n FROM jobs WHERE state='COMPLETE'")==0L)
 # Existing canonical scalar PICO and boolean database formats must resume and save a new version.
 source("web/tests/fixture.R")
 legacy<-web_import_project(con,s,"local-researcher","local-workspace",web_fixture(tempfile("legacy-")))
 session$setInputs(project=legacy$project_id,version=legacy$version_id);session$flushReact()
 session$setInputs(edit=2);session$flushReact()
 # Step 1 edit, then Continue to the last step, edit there and save: both edits must be kept.
 # The synthetic fixture leaves some required plan fields empty; fill them on their own step.
 # testServer does not re-render inputs, so give the identifier the edit form would show.
 session$setInputs(canonical_id=web_query(con,"SELECT canonical_id FROM projects WHERE id=?id",id=legacy$project_id)$canonical_id,
   title="Edited legacy synthetic review",question="Synthetic question");session$flushReact()
 session$setInputs(wizard_next=1);session$flushReact()
 session$setInputs(wizard_next=2);session$flushReact()
 session$setInputs(designs="Synthetic design",inclusion="Synthetic inclusion",exclusion="Synthetic exclusion");session$flushReact()
 session$setInputs(wizard_next=3);session$flushReact()
 stopifnot(identical(wizard_step(),4L))
 session$setInputs(end_date="2026-10-31",save=3);session$flushReact()
 stopifnot(grepl("A new version was saved",output$notice),
   n("SELECT COUNT(*) AS n FROM project_versions WHERE project_id=?id",id=legacy$project_id)==2L)
 edited<-web_query(con,"SELECT id FROM project_versions WHERE project_id=?id AND id<>?v",id=legacy$project_id,v=legacy$version_id)$id
 root<-web_query(con,"SELECT snapshot_locator FROM project_versions WHERE id=?v",v=edited)$snapshot_locator
 cfg<-yaml::read_yaml(file.path(s$data_root,root,"config/project_config.yml"))
 stopifnot(identical(cfg$project$title,"Edited legacy synthetic review"),
   identical(as.character(cfg$search$search_end_date),"2026-10-31"))
})
DBI::dbDisconnect(con)
cat("PASS: authenticated Shiny new review saves a topic seed, seed edit is refused, legacy configuration edit keeps every wizard step in the new version\n")
