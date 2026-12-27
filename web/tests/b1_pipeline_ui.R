# Actual Shiny dispatch -> canonical manual preparation -> review -> activation.
source("web/tests/b1_ui.R")
# No provider credential is configured for this test: an operator .env on this
# computer must not be read (it would load a real key into this process).
Sys.unsetenv(yaml::read_yaml("config/initialization_agent.yml")$initialization_agent$provider$api_key_env)
web_provider_ready<-function(settings)FALSE
con<-web_db(s)
# A new review starts as a topic seed without a configuration (the AI setup job
# writes it), so manual search concepts are entered for the review that has one.
projects<-web_query(con,"SELECT * FROM projects WHERE canonical_id<>'synthetic-ui'")
stopifnot(nrow(projects)==1L);canonical<-projects$canonical_id
versions<-web_query(con,"SELECT id FROM project_versions WHERE project_id=?p ORDER BY version DESC",p=projects$id)
terms<-list(project=list(id=canonical,title="Synthetic UI review",short_name="Synthetic"),
 search=list(concepts=lapply(c("population","intervention"),function(x)list(concept_id=x,label=x,role=x,required=TRUE,free_text_terms=list(x),
 abbreviations=list(),spelling_variants=list(),controlled_vocabulary=list(pubmed_mesh_candidates=list(),embase_emtree_candidates=list()))),
 combination=list(operator_between_concepts="AND",notes="Synthetic explicit UI test"),outcome_terms_policy="Human provided"),
 validation=list(known_relevant_ids=list(),controlled_vocabulary_requires_verification=TRUE))
shiny::testServer(web_app(s),{
 session$setInputs(credential=login_token,login=1);session$flushReact()
 session$setInputs(csrf=csrf,project=projects$id,version=versions$id[1],manual_terms=yaml::as.yaml(terms),save_terms=1);session$flushReact()
 stopifnot(grepl("search concepts were saved as a new version",output$notice))
 draft<-web_query(con,"SELECT version_id FROM version_origins WHERE project_id=?p AND kind='MANUAL_DRAFT'",p=projects$id)$version_id
 session$setInputs(version=draft,draft_job="");session$flushReact()
 # What the page shows for the saved concepts: their review, and in Studies
 # one next step (approve the plan), not the setup controls of a new version.
 launcher<-output$canonical_review_launcher$html
 stopifnot(grepl("Review search concepts",launcher),grepl("load_draft",launcher),!grepl("Prepare search concepts",launcher))
 studies<-output$search_import$html
 stopifnot(grepl("Next step: approve the revised plan",studies),
  !grepl("Prepare draft",studies),!grepl("generate_search",studies),grepl("in the card below",studies))
 human<-output$human_decisions_ui$html
 stopifnot(grepl("Revised search concepts are waiting for approval",human),grepl("concept_draft_go_search",human),!grepl("continue_to_canonical_search",human),
  !grepl("No human decisions are pending",human),!grepl("configuration_review",human))
 session$setInputs(load_draft=1);session$flushReact()
 stopifnot(grepl("Saved review configuration",output$canonical_review$html),grepl("Prepared search concepts",output$canonical_review$html),grepl(canonical,output$canonical_review$html,fixed=TRUE))
 session$setInputs(approve_canonical=FALSE,activation_rationale="Explicit synthetic human UI review",activate_canonical=1);session$flushReact()
 stopifnot(nrow(web_query(con,"SELECT version_id FROM version_origins WHERE project_id=?p AND kind='ACTIVATED'",p=projects$id))==0L)
 session$setInputs(approve_canonical=TRUE,activate_canonical=2);session$flushReact()
 if(!grepl("approved plan was saved as a new version",output$notice))print(output$notice)
 stopifnot(grepl("approved plan was saved as a new version",output$notice))
 active<-web_query(con,"SELECT version_id FROM version_origins WHERE project_id=?p AND kind='ACTIVATED'",p=projects$id)$version_id
 stopifnot(length(active)==1L,active!=draft)
 session$setInputs(version=active);session$flushReact()
 studies<-output$search_import$html
 stopifnot(grepl("Revise search concepts",studies),grepl("revise_terms",studies),grepl("search_actions",studies),!grepl("Prepare draft",studies))
 # Run buttons in workflow order: create searches is open, PubMed waits for it, the check waits for the files.
 session$elapse(1600);session$flushReact()
 actions<-output$search_actions$html
 gen<-regmatches(actions,regexpr("<button[^>]*id=\"generate_search\"[^>]*>",actions))
 stopifnot(grepl("Generate database searches",actions),length(gen)==1L,!grepl("disabled",gen),grepl("btn-primary",gen),
   grepl("First create a search that passes the quality check.",actions,fixed=TRUE))
 stopifnot(grepl("disabled",output$preflight_action$html),grepl("Recommended next action",output$search_next_step$html),
   grepl("Next: create the database searches",output$search_next_step$html,fixed=TRUE))
# The revise card is open (not collapsed) and sits below the created searches.
stopifnot(!grepl("<details",studies,fixed=TRUE),regexpr("Revise search concepts",studies,fixed=TRUE)>regexpr("Saved search strategy",studies,fixed=TRUE))
 # A running step shows a spinner, its progress, how long it has run and that waiting is expected.
 eng<-web_query(con,"SELECT id FROM engine_releases LIMIT 1")$id[[1]]
 web_exec(con,"INSERT INTO jobs(id,project_id,version_id,engine_id,operation,idempotency_key,state,message,progress,attempts,created_at,updated_at) VALUES('ui-running-pubmed',?p,?v,?e,'retrieve_pubmed','ui-running-pubmed','RUNNING','Retrieve PubMed records',30,1,?c,?c)",
   p=projects$id,v=active,e=eng,c=format(Sys.time()-7*60,"%Y-%m-%dT%H:%M:%OSZ",tz="UTC"))
 # The engine's progress file for this job (written while the step runs) moves the bar.
 web_exec(con,"UPDATE jobs SET diagnostic_locator='jobs/ui-running-pubmed/attempt1' WHERE id='ui-running-pubmed'")
 dir.create(file.path(s$data_root,"jobs/ui-running-pubmed/attempt1/engine"),recursive=TRUE)
 Sys.setenv(SRMA_PROGRESS_FILE=file.path(s$data_root,"jobs/ui-running-pubmed/attempt1/engine/progress.json"))
 source("R/utils/config_utils.R",local=TRUE)
 stopifnot(isTRUE(srma_report_progress(45,"Downloading PubMed records: 600 of 3151")))
 Sys.unsetenv("SRMA_PROGRESS_FILE")
 stopifnot(isFALSE(srma_report_progress(50,"no file set")))
 session$elapse(1600);session$flushReact()
 handoff<-output$search_import_handoff$html
 stopifnot(grepl("Retrieving PubMed records (45%)...",handoff,fixed=TRUE),grepl("Downloading PubMed records: 600 of 3151",handoff,fixed=TRUE))
 # Only the job's own folder is read: a locator outside it is ignored.
 web_exec(con,"UPDATE jobs SET diagnostic_locator='jobs/../x' WHERE id='ui-running-pubmed'")
 session$elapse(1600);session$flushReact()
 handoff<-output$search_import_handoff$html
 if(!grepl("Running for 7 min.",handoff,fixed=TRUE))cat(substr(handoff,1,1500),"\n")
 stopifnot(grepl("Retrieving PubMed records (30%)...",handoff,fixed=TRUE),grepl("Running for 7 min.",handoff,fixed=TRUE),
   grepl("srma-running-dot",handoff,fixed=TRUE),grepl("srma-badge-spin",handoff,fixed=TRUE),grepl("You do not need to click again",handoff,fixed=TRUE))
 # While it runs the button says so and cannot be clicked again.
 actions<-output$search_actions$html
 stopifnot(grepl("Retrieve quality-approved PubMed query (running)",actions,fixed=TRUE))
 # A finished retrieval shows its record count, read from the stored download report.
 report<-tempfile(fileext=".txt")
 writeLines(c("PubMed Detailed Record Download Report","Pre-download PubMed count: 3151","Parsed unique PMID records: 3151"),report)
 put<-web_store(s)$put(report,"ab12cd34ef56ab12cd34ef56ab12cd34")
 web_exec(con,"UPDATE jobs SET state='COMPLETE',progress=100,message='Done' WHERE id='ui-running-pubmed'")
 web_exec(con,"INSERT INTO artifacts(id,project_id,version_id,job_id,logical_name,artifact_type,version,status,checksum,storage_locator,engine_id,approval_state,created_at) VALUES('ui-pubmed-report',?p,?v,'ui-running-pubmed','pubmed_ui_download_report.txt','raw_database_records',1,'AVAILABLE',?k,?l,?e,'UNREVIEWED',?c)",
   p=projects$id,v=active,k=put$checksum,l=put$locator,e=eng,c=format(Sys.time(),"%Y-%m-%dT%H:%M:%OSZ",tz="UTC"))
 session$elapse(1600);session$flushReact()
 handoff<-output$search_import_handoff$html
 stopifnot(grepl("3,151 PubMed records retrieved.",handoff,fixed=TRUE),grepl("All records found by the exact quality-approved query were retrieved.",handoff,fixed=TRUE))
 # Once done in this version the button is grey and not clickable; a click from a stale page does nothing.
 actions<-output$search_actions$html
 stopifnot(grepl("\u2713 PubMed records retrieved",actions,fixed=TRUE),grepl("srma-btn-done",actions,fixed=TRUE),grepl("Already done in this version.",actions,fixed=TRUE))
 n_jobs<-nrow(web_query(con,"SELECT id FROM jobs WHERE operation='retrieve_pubmed'"))
 session$setInputs(retrieve_pubmed=5);session$flushReact()
 stopifnot(grepl("already done in this version",output$notice,fixed=TRUE),nrow(web_query(con,"SELECT id FROM jobs WHERE operation='retrieve_pubmed'"))==n_jobs)
 # A count that differs from what could be read is said plainly.
 writeLines(c("Pre-download PubMed count: 3160","Parsed unique PMID records: 3151"),report)
 put2<-web_store(s)$put(report,"ab12cd34ef56ab12cd34ef56ab12cd35")
 web_exec(con,"UPDATE artifacts SET checksum=?k,storage_locator=?l WHERE id='ui-pubmed-report'",k=put2$checksum,l=put2$locator)
 session$elapse(1600);session$flushReact()
 handoff<-output$search_import_handoff$html
 stopifnot(grepl("PubMed reported 3,160 records for this search; 3,151 unique records could be read.",handoff,fixed=TRUE))
 # A report that fails its integrity check gives no count, only the plain sentence.
 web_exec(con,"UPDATE artifacts SET checksum='0000' WHERE id='ui-pubmed-report'")
 session$elapse(1600);session$flushReact()
 handoff<-output$search_import_handoff$html
 stopifnot(!grepl("PubMed records retrieved.",handoff,fixed=TRUE),grepl("PubMed records were retrieved automatically",handoff,fixed=TRUE))
 # View PubMed result files finds this retrieval's files by job, so the view lists each file's job.
 v<-web_view(con,"local-researcher",projects$id,s)
 stopifnot("job_id"%in%names(v$artifacts),identical(v$artifacts$id[v$artifacts$job_id=="ui-running-pubmed"],"ui-pubmed-report"))
 # When the database check has passed, the end of Search & Import leads to Screening & Evidence.
 web_exec(con,"INSERT INTO jobs(id,project_id,version_id,engine_id,operation,idempotency_key,state,message,progress,attempts,created_at,updated_at) VALUES('ui-preflight',?p,?v,?e,'validate_database_inputs','ui-preflight','COMPLETE','Database inputs passed preflight.',100,1,?c,?c)",
   p=projects$id,v=active,e=eng,c=format(Sys.time(),"%Y-%m-%dT%H:%M:%OSZ",tz="UTC"))
 session$elapse(1600);session$flushReact()
 nxt<-output$search_next_step$html
 stopifnot(grepl("Search &amp; Import is complete for this version.",nxt,fixed=TRUE),grepl("continue_to_screening_bottom",nxt,fixed=TRUE),
   grepl("\u2713 Database inputs checked",output$preflight_action$html,fixed=TRUE))
 session$setInputs(continue_to_screening_bottom=1);session$flushReact()
 stopifnot(grepl("Search and database import are complete",output$notice,fixed=TRUE))
 web_exec(con,"DELETE FROM jobs WHERE id='ui-preflight'")
 web_exec(con,"DELETE FROM artifacts WHERE id='ui-pubmed-report'")
 web_exec(con,"DELETE FROM jobs WHERE id='ui-running-pubmed'")
 session$setInputs(version=active,generate_search=1);session$flushReact()
 stopifnot(grepl("AI service key",output$notice),nrow(web_query(con,"SELECT id FROM jobs WHERE operation='generate_search'"))==0L)
})
# Opening a review selects the newest version, but not an unapproved plan draft
# when approved work exists (the draft stays available in the list).
vv<-function(id,origin,kind="CANONICAL")data.frame(id=id,origin_kind=origin,kind=kind,stringsAsFactors=FALSE)
stopifnot(identical(srma_default_version(vv(c("v5","v4","v3"),c("MANUAL_DRAFT","ACTIVATED","MANUAL_DRAFT"))),"v4"),
 identical(srma_default_version(vv(c("v5","v4"),c("","ACTIVATED"))),"v5"),
 identical(srma_default_version(vv(c("v6","v5","v4"),c("MANUAL_DRAFT","","ACTIVATED"))),"v5"),
 identical(srma_default_version(vv(c("v2","v1"),c("MANUAL_DRAFT",""),c("CANONICAL","SEED"))),"v2"),
 identical(srma_default_version(vv("v1","MANUAL_DRAFT")),"v1"),
 identical(srma_default_version(vv(character(),character(),character())),character()))
DBI::dbDisconnect(con)
cat("PASS: UI manual concept save, canonical review, explicit confirmation, new approved version, credential fail-closed dispatch\n")
