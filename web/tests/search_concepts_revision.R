# Search concepts revised after the review plan was activated: the approved
# concepts are read back, edited, saved as a new version, reviewed and
# activated again. The plan stays as approved, the revision is approved at
# activation, a final registration decision is carried forward, and the earlier version keeps its own concepts.
source("web/load.R");source("web/tests/fixture.R")
reject<-function(expr){e<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(e,"error"));invisible(e)}
ok<-function(cond,msg){if(!isTRUE(cond))stop("FAIL: ",msg);cat("PASS:",msg,"\n")}
s<-web_settings(data_root=tempfile("concept-revision-"));con<-web_db(s);web_migrate(con,s);web_local_identity(con)
actor<-"local-researcher"
f<-web_fixture(tempfile("concept-revision-source-"),"revision-fixture")
v<-web_import_project(con,s,actor,"local-workspace",f,configuration_only=TRUE,draft_gates=TRUE)
concept<-function(id,terms)list(concept_id=id,label=id,role=id,required=TRUE,free_text_terms=as.list(terms),
  abbreviations=list(),spelling_variants=list(),controlled_vocabulary=list(pubmed_mesh_candidates=list(),embase_emtree_candidates=list()))
terms<-list(project=list(id="revision-fixture",title="Synthetic fixture",short_name="Fixture"),
  search=list(concepts=list(concept("condition","syntheticqa aneurysm"),concept("procedure",c("syntheticqa repair"))),
  combination=list(operator_between_concepts="AND",notes="Explicit fixture"),outcome_terms_policy="Human supplied"),
  validation=list(known_relevant_ids=list(),controlled_vocabulary_requires_verification=TRUE))
draft<-web_manual_concepts(con,s,actor,v$project_id,v$version_id,yaml::as.yaml(terms))
approved<-web_activate_draft(con,s,actor,draft$project_id,draft$version_id,list(),TRUE)
reg<-web_query(con,"SELECT id FROM gates WHERE version_id=?v AND gate_type='protocol_registration'",v=approved$version_id)
for(g in reg$id)web_decide_gate(con,actor,approved$project_id,g,"APPROVED","Registration status: Registered\nRegistry: PROSPERO\nRegistration ID: CRD000000000 (synthetic)")

# ---- the approved concepts are read back -----------------------------------
cur<-web_search_concepts(con,s,actor,approved$project_id,approved$version_id)
y<-yaml::yaml.load(cur$terms)
y0<-y
ok(identical(unlist(y$search$concepts[[2]]$free_text_terms),"syntheticqa repair"),"the approved search concepts are read from the activated version")
idn<-paste(readLines("web/R/identity.R",warn=FALSE),collapse="\n")
ok(grepl('search_concepts=c("project_id","version_id")',idn,fixed=TRUE)&&grepl('"initialization_review", "search_concepts", "view"',idn,fixed=TRUE)&&
  grepl("search_concepts=do.call(web_search_concepts",idn,fixed=TRUE),"search_concepts is a read-only request of the web page")
web_exec(con,"INSERT INTO app_users VALUES('outsider','outsider')")
reject(web_search_concepts(con,s,"outsider",approved$project_id,approved$version_id))
ok(TRUE,"a user outside the workspace cannot read the concepts")

# ---- revise: add procedure terms, save, review, activate again -------------
y$search$concepts[[2]]$free_text_terms<-list("syntheticqa repair","syntheticqa stent graft*","syntheticqa complex repair")
revised<-web_manual_concepts(con,s,actor,approved$project_id,approved$version_id,yaml::as.yaml(y))
ok(!identical(revised$version_id,approved$version_id),"the revised concepts are saved as a new version")
# The draft holds the revision for review. Its config/search_terms.yml is
# still the earlier approved copy, so it cannot create searches (they would
# ignore the revision) and the plan review is asked again.
g<-web_query(con,"SELECT gate_type,status FROM gates WHERE version_id=?v",v=revised$version_id)
ok(all(g$status[g$gate_type=="configuration_human_review"]=="PENDING"),"the plan review is asked again for revised concepts")
ok(all(g$status[g$gate_type=="protocol_registration"]=="APPROVED"),"the final registration decision is carried to the draft")
for(op in c("generate_search","retrieve_pubmed")){e<-reject(web_require_activated(con,revised$project_id,revised$version_id,op))
  ok(grepl("not approved yet",conditionMessage(e))&&identical(e$code,"USER_ACTION_REQUIRED"),paste(op,"is refused until the revised plan is approved"))}
web_require_activated(con,approved$project_id,approved$version_id,"generate_search")
ok(TRUE,"the activated version can still create searches")
review<-web_initialization_review(con,s,actor,revised$project_id,revised$version_id)
ok(!length(review$decisions)&&grepl("syntheticqa stent graft*",review$terms,fixed=TRUE),"the review shows the revised concepts and no new decisions")
again<-web_activate_draft(con,s,actor,revised$project_id,revised$version_id,list(),TRUE)
g<-web_query(con,"SELECT gate_type,status,rationale FROM gates WHERE version_id=?v",v=again$version_id)
ok(nrow(g)==4L&&all(g$status=="APPROVED"),"the revised plan is approved at activation, ready to create searches")
ok(all(grepl("^Registration status: Registered",g$rationale[g$gate_type=="protocol_registration"])),"the final registration decision is carried forward")
now<-yaml::yaml.load(web_search_concepts(con,s,actor,again$project_id,again$version_id)$terms)
ok(identical(unlist(now$search$concepts[[2]]$free_text_terms),c("syntheticqa repair","syntheticqa stent graft*","syntheticqa complex repair")),
  "after activation the new version searches with the revised concepts")
before<-yaml::yaml.load(web_search_concepts(con,s,actor,approved$project_id,approved$version_id)$terms)
ok(identical(unlist(before$search$concepts[[2]]$free_text_terms),"syntheticqa repair"),"the earlier version keeps its own concepts")
ok(identical(web_edit_configuration(con,s,actor,again$project_id,again$version_id)$project$title,
  web_edit_configuration(con,s,actor,approved$project_id,approved$version_id)$project$title),"the approved plan is unchanged")
# ---- saving unchanged concepts is refused; going back still activates ------
e<-reject(web_manual_concepts(con,s,actor,again$project_id,again$version_id,web_search_concepts(con,s,actor,again$project_id,again$version_id)$terms))
ok(grepl("unchanged",conditionMessage(e))&&identical(e$code,"USER_ACTION_REQUIRED"),"saving the concepts without a change is refused with a plain message")
# Back to the first concepts: the plan and terms equal an approved version, so
# the new version may already carry that approval; activation must not
# try to decide the carried gate again (decided gates are immutable).
back<-web_manual_concepts(con,s,actor,again$project_id,again$version_id,yaml::as.yaml(y0))
backed<-web_activate_draft(con,s,actor,back$project_id,back$version_id,list(),TRUE)
g<-web_query(con,"SELECT gate_type,status FROM gates WHERE version_id=?v",v=backed$version_id)
ok(nrow(g)==4L&&all(g$status=="APPROVED"),"returning to earlier approved concepts activates without an error")
bad<-y;bad$search$concepts<-list()
reject(web_manual_concepts(con,s,actor,again$project_id,again$version_id,yaml::as.yaml(bad)))
ok(TRUE,"an empty concept list is refused")

# ---- the web page offers the revision after activation ---------------------
ui<-paste(readLines("web/ui/app.R",warn=FALSE),collapse="\n")
ok(grepl('request("search_concepts", list(project_id = input$project, version_id = input$version))',ui,fixed=TRUE)&&
  grepl('shiny::textAreaInput("revise_terms"',ui,fixed=TRUE)&&grepl('shiny::actionButton("save_revised_terms"',ui,fixed=TRUE),
  "Search & Import shows the approved concepts for revision after activation")
ok(grepl('if (identical(origin_kind, "MANUAL_DRAFT")) {',ui,fixed=TRUE)&&grepl("Next step: approve the revised plan",ui,fixed=TRUE)&&
  grepl("Revised search concepts are waiting for approval",ui,fixed=TRUE),
  "a draft version shows one next step (approve the plan) instead of the setup controls")
ok(grepl("save_concepts(input$revise_terms)",ui,fixed=TRUE),"the revision is saved through the same reviewed route as other concepts")
ok(grepl("input[type=checkbox] { outline:2px solid #1e8e3e;",ui,fixed=TRUE),"every checkbox has a green ring so confirmations stand out")
# Shiny does not bind a button whose id is still bound in another output, so
# one button id must never be defined in two different renderUI outputs.
ui_lines<-readLines("web/ui/app.R",warn=FALSE)
# Top-level server statements (4-space indent); buttons count only inside an output's own statement
# (buttons in helper functions are attributed to no output, avoiding false alarms).
stmt_starts<-grep("^    [A-Za-z.]",ui_lines)
out_starts<-grep("^    output\\$[A-Za-z0-9_]+ <- shiny::render",ui_lines)
joined<-paste0(ui_lines,ifelse(grepl("actionButton\\(\\s*$",ui_lines),c(ui_lines[-1],""),""))
btn_lines<-grep("shiny::actionButton\\(\\s*\"[A-Za-z0-9_]+\"",joined)
btn_ids<-sub(".*shiny::actionButton\\(\\s*\"([A-Za-z0-9_]+)\".*","\\1",joined[btn_lines])
btn_out<-vapply(btn_lines,function(l){s<-stmt_starts[stmt_starts<l];s<-if(length(s)) max(s) else 0L;if(s %in% out_starts) s else NA_integer_},integer(1))
keep<-!is.na(btn_out)
cross<-names(Filter(function(v) length(unique(v))>1L,split(btn_out[keep],btn_ids[keep])))
ok(!length(cross),paste("button ids used in two outputs:",paste(cross,collapse=", ")))
ko<-jsonlite::fromJSON("web/ui/i18n_ko.json")$exact
ok(all(c("Revise search concepts","Search concepts (YAML format)","Save revised concepts for review","Next step: approve the revised plan","Revised search concepts are waiting for approval","Go to Search & Import") %in% names(ko)),"Korean labels exist")
DBI::dbDisconnect(con)
cat("search_concepts_revision: PASS\n")
