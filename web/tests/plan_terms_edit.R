# Plan approval with a direct edit of the prepared search concepts
# (2026-12-25). Only the parts the researcher changed count as the edit, so a
# decision that touches another part of the search concepts no longer blocks
# approval, and the edit is added on top of what the decisions produced.
# Project-neutral fixture.
if (dir.exists("web/.library")) .libPaths(c(normalizePath("web/.library"), .libPaths()))
source("web/load.R")
concept <- function(id, terms) list(concept_id = id, label = id, role = id, required = TRUE,
  free_text_terms = as.list(terms), abbreviations = list(), spelling_variants = list(),
  controlled_vocabulary = list(pubmed_mesh_candidates = list("Heading A"), embase_emtree_candidates = list()))
original <- list(project = list(id = "review-1", title = "T"),
  search = list(concepts = list(concept("condition", c("disease a", "broad disease")), concept("procedure", c("repair b", "generic repair"))),
    combination = list(operator_between_concepts = "AND", notes = "Two concepts. A decision addresses a third."),
    outcome_terms_policy = "None"),
  validation = list(known_relevant_ids = list(), controlled_vocabulary_requires_verification = TRUE))
edited <- original
edited$search$concepts[[1]]$free_text_terms <- list("disease a")
edited$search$concepts[[2]]$free_text_terms <- list("repair b")
ch <- web_terms_edit_changes(original, edited)
stopifnot(length(ch) == 2L, identical(vapply(ch, `[[`, character(1), "record"), c("condition", "procedure")),
  all(vapply(ch, function(x) identical(x$path, "search.concepts"), logical(1))),
  !length(web_terms_edit_changes(original, original)))
# A decision like "keep two concepts": removes a third concept record and resets the notes.
op_remove <- list(target = "search_terms", path = list("search", "concepts"), operation = "remove_record_by_key",
  value_json = "", match_key = "concept_id", match_value_json = '"prognostic_factor"')
op_notes <- list(target = "search_terms", path = list("search", "combination", "notes"), operation = "set",
  value_json = '"Two concepts."', match_key = "", match_value_json = "")
op_add <- list(target = "search_terms", path = list("search", "concepts"), operation = "append_record",
  value_json = '{"concept_id":"prognostic_factor","label":"x"}', match_key = "", match_value_json = "")
decision <- list(decision_id = "HD06", option_patches = list(
  list(option = "Two concepts", operations = list(op_remove, op_notes)),
  list(option = "Three concepts", operations = list(op_add, op_notes))))
refused <- function(expr) inherits(tryCatch({force(expr); NULL}, error = identity), "error")
stopifnot(!refused(web_assert_no_edit_decision_conflicts(list(decision), list(HD06 = "Two concepts"), "search_terms", ch)),
  !refused(web_assert_no_edit_decision_conflicts(list(decision), list(HD06 = "Three concepts"), "search_terms", ch)))
# Changing the same part as the decision is still refused, with a plain message.
notes_edit <- edited; notes_edit$search$combination$notes <- "My notes."
e <- tryCatch(web_assert_no_edit_decision_conflicts(list(decision), list(HD06 = "Two concepts"), "search_terms",
  web_terms_edit_changes(original, notes_edit)), error = identity)
stopifnot(inherits(e, "error"), grepl("A direct edit changes the same part of the plan as a decision you chose.", conditionMessage(e), fixed = TRUE),
  grepl("search_terms (HD06)", conditionMessage(e), fixed = TRUE))
third <- original; third$search$concepts[[3]] <- concept("prognostic_factor", "factor c")
stopifnot(refused(web_assert_no_edit_decision_conflicts(list(decision), list(HD06 = "Three concepts"), "search_terms",
  web_terms_edit_changes(original, third))),
  refused(web_assert_no_edit_decision_conflicts(list(decision), list(HD06 = "Two concepts"), "search_terms",
  web_terms_edit_changes(original, third))))
# Without the changed parts (older callers), any search-concept edit overlaps as before.
stopifnot(refused(web_assert_no_edit_decision_conflicts(list(decision), list(HD06 = "Two concepts"), "search_terms")))
# Composition: the decision's notes and the researcher's concept edits both survive.
decided <- original; decided$search$combination$notes <- "Two concepts."
final <- web_terms_apply_changes(decided, ch)
stopifnot(identical(final$search$combination$notes, "Two concepts."),
  identical(final$search$concepts[[1]]$free_text_terms, list("disease a")),
  identical(final$search$concepts[[2]]$free_text_terms, list("repair b")),
  identical(final$search$concepts[[1]]$controlled_vocabulary, original$search$concepts[[1]]$controlled_vocabulary))
# Added and removed records and fields.
removed <- original; removed$search$concepts <- removed$search$concepts[1]
x <- web_terms_apply_changes(decided, web_terms_edit_changes(original, removed))
stopifnot(length(x$search$concepts) == 1L, identical(x$search$concepts[[1]]$concept_id, "condition"))
x <- web_terms_apply_changes(decided, web_terms_edit_changes(original, third))
stopifnot(identical(vapply(x$search$concepts, `[[`, character(1), "concept_id"), c("condition", "procedure", "prognostic_factor")))
extra <- original; extra$validation$known_relevant_ids <- list("12345"); extra$search$outcome_terms_policy <- NULL
x <- web_terms_apply_changes(decided, web_terms_edit_changes(original, extra))
stopifnot(identical(x$validation$known_relevant_ids, list("12345")), is.null(x$search$outcome_terms_policy),
  identical(x$search$combination$notes, "Two concepts."))
# The pipeline uses the changed parts in both phases.
src <- paste(readLines("web/R/pipeline.R", warn = FALSE), collapse = "\n")
stopifnot(grepl("web_terms_edit_changes(original_terms, edit_preview$terms)", src, fixed = TRUE),
  grepl("web_assert_no_edit_decision_conflicts(review$decisions, selections, edited_fields, terms_changes)", src, fixed = TRUE),
  grepl("activated_terms <- web_terms_apply_changes(activated_terms, terms_changes)", src, fixed = TRUE))
# The approval screen says what is missing.
app <- paste(readLines("web/ui/app.R", warn = FALSE), collapse = "\n")
ko <- jsonlite::fromJSON("web/ui/i18n_ko.json", simplifyVector = FALSE)
box <- "Tick the box above the button to confirm that you reviewed the plan, then approve again."
stopifnot(grepl(box, app, fixed = TRUE), box %in% names(ko$exact),
  grepl("Choose an option for every decision before approving: ", app, fixed = TRUE),
  any(vapply(ko$patterns, function(p) startsWith(p[[1]], "A direct edit changes the same part"), logical(1))),
  any(vapply(ko$patterns, function(p) startsWith(p[[1]], "Choose an option for every decision"), logical(1))))
# End to end through the canonical activation: a decision that sets the
# combination notes plus a direct edit of one concept's terms.
source("web/tests/fixture.R")
st <- web_settings(data_root = tempfile("terms-edit-")); con <- web_db(st); web_migrate(con, st); web_local_identity(con)
f <- web_fixture(tempfile("terms-edit-source-"), "terms-edit-fixture")
cfg <- yaml::read_yaml(file.path(f, "config/project_config.yml")); cfg$search$databases <- list(pubmed = TRUE)
yaml::write_yaml(cfg, file.path(f, "config/project_config.yml"))
v <- web_import_project(con, st, "local-researcher", "local-workspace", f, configuration_only = TRUE, draft_gates = TRUE)
terms <- list(project = list(id = "terms-edit-fixture", title = "Synthetic fixture", short_name = "Fixture"),
  search = list(concepts = lapply(c("population", "intervention"), function(x) list(concept_id = x, label = x, role = x, required = TRUE,
    free_text_terms = list(paste0("syntheticqa", x), paste0("broadqa", x)), abbreviations = list(), spelling_variants = list(),
    controlled_vocabulary = list(pubmed_mesh_candidates = list(), embase_emtree_candidates = list()))),
    combination = list(operator_between_concepts = "AND", notes = "Explicit fixture"), outcome_terms_policy = "Human supplied"),
  validation = list(known_relevant_ids = list(), controlled_vocabulary_requires_verification = TRUE))
draft <- web_manual_concepts(con, st, "local-researcher", v$project_id, v$version_id, yaml::as.yaml(terms))
r <- tempfile("terms-edit-draft-"); dir.create(r); web_copy_version(con, st, "local-researcher", draft$project_id, draft$version_id, r)
hd <- list(decision_id = "HD001", question = "Keep two concepts?", why_it_matters = "Structural test only",
  suggested_options = list("Two", "Three"), recommended_option = "Two", recommendation_rationale = "Test",
  option_patches = list(
    list(option = "Two", operations = list(list(target = "search_terms", path = list("search", "combination", "notes"),
      operation = "set", value_json = '"Two concepts kept by decision"'))),
    list(option = "Three", operations = list(list(target = "search_terms", path = list("search", "combination", "notes"),
      operation = "set", value_json = '"Three concepts"')))))
yaml::write_yaml(list(human_decisions_required = list(hd)), file.path(r, "config/generated/initialization_decisions_required.yml"))
decided <- web_import_project(con, st, "local-researcher", "local-workspace", r, configuration_only = TRUE, draft_gates = TRUE)
review <- web_initialization_review(con, st, "local-researcher", decided$project_id, decided$version_id)
edited_terms <- yaml::yaml.load(review$terms)
edited_terms$search$concepts[[2]]$free_text_terms <- list("syntheticqaintervention")
approved <- web_activate_draft(con, st, "local-researcher", decided$project_id, decided$version_id,
  list(HD001 = "Two"), TRUE, edits = list(search_terms = yaml::as.yaml(edited_terms)))
out <- tempfile("terms-edit-out-"); dir.create(out); web_copy_version(con, st, "local-researcher", approved$project_id, approved$version_id, out)
active <- yaml::read_yaml(file.path(out, "config/search_terms.yml"))
stopifnot(identical(active$search$combination$notes, "Two concepts kept by decision"),
  identical(unlist(active$search$concepts[[2]]$free_text_terms), "syntheticqaintervention"),
  identical(unlist(active$search$concepts[[1]]$free_text_terms), c("syntheticqapopulation", "broadqapopulation")))
# Editing the notes as well is refused before anything is saved.
edited_terms$search$combination$notes <- "Edited notes"
e <- tryCatch(web_activate_draft(con, st, "local-researcher", decided$project_id, decided$version_id,
  list(HD001 = "Two"), TRUE, edits = list(search_terms = yaml::as.yaml(edited_terms))), error = identity)
stopifnot(inherits(e, "error"), grepl("search_terms (HD001)", conditionMessage(e), fixed = TRUE))
cat("plan_terms_edit: PASS\n")
