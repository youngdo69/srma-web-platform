# Plan approval: a decision that removes an eligibility statement and adds it
# back (remove_value then append_unique on one path) is a composed change the
# canonical per-operation check reports as failed. The composed-path check
# must accept it even when another approved decision sets a one-element list,
# which YAML writes back as a scalar. Project-neutral fixture.
source("web/R/core.R")
ad <- new.env(parent = globalenv()); sys.source("web/adapter/initialization.R", ad)
e <- new.env(parent = globalenv())
for (f in c("R/utils/human_decision_patch_utils.R", "R/internal/approve_human_decisions.R",
  "R/internal/apply_human_decision_patches.R", "R/internal/verify_human_decision_application.R")) sys.source(f, e)

op <- function(path, operation, value) list(target = "project_config", path = as.list(path),
  operation = operation, value_json = value, match_key = "", match_value_json = "", rationale = "fixture")
decision <- function(id, option, ops) list(decision_id = id, question = paste("Choose", id),
  why_it_matters = "fixture", suggested_options = list(option, "Other"), recommended_option = option,
  recommendation_rationale = "fixture", affected_components = list("project_config"),
  option_patches = list(list(option = option, operations = ops),
    list(option = "Other", operations = list(op(c("eligibility", "language_restriction"), "set", '"Other"')))))
keep <- '"Reports the coefficient with the number of participants."'
decisions <- e$normalize_hd_records(list(
  decision("HD01_METRIC", "Primary metric only", list(
    op(c("research_question", "outcomes", "primary"), "set", '["Within-study coefficient"]'),
    op(c("eligibility", "inclusion"), "remove_value", keep),
    op(c("eligibility", "inclusion"), "append_unique", keep))),
  decision("HD02_LANGUAGE", "No restriction", list(
    op(c("eligibility", "language_restriction"), "set", '"No restriction"')))))
responses <- lapply(decisions, function(d) list(decision_id = d$decision_id,
  selected_option = d$recommended_option, status = "approved", approved_at = "2026-12-22",
  approval_source = "fixture"))
project <- list(project = list(project_id = "fixture"),
  research_question = list(outcomes = list(primary = "Old outcome")),
  eligibility = list(inclusion = list("Human participants.", "Reports the coefficient with the number of participants."),
    language_restriction = "Undecided"))
search <- list(search = list(concepts = list(list(concept_id = "c1", free_text_terms = list("term")))))
e$validate_human_decision_approvals(decisions, responses)
plan <- e$build_selected_patch_plan(decisions, responses)
result <- e$apply_human_decision_patch_plan(project, search, plan)
dir <- tempfile("hd-"); dir.create(dir)
pf <- file.path(dir, "project.yml"); sf <- file.path(dir, "search.yml")
yaml::write_yaml(result$project_config, pf); yaml::write_yaml(result$search_terms, sf)
v <- e$verify_human_decision_application(decisions, responses, plan, result, pf, sf)
stopifnot(!isTRUE(v$passed),
  isTRUE(ad$web_hd_composed_verification_ok(e, v, plan, result, project, search, pf, sf)))
# A real difference on disk is still refused.
bad <- result$project_config; bad$eligibility$language_restriction <- "Changed"
yaml::write_yaml(bad, pf)
stopifnot(!isTRUE(ad$web_hd_composed_verification_ok(e, v, plan, result, project, search, pf, sf)))
cat("hd_composed_verification: PASS\n")
