# Web plan rule for a sensitivity analysis that adds studies (R/26 composite
# set). Real web_c1_plan; the saved evidence around it is a small stand-in.
source("web/load.R")
main <- "Mortality | 1 year | HR | Primary"; more <- "Mortality | 1 year | HR | Sensitivity"
m0 <- data.frame(analysis_group = c(main, more), meta_analysis_role = c("Primary", "Primary; Sensitivity"),
  analysis_set_type = c("standalone", "composite_sensitivity"), parent_analysis_group = c("", main),
  effect_measure = "HR", dataset_file = c("a.csv", "b.csv"), stringsAsFactors = FALSE)
m <- m0
rows <- function(ids) data.frame(outcome_row_id = ids, screening_id = ids, study_id = ids, outcome_name = "Mortality",
  final_timepoint = "1 year", design_class = "Observational", final_effect_measure = "HR", meta_input_type = "reported_effect", stringsAsFactors = FALSE)
sets <- list(a.csv = rows(c("S1", "S2")), b.csv = rows(c("S1", "S2", "S3", "S4")))
all <- lapply(c("S1", "S2", "S3", "S4"), function(i) list(outcome_row_id = i, screening_id = i, study_id = i, adjusted = "Yes",
  .verified_by = "x", verification_status = "Verified", human_include_in_planned_analysis = "Yes"))
root <- tempfile("csp-"); dir.create(file.path(root, "config"), recursive = TRUE); dir.create(file.path(root, "data/processed/meta_analysis_ready"), recursive = TRUE)
writeLines("analysis: {}", file.path(root, "config/project_config.yml"))
for (f in names(sets)) readr::write_csv(sets[[f]], file.path(root, "data/processed/meta_analysis_ready", f))
manifest <- stats::setNames(as.list(rep("h", 2)), file.path("data/processed/meta_analysis_ready", names(sets)))
web_c1_evidence <- function(...) list(version = list(root = root, manifest = manifest),
  packet = list(tables = list(Target_Outcome_Verification = all), included_reports = as.list(c("S1", "S2", "S3", "S4"))))
read0 <- web_c1_csv
web_c1_csv <- function(path) if (grepl("manifest.csv$", path)) m else if (grepl("rob_final", path)) data.frame(screening_id = c("S1", "S2", "S3", "S4")) else read0(path)
web_study_overlap_assert <- function(...) invisible(TRUE); web_copy_version <- function(...) invisible(TRUE)
saved <- NULL; web_c1_save <- function(con, settings, actor, p, v, root, x, ...) { saved <<- x; list(version_id = "new") }
parent <- NULL; stage <- "APPROVED"
web_c1_context <- function(...) list(packet = list(stage = stage, evidence_version = "V", plan = parent))
settings <- list(data_root = tempdir())
plan <- function(group, role, ids, p = "", drop = character()) tryCatch({
  web_c1_plan(NULL, settings, "x", "P", "V", list(group = group, row_ids = as.list(ids), role = role, outcome = "Mortality", definition = "d",
    timepoint = "1 year", design = "Observational", population = "p", estimate_basis = "ADJUSTED", methods = web_c1_methods(),
    exclusions = stats::setNames(as.list(rep("reason", length(drop))), drop), rationale = "r", parent_version = p,
    diagnostics = FALSE, exploratory = FALSE, moderators = list())); "" }, error = conditionMessage)
subset_rule <- "A linked subset must use its parent's verified rows."
stopifnot(plan(main, "PRIMARY", c("S1", "S2")) == ""); parent <- saved$plan
stopifnot(plan(more, "SENSITIVITY", c("S1", "S2", "S3", "S4"), "x") == "", length(saved$plan$row_ids) == 4L, saved$plan$parent_version == "x")
stopifnot(plan(more, "SENSITIVITY", c("S1", "S2", "S3"), "x", "S4") == "", length(saved$plan$row_ids) == 3L)
stopifnot(grepl("reason for every excluded", plan(more, "SENSITIVITY", c("S1", "S2", "S3"), "x")))
cat("ok - all added studies, or some of them with a reason for the rest\n")
# The relation must be the one R/26 recorded; nothing else may add studies.
for (r in c("SUBGROUP", "EXPLORATORY")) stopifnot(plan(more, r, c("S1", "S2", "S3", "S4"), "x") == subset_rule)
m$parent_analysis_group[2] <- "Another main analysis"; stopifnot(plan(more, "SENSITIVITY", c("S1", "S2", "S3", "S4"), "x") == subset_rule)
m <- m0; m$analysis_set_type[2] <- "standalone"; stopifnot(plan(more, "SENSITIVITY", c("S1", "S2", "S3", "S4"), "x") == subset_rule)
m <- m0[setdiff(names(m0), c("analysis_set_type", "parent_analysis_group"))]; stopifnot(plan(more, "SENSITIVITY", c("S1", "S2", "S3", "S4"), "x") == subset_rule)
m <- m0; stage <- "RESULT"; stopifnot(grepl("approved primary/secondary result", plan(more, "SENSITIVITY", c("S1", "S2", "S3", "S4"), "x")))
cat("ok - other roles, other main analyses and unapproved results are refused\n")
cat("composite_sensitivity_plan: PASS\n")
