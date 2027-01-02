# A sensitivity analysis that adds studies to the main analysis, through the
# canonical engine (R/26, R/27). Run with the scientific runtime. Values are
# synthetic. What is checked:
# 1. R/26 finishes when the two set names share their first 31 characters
#    (Excel sheet names); each set keeps its own sheet.
# 2. The sensitivity set is the main studies plus the added ones, and R/27
#    pools both sets.
.libPaths(c(file.path(getwd(), "renv/library/windows/R-4.6/x86_64-w64-mingw32"), .libPaths()))
engine <- getwd()
source("web/R/core.R")
source("web/tests/fixture.R")
root <- web_fixture(tempfile("cs-"))
dir.create(file.path(root, "R/utils"), recursive = TRUE)
file.copy(list.files(file.path(engine, "R/utils"), full.names = TRUE), file.path(root, "R/utils"))
name <- "Long-term all-cause mortality after one year of follow-up"
main <- paste(name, "HR", "Primary", sep = " | "); more <- paste(name, "HR", "Sensitivity", sep = " | ")
row <- function(id, group, role, est, lo, hi) data.frame(
  screening_id = id, outcome_row_id = paste0("row-", id), study_id = id, study_label = id, outcome_name = name,
  analysis_group = group, meta_analysis_role = role, parent_analysis_group = if (role == "Primary") "" else main,
  verification_status = "Verified", human_include_in_planned_analysis = "Yes",
  human_verified_study_design = "Retrospective cohort study", human_verified_timepoint = "5 years",
  human_verified_data_type = "reported_effect", human_verified_effect_measure = "HR",
  human_verified_effect_estimate = est, human_verified_lower_ci = lo, human_verified_upper_ci = hi,
  human_verified_adjusted = "Yes", stringsAsFactors = FALSE)
rows <- rbind(row("S1", main, "Primary", "2.0", "1.2", "3.3"), row("S2", main, "Primary", "1.5", "1.0", "2.2"),
  row("S3", more, "Sensitivity", "1.8", "1.1", "2.9"), row("S4", more, "Sensitivity", "1.3", "0.8", "2.1"))
dir <- file.path(root, "results/extraction/targeted_human_verification")
dir.create(dir, recursive = TRUE, showWarnings = FALSE)
wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "Target_Outcome_Verification")
openxlsx::writeData(wb, "Target_Outcome_Verification", "Targeted Human Verification (synthetic test)", startRow = 1)
openxlsx::writeData(wb, "Target_Outcome_Verification", rows, startRow = 3)
openxlsx::saveWorkbook(wb, file.path(dir, "targeted_human_verification.xlsx"), overwrite = TRUE)
old <- setwd(root)
run <- function(script) invisible(utils::capture.output(sys.source(file.path(engine, "R", script), new.env(parent = globalenv()))))
setTimeLimit(elapsed = 120, transient = TRUE)
run("26_finalize_human_verified_extraction.R")
setTimeLimit()
m <- utils::read.csv("data/processed/meta_analysis_ready/meta_analysis_manifest.csv", stringsAsFactors = FALSE, na.strings = "")
s <- m[m$analysis_group == more, ]
stopifnot(nrow(m) == 2L, s$analysis_set_type == "composite_sensitivity", s$parent_analysis_group == main, s$study_count == 4L,
  m$study_count[m$analysis_group == main] == 2L)
books <- list.files("results", "[.]xlsx$", recursive = TRUE, full.names = TRUE)
sheets <- unlist(lapply(setdiff(books, grep("targeted_human", books, value = TRUE)), openxlsx::getSheetNames))
sets <- grep("^long-term", sheets, value = TRUE, ignore.case = TRUE)
stopifnot(length(sets) == 2L, !anyDuplicated(tolower(sets)), all(nchar(sets) <= 31L), any(grepl("_2$", sets)))
cat("ok - R/26 finishes with two long set names and keeps both sheets\n")
run("27_run_universal_meta_analysis.R")
ex <- utils::read.csv("results/meta_analysis/meta_analysis_execution_summary.csv", stringsAsFactors = FALSE)
k <- vapply(list.files("results/meta_analysis", "^meta_analysis_summary.csv$", recursive = TRUE, full.names = TRUE),
  function(p) as.integer(utils::read.csv(p)$studies), integer(1))
stopifnot(nrow(ex) == 2L, all(ex$status == "PASS"), setequal(k, c(2L, 4L)))
cat("ok - R/27 pools the main set and the main set plus the added studies\n")
setwd(old)
cat("composite_sensitivity: PASS\n")
