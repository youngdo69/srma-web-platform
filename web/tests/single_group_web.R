# Single-group mean (MEAN) and incidence rate (IR) in the Web evidence and
# analysis steps: PDF result kinds, the suggested measure, the one-group
# rules at harmonization, the verified-value summary and the GRADE start.
source("web/load.R")
env <- new.env(); sys.source("web/adapter/pdf_results.R", envir = env)
stopifnot(all(c("single_mean", "incidence_rate") %in% env$web_pdf_result_kinds()))

# The measure is suggested only when the raw one-group inputs exist.
row <- function(...) c(list(.row_id = "R1"), list(...))
g <- function(kind, src) list(result_kind = kind, reported_effect_measure = "", sources = list(src))
m <- web_b2_resolve_effect_measure(g("single_mean", row(intervention_mean = "7.9", intervention_sd = "1.2",
  intervention_n = "120")), "R1")
stopifnot(identical(m$measure, "MEAN"), identical(m$status, "ANALYSIS_CANDIDATE"))
r <- web_b2_resolve_effect_measure(g("incidence_rate", row(intervention_events = "12",
  intervention_person_time = "1850")), "R1")
stopifnot(identical(r$measure, "IR"))
none <- web_b2_resolve_effect_measure(g("incidence_rate", row(intervention_events = "12")), "R1")
stopifnot(identical(none$measure, ""))

# Verified values read as one group, with the unit.
v <- function(...) c(list(verification_status = "Verified", .verified_by = "reviewer"), list(...))
stopifnot(identical(web_b2_verified_numerical_summary(v(human_verified_effect_measure = "MEAN",
  human_verified_intervention_mean = "7.9", human_verified_intervention_sd = "1.2",
  human_verified_intervention_n = "120", human_verified_unit = "%")), "Mean 7.9 (SD 1.2, n=120) %"),
  identical(web_b2_verified_numerical_summary(v(human_verified_effect_measure = "IR",
  human_verified_intervention_events = "12", human_verified_intervention_person_time = "1850",
  human_verified_unit = "person-years")), "12 events / 1850 person-years"))

# Harmonization keeps each one-group measure to its own result kind, and a
# "single_mean" source row is not mistaken for a two-group continuous one.
ev <- paste(readLines("web/R/evidence.R", warn = FALSE), collapse = "\n")
stopifnot(grepl('if(identical(a$effect_measure,"MEAN"))row$data_type<-"single_mean"', ev, fixed = TRUE),
  grepl('if(identical(a$effect_measure,"IR"))row$data_type<-"incidence_rate"', ev, fixed = TRUE),
  grepl('if(!single_dt&&grepl("continuous|mean",dt)', ev, fixed = TRUE),
  grepl('"human_verified_intervention_person_time"', ev, fixed = TRUE))
an <- paste(readLines("web/R/analysis.R", warn = FALSE), collapse = "\n")
stopifnot(grepl('"raw_single_mean","raw_incidence_rate"', an, fixed = TRUE))
# GRADE starts High for an overall single-group estimate.
pc <- paste(readLines("web/R/protocol_certainty.R", warn = FALSE), collapse = "\n")
stopifnot(grepl('%in% c("PROP", "MEAN", "IR", "COR")', pc, fixed = TRUE))
# Korean labels for the new choices and result labels.
d <- jsonlite::read_json("web/ui/i18n_ko.json")
stopifnot(!is.null(d$exact[["Mean, one group"]]), !is.null(d$exact[["Pooled incidence rate"]]))
# A DERIVED value without its raw value names the row (person-time derived
# from a reported rate is common for incidence rates), in English and Korean.
ad <- new.env(); sys.source("web/adapter/evidence.R", envir = ad)
lab <- ad$web_b2_row_label(list(study_id = "Beshir 2019", screening_id = "SCR_1", outcome_name = "Incident TB"))
stopifnot(identical(lab, "Beshir 2019 (Incident TB)"), identical(ad$web_b2_row_label(list(screening_id = "SCR_1")), "SCR_1"))
msg <- paste0("Enter the raw value as reported and the transformation rule for the DERIVED value of ", lab, ".")
pat <- Filter(function(p) grepl("raw value as reported", p[[1]], fixed = TRUE), d$patterns)[[1]]
ko <- sub(paste0("^", pat[[1]], "$"), gsub("\\$([0-9])", "\\\\\\1", pat[[2]]), msg, perl = TRUE)
stopifnot(identical(ko, "Beshir 2019 (Incident TB)의 DERIVED 값에 보고된 원래 값과 변환 규칙을 입력하세요."))
stopifnot(grepl("web_b2_row_label(row)", paste(readLines("web/adapter/evidence.R", warn = FALSE), collapse = "\n"), fixed = TRUE))
# The Manuscript page moves an analysis version (selected right after the
# analysis) to the study-data version it analysed, as it does for networks.
ms <- paste(readLines("web/ui/manuscript.R", warn = FALSE), collapse = "\n")
mv <- regmatches(ms, regexpr("manuscript_move_to_evidence<-function\\(\\) \\{[\\s\\S]*?\\n \\}", ms, perl = TRUE))
stopifnot(length(mv) == 1L, grepl('request("nma_view"', mv, fixed = TRUE), grepl('request("analysis_view"', mv, fixed = TRUE),
  grepl("updateSelectInput(session,\"version\",selected=ev)", mv, fixed = TRUE))
# The Meta-analysis page preselects the newest finished run, so "Save result"
# does not fail with a version message when no run was picked.
an <- paste(readLines("web/ui/analysis.R", warn = FALSE), collapse = "\n")
stopifnot(grepl('sel<-if(length(keep)&&keep %in% j$id)keep else if(nrow(j))j$id[[1L]] else character()', an, fixed = TRUE),
  grepl('j<-j[order(j$created_at,decreasing=TRUE),,drop=FALSE]', an, fixed = TRUE))
cat("single_group_web: PASS\n")
