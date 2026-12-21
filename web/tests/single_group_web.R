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
stopifnot(grepl('%in% c("PROP", "MEAN", "IR")', pc, fixed = TRUE))
# Korean labels for the new choices and result labels.
d <- jsonlite::read_json("web/ui/i18n_ko.json")
stopifnot(!is.null(d$exact[["Mean, one group"]]), !is.null(d$exact[["Pooled incidence rate"]]))
cat("single_group_web: PASS\n")
