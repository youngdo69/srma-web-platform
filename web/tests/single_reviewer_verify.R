# Single-reviewer verification: the verification mode must reach the manuscript
# fact registry, and the verify gate must keep second-person verification as
# the default (self-verification only with explicit choice + reason).
`%||b2%` <- function(a, b) if (is.null(a)) b else a
source("web/R/manuscript_render.R")
row <- function(v, mode = NULL) list(.verified_by = v, .verification_mode = mode)
src <- function(rows) list(evidence_version = "v1",
  evidence = list(tables = list(Target_Outcome_Verification = rows)))

# No verified rows -> no fact.
stopifnot(is.null(web_c2_verification_mode_fact(src(list(row(NULL))))))
# Legacy verified rows (no recorded mode) are independent.
f <- web_c2_verification_mode_fact(src(list(row("b"), row("c"))))
stopifnot(grepl("all 2 verified extraction records were verified by a second, independent reviewer", f$value, fixed = TRUE))
# Any single-reviewer row is reported as a limitation with exact counts.
f <- web_c2_verification_mode_fact(src(list(row("a", "SINGLE_REVIEWER"), row("b", "INDEPENDENT"), row(NULL))))
stopifnot(grepl("1 of 2 verified extraction records", f$value, fixed = TRUE),
          grepl("limitation", f$value, fixed = TRUE), identical(f$version, "v1"))

# Gate source contract: default stays second-person; single mode needs reason >= 15.
g <- paste(readLines("web/R/evidence.R", warn = FALSE), collapse = "\n")
stopifnot(grepl("A second person must independently verify extracted values.", g, fixed = TRUE),
          grepl("isTRUE(single_reviewer)&&nchar(reason)>=15L", g, fixed = TRUE),
          grepl('row$.verification_mode<-if(same)"SINGLE_REVIEWER" else "INDEPENDENT"', g, fixed = TRUE))
i <- paste(readLines("web/R/identity.R", warn = FALSE), collapse = "\n")
stopifnot(grepl('"single_reviewer","single_reviewer_reason"', i, fixed = TRUE))
cat("single_reviewer_verify: PASS\n")
