# R/26 finalization must require Step 4 synthesis outputs bound to the current
# (verified) numbers; otherwise Analysis is blocked after extraction has closed.
g <- paste(readLines("web/R/evidence.R", warn = FALSE), collapse = "\n")
i <- regexpr('identical(operation,"finalize_extraction")', g, fixed = TRUE)
block <- substr(g, i, i + 3000)
stopifnot(i > 0,
  grepl('identical(ex$source_digest,web_b2_synthesis_source_digest(c$packet))', block, fixed = TRUE),
  grepl("Generate synthesis outputs", block, fixed = TRUE))
# The digest covers the verified outcome rows, so any later edit makes outputs stale.
stopifnot(grepl("x$tables$Target_Outcome_Verification),algo=\"sha256\"", g, fixed = TRUE))
cat("synthesis_fresh_guard: PASS\n")
