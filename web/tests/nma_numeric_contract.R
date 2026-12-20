# The NMA output check (web/adapter/nma.R) passes for a clean run and catches
# any change: edited values, CSV/workbook mismatch, extra or missing files.
source("web/tests/fixtures/nma_fixture.R")
data(smokingcessation)
s <- smokingcessation; s$study <- sprintf("S%02d", seq_len(nrow(s)))
arms <- nma_wide_to_arms(s, "study", c("treat1", "treat2", "treat3"),
  list(n = c("n1", "n2", "n3"), events = c("event1", "event2", "event3")))
fresh <- function() nma_run(nma_spec(), arms)
expect_fail <- function(root, pattern) {
  msg <- tryCatch({ web_nma_numeric_contract(root); "" }, error = function(e) conditionMessage(e))
  if (!grepl(pattern, msg, fixed = TRUE)) stop("Expected failure \"", pattern, "\", got: \"", msg, "\"")
}
summary_path <- function(r) file.path(r$out, "nma_result_summary.json")
rehash <- function(r, rel) {  # simulate a consistent-looking but edited output
  j <- jsonlite::read_json(summary_path(r), simplifyVector = FALSE)
  j$output_sha256[[rel]] <- web_sha(file.path(r$out, rel))
  jsonlite::write_json(j, summary_path(r), auto_unbox = TRUE, null = "null", pretty = TRUE, digits = NA)
}

r <- fresh()
ok <- web_nma_numeric_contract(r$root)
stopifnot(identical(ok$status, "PASS"), length(ok$output_sha256) == 15)  # 9 tables + workbook + 3 figures (pdf, png)

# An edited table is caught by its fingerprint.
r <- fresh(); f <- file.path(r$out, "tables/nma_estimates_vs_reference.csv")
x <- readLines(f); x[2] <- sub("1\\.", "1.1", x[2]); writeLines(x, f)
expect_fail(r$root, "An analysis output changed after the run.")

# Even with a matching fingerprint, CSV and workbook must agree.
rehash(r, "tables/nma_estimates_vs_reference.csv")
expect_fail(r$root, "The estimates vs reference table differs between the CSV file and the workbook.")

# Extra or missing files.
r <- fresh(); writeLines("x", file.path(r$out, "tables/extra.csv"))
expect_fail(r$root, "The analysis outputs differ from the recorded list.")
r <- fresh(); file.remove(file.path(r$out, "figures/nma_network_graph.png"))
expect_fail(r$root, "The analysis outputs differ from the recorded list.")

# Summary numbers must match the tables.
r <- fresh(); j <- jsonlite::read_json(summary_path(r), simplifyVector = FALSE)
j$key_numbers$tau2 <- j$key_numbers$tau2 * 1.01
jsonlite::write_json(j, summary_path(r), auto_unbox = TRUE, null = "null", pretty = TRUE, digits = NA)
expect_fail(r$root, "Heterogeneity results differ between the table and the summary.")

# A run that stopped with a problem never passes.
r <- nma_run(nma_spec(reference_treatment = "Z"), arms)
expect_fail(r$root, "The network meta-analysis did not finish.")
unlink(r$out, recursive = TRUE)
expect_fail(r$root, "The network meta-analysis result is missing.")

cat("nma_numeric_contract: PASS\n")
