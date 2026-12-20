# Final QC for a network-only manuscript (2026-12-20): the review team's
# certainty ratings in the approved networks certify certainty; the scientific
# QC uses the manuscript drafting model; the AI check is step 1 of Final QC.
if (dir.exists("web/.library")) .libPaths(c(normalizePath("web/.library"), .libPaths()))
source("web/load.R"); source("web/ui/app.R")
cert <- list(list(treatment = "Hypericum", rating = "Very low", reason = "Imprecision."),
  list(treatment = "TCA", rating = "Low", reason = "Risk of bias."))
net <- function(certainty = cert, gate = "g1", status = "PASS")
  list(version_id = "n1", plan = list(treatments = list("Hypericum", "Placebo", "TCA"), reference_treatment = "Placebo"),
    result = list(status = status), result_review = list(gate_id = gate, at = "2026-12-20T00:00:00Z", certainty = certainty))
ok <- srma_qc_network_certainty(list(analyses = list(), networks = list(net())))
stopifnot(length(ok) == 1L, identical(ok[[1]]$gate, "g1"), identical(ok[[1]]$network_version, "n1"),
  is.null(srma_qc_network_certainty(list(analyses = list(), networks = list(net(cert[1]))))),
  is.null(srma_qc_network_certainty(list(analyses = list(), networks = list(net(gate = ""))))),
  is.null(srma_qc_network_certainty(list(analyses = list(), networks = list(net(status = "FAIL"))))),
  is.null(srma_qc_network_certainty(list(analyses = list(), networks = list(net(), net(cert[2]))))),
  is.null(srma_qc_network_certainty(list(analyses = list(a = list()), networks = list(net())))),
  is.null(srma_qc_network_certainty(list(analyses = list(), networks = list()))))
cat("PASS: approved network certainty certifies certainty only when every network is complete\n")

local({
  old <- Sys.getenv(c("SRMA_QC_MODEL", "SRMA_QC_REASONING_EFFORT", "SRMA_MANUSCRIPT_MODEL", "SRMA_MANUSCRIPT_REASONING_EFFORT"), unset = NA)
  on.exit(for (k in names(old)) if (is.na(old[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, as.list(old[k])))
  Sys.unsetenv(names(old))
  stopifnot(identical(srma_qc_ai_config(), list(model = "gpt-6.3-astra", effort = "xhigh")))
  Sys.setenv(SRMA_QC_MODEL = "gpt-6.3-astra-healthcare", SRMA_QC_REASONING_EFFORT = "high")
  stopifnot(identical(srma_qc_ai_config(), list(model = "gpt-6.3-astra-healthcare", effort = "high")))
  Sys.setenv(SRMA_QC_REASONING_EFFORT = "extreme")
  stopifnot(inherits(tryCatch(srma_qc_ai_config(), error = identity), "error"))
})
cat("PASS: scientific QC uses the manuscript model unless set on its own\n")

ui <- as.character(srma_qc_simple_ui())
step1 <- regexpr("Check the manuscript", ui, fixed = TRUE); step2 <- regexpr("Review and approve", ui, fixed = TRUE)
run <- regexpr('id="srma_qc_run"', ui, fixed = TRUE); admin <- regexpr("Administrator tools", ui, fixed = TRUE)
stopifnot(step1 > 0, run > step1, run < step2, run < admin, lengths(regmatches(ui, gregexpr('id="srma_qc_run"', ui, fixed = TRUE))) == 1L)
cat("PASS: the AI check button is in step 1 of Final QC\n")
# An approved manuscript can be checked again from the Manuscript page.
stopifnot(srma_r40_checkable("REVIEW_REQUIRED"), srma_r40_checkable("APPROVED"),
  !srma_r40_checkable("DRAFT"), !srma_r40_checkable(NULL))
cat("PASS: the manuscript check is offered before and after author approval\n")
cat("qc_network_certainty: PASS\n")
