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
# Only AI failures keep their saved report (with a paid Retry button); a DOCX
# access failure is re-checked by the ordinary Run button.
stopifnot(srma_qc_ai_retryable("QC_AI_TIMEOUT"), srma_qc_ai_retryable("QC_PROVIDER_ERROR: x"),
  !srma_qc_ai_retryable("DOCX access needs repair (QC_DOCX_XML2_MISSING_IN_APP). AI QC NOT_ASSESSED"),
  !srma_qc_ai_retryable(NULL))
cat("PASS: only AI failures need the paid retry\n")

# Analysis and network routes bind PRISMA through the R/35 count audit.
local({
  dir <- tempfile("prisma"); dir.create(dir); on.exit(unlink(dir, recursive = TRUE))
  png <- file.path(dir, "f.png"); writeBin(as.raw(1:9), png)
  audit <- function(n) { p <- file.path(dir, paste0("a", n, ".csv"))
    writeLines(c("item,count", "Records screened,100", paste0("Studies included in review,", n)), p); p }
  art <- function(kind, path) list(id = kind, kind = kind, job = "j", version = "v",
    checksum = web_sha(path), approval_state = "UNREVIEWED", path = path)
  payload <- function(n) list(artifacts = list(art("figure1_prisma.png", png), art("prisma_flow_audit.csv", audit(n))),
    read_artifact = function(a) a$path)
  x <- list(docx = list(job_id = "j", version_id = "v", docx_sha256 = strrep("a", 64)), source = list(route = NULL))
  manifest <- list("data/included_studies.csv" = strrep("b", 64))
  ok <- srma_qc_link_r35(payload(3), x, manifest, c("s1", "s2", "s3"))
  stopifnot(is.list(ok), ok$included_studies == 3L, length(ok$artifacts) == 2L,
    is.null(srma_qc_link_r35(payload(2), x, manifest, c("s1", "s2", "s3"))),
    is.null(srma_qc_link_r35(payload(3), x, list(), c("s1", "s2", "s3"))))
  # A wording revision: the Word file comes from the revision job; the PRISMA
  # files stay in the production job of the revised manuscript.
  rev <- x; rev$docx <- list(job_id = "r", version_id = "rv", docx_sha256 = strrep("c", 64))
  stopifnot(is.null(srma_qc_link_r35(payload(3), rev, manifest, c("s1", "s2", "s3"))))
  rev$revision <- list(origin = list(version_id = "v0", docx = list(job_id = "j", version_id = "v")))
  rok <- srma_qc_link_r35(payload(3), rev, manifest, c("s1", "s2", "s3"))
  stopifnot(is.list(rok), identical(rok$job, "r"), length(rok$artifacts) == 2L)
  x$source$route <- "NARRATIVE" # the narrative route still needs its reconciliation
  stopifnot(is.null(srma_qc_link_r35(payload(3), x, manifest, c("s1", "s2", "s3"))))
})
cat("PASS: PRISMA binds for non-narrative routes only when the R/35 count matches\n")
cat("qc_network_certainty: PASS\n")
