# The network meta-analysis page speaks the researcher's language: the key
# terms carry their short explanation, no internal codes or engine names are
# shown, and the display helpers only format what the engine produced.
source("web/load.R")
source("web/ui/components.R"); source("web/ui/nma.R")
html <- as.character(htmltools::renderTags(web_nma_ui())$html)
visible <- gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html))
explained <- c("which treatments were compared in trials", "a comparison through a shared third treatment",
  "Inconsistency means direct and indirect results disagree", "it is not the probability of being best",
  "Rankings are uncertain; read them with the estimates and their confidence intervals")
miss <- explained[!vapply(explained, grepl, logical(1), x = visible, fixed = TRUE)]
if (length(miss)) stop("Missing explanations: ", paste(miss, collapse = " | "))
jargon <- c("R/27N", "netmeta", "nma_", "[A-Z]{2,}_[A-Z]{2,}", "\\bspec\\b", "\\bjob\\b", "\\bpacket\\b",
  "\\bgate\\b", "sha256", "tau2", "transitivity", "small_values", "\\bPASS\\b", "\\bNA\\b")
hit <- jargon[vapply(jargon, grepl, logical(1), x = visible, perl = TRUE)]
if (length(hit)) stop("Developer wording on screen: ", paste(hit, collapse = ", "))
cat("PASS: page text explains network, indirect evidence, inconsistency and P-score; no developer wording\n")

# Service messages are already plain: the message filter leaves them unchanged.
msgs <- c("Approve this network analysis plan before running it.",
  "A network needs at least three treatments. With two treatments, use Meta-analysis.",
  "Some treatments are not connected to the rest: (1) A, B; (2) C, D. Analyse the parts separately or add a linking study.",
  "Give a reason for grouping or renaming: Drug A.", "The study data changed after the plan was saved.")
stopifnot(identical(srma_plain_text(msgs), msgs))
# Version names and the approval pages use plain names.
lab <- web_version_label(data.frame(version = c(3, 4, 5), created_at = "", nma_stage = c("PLAN", "RESULT", "APPROVED")))
stopifnot(identical(sub(" · .*$", "", sub("^Version [0-9]+ · ", "", lab)),
  c("Network analysis plan", "Network analysis results", "Approved network results")))
app <- paste(readLines("web/ui/app.R", encoding = "UTF-8"), collapse = "\n")
stopifnot(grepl('c("nma_plan", "nma_results"), "Network Meta-analysis"', app, fixed = TRUE),
  grepl('nma_plan = "Network analysis plan"', app, fixed = TRUE),
  grepl('run_network_meta_analysis = "Network meta-analysis"', app, fixed = TRUE),
  grepl('"Network Meta-analysis" = "Network analysis"', app, fixed = TRUE))
cat("PASS: messages, version names and approval pages are plain\n")

# Display helpers: format only, never compute.
f <- web_nma_ui_frame(list(list(treatment = "A", effect = 1.5, p = NULL), list(treatment = "B", effect = 0.8, p = 0.2)))
stopifnot(identical(f$treatment, c("A", "B")), identical(f$p, c(NA, "0.2")))
stopifnot(identical(web_nma_ui_ci(c(1.5, NA), c(1.1, NA), c(2.04, NA)), c("1.50 (1.10 to 2.04)", "")))
png(tf <- tempfile(fileext = ".png")); web_nma_ui_plot(list(treatments = c("A", "B", "C"),
  edges = data.frame(treatment_1 = c("A", "A"), treatment_2 = c("B", "C"), studies = c(3L, 1L)))); dev.off()
stopifnot(file.info(tf)$size > 1000)
cat("PASS: nma_ui_plain_language\n")
