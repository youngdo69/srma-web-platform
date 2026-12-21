# R/40 dossier producer and coverage-marker helpers (web/R/r40_dossier.R,
# web/R/manuscript.R, web/R/qc_r40_execute.R). Run from the repo root with the
# web runtime: Rscript --vanilla web/tests/r40_dossier.R
grab <- function(file, name) {
  src <- readLines(file, warn = FALSE, encoding = "UTF-8")
  s <- grep(paste0("^", name, " <- function"), src)
  stopifnot(length(s) == 1L)
  # one-line definitions end on their own line; others at the first closing brace
  if (!grepl("\\{\\s*$", src[s])) return(eval(parse(text = src[s]), globalenv()))
  e <- s + which(src[(s + 1):length(src)] == "}")[1]
  eval(parse(text = src[s:e]), globalenv())
}
web_assert <- function(ok, msg, code = "X") if (!isTRUE(ok)) stop(msg)
for (n in c("web_c2_strip_coverage", "web_c2_word_blocks")) grab("web/R/manuscript.R", n)
for (n in c("web_r39_token_body", "web_r39_split")) grab("web/R/r40_dossier.R", n)
grab("web/R/qc_r40_execute.R", "web_short_stage_root")

# 1. Coverage markers never reach Word text or Word-vs-Markdown comparisons.
md <- "Figure 1 shows the flow. <!-- ARTIFACT: A_55AA7EFEAD99 -->\n\nPlain line."
stopifnot(identical(web_c2_strip_coverage(md), "Figure 1 shows the flow.\n\nPlain line."))
e <- list(parse_markdown_blocks = function(text) strsplit(text, "\n\n", fixed = TRUE)[[1]])
stopifnot(identical(web_c2_word_blocks(e, md), c("Figure 1 shows the flow.", "Plain line.")))
for (f in c("web/R/manuscript_render.R", "web/R/qc_r40_full.R", "web/R/final_qc_checks.R")) {
  a <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  stopifnot(grepl("web_c2_word_blocks(", a, fixed = TRUE), !grepl("$parse_markdown_blocks(", a, fixed = TRUE))
}

# 2. PMID tokens: [1] must not touch [10]; references are split off.
body <- "A [1] and B [10]."
stopifnot(identical(web_r39_token_body(body, c("111", "999"), c("1", "10")), "A [[PMID:111]] and B [[PMID:999]]."))
s <- web_r39_split("# T\n\nText [1].\n\n## References\n\n1. Ref.")
stopifnot(identical(s$body, "# T\n\nText [1]."), startsWith(s$references, "## References"))

# 3. Short staging root is removed when the caller exits (Windows MAX_PATH).
f <- function() { r <- web_short_stage_root("t-"); stopifnot(dir.exists(r)); r }
r <- f(); stopifnot(!dir.exists(r), nchar(r) < nchar(tempdir()) + 20L)

# 4. Producer contract, checked statically.
a <- paste(readLines("web/R/r40_dossier.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
stopifnot(grepl("lit <- lit[match(pmid, lit$pmid), , drop = FALSE]", a, fixed = TRUE),   # cited set only
  grepl("setequal(got, pmid)", a, fixed = TRUE),                                           # PubMed returned all cited
  lengths(regmatches(a, gregexpr("producer_sha256 = web_dossier_producer_sha(settings)", a, fixed = TRUE))) == 2L,
  grepl("R40_DOSSIER_SUPERSEDED", a, fixed = TRUE))
r40 <- paste(readLines(list.files("R", "^40_", full.names = TRUE), warn = FALSE), collapse = "\n")
stopifnot(grepl('"project.project_id"', r40, fixed = TRUE))                                # same keys as R/38
stopifnot(grepl("docx_job_id = docx$job_id", a, fixed = TRUE),                           # R/38 bound to its archive
  grepl("web_dossier_tables(con, settings, actor, pid, x, docx)", a, fixed = TRUE))          # manuscript-numbered tables

# 5. Revisions may re-point citations among listed references only.
for (n in c("web_revision_citations", "web_revision_citation_order", "web_revision_apply"))
  grab("web/R/manuscript_revision.R", n)
web_c2_hash <- function(x) digest::digest(x, algo = "sha256")
web_revision_markdown <- function(markdown, target) {
  parts <- strsplit(markdown, "\n\n## Discussion\n\n|\n\n## References", perl = TRUE)[[1]]
  list(before = paste0(parts[[1]], "\n\n## Discussion"), section = parts[[2]], after = paste0("## References", parts[[3]]))
}
stopifnot(identical(web_revision_citation_order("A [1]. B [3–4, 2] [1].\n\n## References\n\n9. X [9]"), c(1L, 3L, 4L, 2L)))
md <- "## Intro\n\nA [1]. B [2]. C [3].\n\n## Discussion\n\nAF [2]. Stage 3 [1][2][3].\n\n## References\n\n1. a\n2. b\n3. c"
old <- web_revision_markdown(md, "Discussion")$section
rev <- function(text) list(section = "Discussion", text = text, original_section_sha256 = web_c2_hash(old),
  section_sha256 = web_c2_hash(text))
fails <- function(text) inherits(tryCatch(web_revision_apply(md, rev(text)), error = identity), "error")
stopifnot(grepl("AF [1][3]. Stage 3 [1][3].", web_revision_apply(md, rev("AF [1][3]. Stage 3 [1][3].")), fixed = TRUE),
  fails("AF [4]."),                 # not in the reference list
  fails("AF [1, 3]."),              # changed citations must be single [n]
  !fails("AF [2]. Stage 3 [1][2][3] again."))
md2 <- sub("B [2]. C [3].", "B.", md, fixed = TRUE)   # [2] and [3] first cited in the Discussion
old <- web_revision_markdown(md2, "Discussion")$section
stopifnot(inherits(tryCatch(web_revision_apply(md2, list(section = "Discussion", text = "AF [3][2].",
  original_section_sha256 = web_c2_hash(old), section_sha256 = web_c2_hash("AF [3][2]."))), error = identity), "error"))
# 6. Semantic rule checks: verbatim quotes are requested and either fact-ID key is read.
b <- paste(readLines("web/adapter/r40_bound_preflight.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
stopifnot(grepl("without ellipses", b, fixed = TRUE), grepl("row$canonical_fact_ids", b, fixed = TRUE),
  grepl("provided passage text for that ID copied in full", b, fixed = TRUE))
# 7. Generator wording: table kinds by their own numbers; recorded extraction workflow.
grab("web/R/manuscript.R", "web_c2_table_sentence")
stopifnot(identical(web_c2_table_sentence(c("Table 1. Study characteristics", "Table 2. Patient characteristics",
  "Table 3. Approved A quantitative synthesis", "Table 4. Approved B quantitative synthesis")),
  "Study characteristics are presented in Tables 1 and 2 and the approved pooled analyses in Tables 3 and 4."))
stopifnot(identical(web_c2_table_sentence(c("Table 1. Study characteristics", "Table 2. Patient characteristics",
  "Table 3. Procedure characteristics", "Table 4. Approved A quantitative synthesis")),
  "Study characteristics are presented in Tables 1 to 3 and the approved pooled analyses in Table 4."))
`%||b2%` <- function(a, b) if (is.null(a)) b else a
for (n in c("web_c2_verification_modes", "web_c2_extraction_text")) grab("web/R/manuscript_render.R", n)
src <- function(modes) list(evidence = list(tables = list(Target_Outcome_Verification =
  lapply(modes, function(m) list(.verified_by = "a", .verification_mode = m)))))
stopifnot(grepl("^All 2 .*same reviewer.*departs from the protocol", web_c2_extraction_text(src(c("SINGLE_REVIEWER", "SINGLE_REVIEWER")), list(reviewers = 2))),
  !grepl("departs", web_c2_extraction_text(src("INDEPENDENT"), list(reviewers = 2))),
  grepl("^1 of 2 .*remaining 1", web_c2_extraction_text(src(c("SINGLE_REVIEWER", "INDEPENDENT")))))
m <- paste(readLines("web/R/manuscript.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
stopifnot(grepl("y$revision<-NULL", m, fixed = TRUE))                     # regeneration is not a revision
# 8. A failed check shows the failing sentence and why.
stopifnot(grepl("numeric_findings=numeric_findings", b, fixed = TRUE), grepl("manuscript_quote=clip(row$manuscript_quote)", b, fixed = TRUE),
  grepl("rules$NUMERIC_CLAIMS$source$findings<-native$numeric_findings",
    paste(readLines("web/R/qc_r40_execute.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n"), fixed = TRUE))
u <- readLines("web/ui/manuscript.R", warn = FALSE, encoding = "UTF-8")
s <- grep("^ revision_findings<-function", u)
eval(parse(text = u[s:(s + which(u[(s + 1):length(u)] == " }")[1])], encoding = "UTF-8"), globalenv())
`%||b2%` <- function(a, b) if (is.null(a)) b else a
h <- as.character(revision_findings(list(result = "FAIL", source = list(findings = list(list(sentence = "By 50.6%.",
  issue = "Unmatched scientific current-review numeric token(s): 50.6"))))))
stopifnot(grepl("By 50.6%.", h, fixed = TRUE), grepl("50.6</li>", h, fixed = TRUE),
  grepl("Not matched", as.character(revision_findings(list(result = "FAIL", source = list(semantic_check =
    list(result = "FAIL", manuscript_quote = "Claim.", issue = "Not matched."))))), fixed = TRUE),
  is.null(revision_findings(list(result = "NOT_ASSESSED"))))
s <- grep("^ revision_stopped<-function", u)
eval(parse(text = u[s:(s + which(u[(s + 1):length(u)] == " }")[1])], encoding = "UTF-8"), globalenv())
stopifnot(grepl("No credits.", as.character(revision_stopped(list(`01` = list(state = "AI_REQUEST_OUTCOME_UNKNOWN",
  error = list(http_status = 429L, message = "No credits."))))), fixed = TRUE),
  is.null(revision_stopped(list(`01` = list(state = "COMPLETE")))), is.null(revision_stopped(NULL)))
# 9. Quotes match word for word across line wrapping and Markdown escapes; the
#    prompt names the facts each quantitative check must cite.
fl <- grep("flat <- function", strsplit(b, "\n")[[1]], value = TRUE)
stopifnot(length(fl) == 1L)
flat <- eval(parse(text = sub("^\\s*flat <- ", "", fl)))
stopifnot(grepl(flat("A | B | C"), flat("x A \\| B\n  \\| C y"), fixed = TRUE), !grepl(flat("A | D"), flat("A \\| B"), fixed = TRUE),
  grepl("required <- if(id %in% names(required_metrics))", b, fixed = TRUE),
  grepl("fact_ids must include, for every pooled analysis", b, fixed = TRUE),
  grepl("web_stat_records_distinct(cfg$statistical_records)", b, fixed = TRUE),
  grepl("Except for METHODS_PROTOCOL, every evidence_quote is copied from the frozen R/38 results text", b, fixed = TRUE),
  grepl("always include unsupported_claims", b, fixed = TRUE))
cat("r40_dossier: PASS\n")
