# R/40 checks for network meta-analyses (plan §18.8).
#
# Two parts:
#  * web_r40_network_apply: the deterministic network rules for every manuscript
#    with networks (NMA_PRISMA and wording guards that can only fail).
#  * web_r40_network_run: the Web route for manuscripts that report ONLY network
#    meta-analyses. The pinned R/38 has no network groups, so the pinned R/40
#    cannot run. This route keeps R/40's contract: deterministic citation,
#    identifier, artifact-coverage and number checks; the same two journalled,
#    budgeted AI steps (numeric claim mapping, cross-section semantics with exact
#    quotes); and a result in the shape web_r40_execution_rules reads, marked
#    route = "WEB_NETWORK".

web_r40_network_number_pattern <- function()
  "(?<![A-Za-z0-9.])[-+]?(?:[0-9]+(?:\\.[0-9]+)?|\\.[0-9]+)(?:[eE][-+]?[0-9]+)?"
web_r40_network_numbers <- function(text) {
  z <- gsub("\u2212", "-", text, fixed = TRUE)
  as.numeric(unlist(regmatches(z, gregexpr(web_r40_network_number_pattern(), z, perl = TRUE))))
}
# Citation brackets and table/figure labels are references, not claims. The
# approved outcome names of the networks ("Response at 6 to 8 weeks") are names
# too: their time-window numbers are not results.
web_r40_network_claim_text <- function(text, names = character()) {
  for (n in names[nzchar(names)]) text <- gsub(n, "", text, fixed = TRUE)
  text <- gsub("<!--[\\s\\S]*?-->", "", text, perl = TRUE)
  text <- gsub("\\[[0-9]+(?:\\s*[-\u2013,]\\s*[0-9]+)*\\]", "", text, perl = TRUE)
  # A reporting-guideline edition and item ("PRISMA 2020 item 24a") is a
  # reference label, not a result.
  text <- gsub("\\b(PRISMA|CONSORT|STROBE)([- ]NMA)?( (19|20)[0-9]{2})?( (checklist )?items? [0-9]+[a-z]?((\\s*(,|and|to|\u2013|-)\\s*[0-9]+[a-z]?)*))?",
    "\\1", text, perl = TRUE)
  gsub("(Supplementary )?(Tables?|Figures?) (N[0-9]+-)?S?[0-9]+((\\s*(,|and|to|\u2013|-)\\s*S?[0-9]+)*)", "", text, perl = TRUE)
}

# An AI quote must be copied word for word from its source (whitespace and
# escaped punctuation aside). A quote taken from inside a sentence may start
# with a capital letter: only that first letter's case is allowed to differ.
web_r40_network_quote_in <- function(text, source) {
  if (!is.character(text) || length(text) != 1L || is.na(text) || nchar(trimws(text)) < 12L) return(FALSE)
  flat <- function(z) gsub("\\s+", " ", gsub("\\\\([[:punct:]])", "\\1", z))
  q <- flat(trimws(text)); s <- flat(source)
  first <- substr(q, 1L, 1L)
  other <- paste0(if (identical(first, toupper(first))) tolower(first) else toupper(first), substring(q, 2L))
  grepl(q, s, fixed = TRUE) || grepl(other, s, fixed = TRUE)
}

# An evidence quote may join several whole fact lines (the facts are a list of
# lines): every line must be copied word for word from the source.
web_r40_network_quote_lines <- function(text, source) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) return(FALSE)
  parts <- trimws(unlist(strsplit(gsub("\\\\n", "\n", text), "\n", fixed = TRUE)))
  parts <- parts[nzchar(parts)]
  length(parts) > 0L && all(vapply(parts, web_r40_network_quote_in, logical(1), source = source))
}

# The outcome names of the approved networks, from the headings of the facts.
web_r40_network_outcome_names <- function(lines) {
  h <- grep("^### Network meta-analysis: ", lines, value = TRUE)
  n <- trimws(sub("^### Network meta-analysis: ", "", h))
  unique(n[nzchar(n)])
}

# Splits a manuscript Markdown into its level-2 sections (name -> text).
web_r40_network_sections <- function(md) {
  lines <- strsplit(md, "\n", fixed = TRUE)[[1]]
  at <- grep("^## ", lines)
  if (!length(at)) return(list())
  setNames(lapply(seq_along(at), function(i) {
    end <- if (i < length(at)) at[[i + 1L]] - 1L else length(lines)
    paste(lines[seq.int(at[[i]] + 1L, length.out = max(0L, end - at[[i]]))], collapse = "\n")
  }), sub("^## +", "", lines[at]))
}
# Paragraphs under "### Network meta-analysis..." headings (the deterministic,
# number-traced network text).
web_r40_network_blocks <- function(md) {
  lines <- strsplit(md, "\n", fixed = TRUE)[[1]]
  keep <- logical(length(lines)); on <- FALSE
  for (i in seq_along(lines)) {
    if (grepl("^#{1,3} ", lines[[i]])) on <- grepl("^### Network meta-analysis", lines[[i]])
    else keep[[i]] <- on
  }
  lines[keep & nzchar(trimws(lines))]
}
# The PRISMA flow counts the manuscript states were taken from the canonical,
# frozen R/35 flow at generation; they are evidence for the selection sentences.
web_r40_network_prisma_lines <- function(x) {
  q <- x$production$qc$publication_9cd
  counts <- q$prisma_counts
  if (!identical(srma_qc_one(q$prisma_status), "CANONICAL_R35_PASS") || !is.list(counts) || !length(counts)) return(character())
  v <- vapply(counts, function(z) paste(as.character(unlist(z, use.names = FALSE)), collapse = ", "), "")
  c("", "## PRISMA flow of records (canonical, frozen)", "", paste0("- ", names(counts), ": ", v, "."))
}
# Human-recorded registration and protocol-amendment decisions, which Methods
# quotes word for word (their dates and any numbers in their reasons).
web_r40_network_decision_lines <- function(x) {
  r <- x$source$registration_record; a <- x$source$protocol_amendment
  out <- character()
  if (is.list(r) && nzchar(srma_qc_one(r$status)))
    out <- c(out, paste0("- Registration (Human decision): ", srma_qc_one(r$status),
      if (nzchar(srma_qc_one(r$reason))) paste0("; reason recorded by the review team: ", srma_qc_one(r$reason)) else ""))
  if (is.list(a) && nzchar(srma_qc_one(a$approved_at)))
    out <- c(out, paste0("- Protocol amendment (Human decision): approved on ", substr(srma_qc_one(a$approved_at), 1L, 10L),
      if (isTRUE(a$retrospective)) ", documented retrospectively" else "",
      if (nzchar(srma_qc_one(a$reason))) paste0("; reason: ", srma_qc_one(a$reason)) else ""))
  ov <- x$source$evidence$tables$Overall_Review
  tools <- if (is.list(ov)) unique(vapply(ov, function(z) srma_qc_one(z$rob_tool), "")) else character()
  tools <- tools[nzchar(tools)]
  if (length(tools)) out <- c(out, paste0("- Risk-of-bias tool of the approved assessments: ", paste(tools, collapse = "; "), "."))
  if (length(out)) c("", "## Human-recorded protocol decisions", "", out) else character()
}
# The executed search, rebuilt with the generator's own reader from the signed
# canonical search records of the manuscript's evidence: the databases and the
# last search date the Methods state are checked against it, not the Protocol.
web_r40_network_search_lines <- function(root, x) {
  manifest <- web_c2_9cd_manifest(x)
  if (!length(manifest)) return(character())
  name <- "all_database_records_before_deduplication.csv"
  rec <- tryCatch(web_c2_9cd_search_record(root, manifest,
    stats::setNames(list(web_c2_9cd_signed_file(root, manifest, name)), name)), error = function(e) NULL)
  dbs <- as.character(unlist(rec$databases, use.names = FALSE)); when <- srma_qc_one(rec$last_searched)
  if (!length(dbs) && !nzchar(when)) return(character())
  c(if (length(dbs)) paste0("- Databases searched: ", paste(dbs, collapse = "; "), "."),
    if (nzchar(when)) paste0("- Last search (latest database export): ", when, "."))
}
# One manuscript line (paragraph) at a time, so a heading, a figure marker or a
# paragraph end always ends a sentence.
web_r40_network_line_sentences <- function(lines) {
  lines <- gsub("<!--[\\s\\S]*?-->", "", lines, perl = TRUE)
  unlist(lapply(lines[nzchar(trimws(lines)) & !grepl("^#", lines)], web_r40_network_sentences), use.names = FALSE)
}
web_r40_network_sentences <- function(text) {
  text <- gsub("\\s+", " ", text)
  s <- unlist(strsplit(text, "(?<=[.!?])\\s+(?=[A-Z(\\[])", perl = TRUE))
  trimws(s[nzchar(trimws(s))])
}

# ---- Deterministic network rules (both routes) ----------------------------------
web_r40_network_guards <- function(md, title_tables, title_figures, geometry) {
  out <- list()
  body <- sub("\n## References[\\s\\S]*$", "", md, perl = TRUE)
  sections <- web_r40_network_sections(body)
  methods <- sections$Methods %||b2% ""
  title <- sub("^# +", "", strsplit(md, "\n", fixed = TRUE)[[1]][[1]])
  has <- function(pattern, text) grepl(pattern, text, ignore.case = TRUE, perl = TRUE)
  missing <- c(
    if (!has("network meta[- ]analysis", title)) "the title does not identify a network meta-analysis",
    if (!has("geometry|closed loop|directly compared", methods)) "the Methods do not describe the network geometry",
    if (!any(has("network of treatments|network (graph|plot|diagram)", title_figures))) "there is no network figure",
    if (!any(has("treatments in the network", title_tables)) && !has("network node", methods)) "the treatment nodes are not defined",
    if (!has("inconsisten", methods)) "the Methods do not state how inconsistency was assessed",
    if (!has("P-score|SUCRA|rank", methods)) "the Methods do not state how treatments were ranked")
  out$NMA_PRISMA <- list(result = if (length(missing)) "FAIL" else "PASS", issue = paste(missing, collapse = "; "))
  sentences <- web_r40_network_sentences(gsub("(?m)^#.*$", "", gsub("<!--[\\s\\S]*?-->", "", body, perl = TRUE), perl = TRUE))
  negated <- function(s) grepl("\\bnot\\b|n't\\b|\\bno\\b|\\bnor\\b|\\bcannot\\b", s, ignore.case = TRUE)
  rank_bad <- sentences[has("probability of being (the )?best|\\bthe best (treatment|option|drug|intervention|therapy)\\b|\\bshould be (the )?(first|preferred)|\\bwe recommend",
    sentences) & !negated(sentences)]
  if (length(rank_bad)) out$NMA_RANKING <- list(result = "FAIL", manuscript_quote = substr(rank_bad[[1]], 1L, 400L),
    issue = "A ranking is stated as a probability of being best, a best treatment or a recommendation.")
  if (length(geometry) && !any(geometry %in% "CLOSED_LOOPS")) {
    claim <- sentences[has("\\b(network|results|estimates|evidence) (was|were) consistent\\b|\\bno (evidence of |significant |clear )?inconsistency\\b|\\bconsistency (was|were) (confirmed|shown|demonstrated|established|observed)",
      sentences)]
    if (length(claim)) out$NMA_GEOMETRY <- list(result = "FAIL", manuscript_quote = substr(claim[[1]], 1L, 400L),
      issue = "Consistency is claimed for a network without closed loops formed by different studies, where it cannot be assessed.")
  }
  out
}

# Sets NMA_PRISMA and applies the guards (a guard FAIL overrides a semantic PASS).
web_r40_network_apply <- function(rules, con, settings, actor, pid, x, source) {
  if (is.null(rules$NMA_PRISMA)) return(rules)
  checked <- tryCatch({
    a <- web_revision_archive(con, settings, actor, pid, x)
    md <- paste(readLines(a[["manuscript.md"]]$path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    layout <- web_c2_source_read(a[["manuscript_source.json"]]$path, x, a[["manuscript.md"]]$path, a[["citation_map.json"]]$path)$layout
    titles <- function(items) vapply(items %||b2% list(), function(t) as.character(t$title %||b2% ""), "")
    geometry <- vapply(x$source$networks, function(n) as.character(n$geometry$class %||b2% ""), "")
    web_r40_network_guards(md, titles(layout$tables), titles(layout$figures), geometry)
  }, error = function(e) NULL)
  if (is.null(checked)) return(rules)
  for (id in names(checked)) {
    if (is.null(rules[[id]]) || !identical(rules[[id]]$applicability, "REQUIRED")) next
    if (identical(checked[[id]]$result, "FAIL") || identical(id, "NMA_PRISMA")) {
      rules[[id]]$result <- checked[[id]]$result
      rules[[id]]$execution <- "EXECUTED"
      rules[[id]]$source <- c(source, list(deterministic = checked[[id]]))
    }
  }
  rules
}

# ---- Deterministic checks of the network-only route ----------------------------
web_r40_network_citations <- function(body, map, library) {
  issues <- character()
  cited <- regmatches(body, gregexpr("\\[[0-9]+(?:\\s*[-\u2013,]\\s*[0-9]+)*\\]", body, perl = TRUE))[[1]]
  expand <- function(tok) unlist(lapply(strsplit(gsub("[][[:space:]]", "", tok), ",")[[1]], function(p) {
    b <- as.integer(strsplit(p, "[-\u2013]")[[1]]); if (length(b) == 2L) seq.int(b[[1]], b[[2]]) else b }))
  numbers <- unlist(lapply(cited, expand))
  mapped <- as.integer(vapply(map, function(r) as.character(r$citation_number), ""))
  pmids <- vapply(map, function(r) as.character(r$pmid), "")
  # The manuscript source keeps its library as list(records = ..., provider = ...).
  if (is.list(library) && is.list(library$records)) library <- library$records
  known <- as.character(vapply(library %||b2% list(), function(r) as.character(r$pmid %||b2% ""), ""))
  if (!length(map) || anyNA(mapped) || anyDuplicated(mapped) || anyDuplicated(pmids)) issues <- c(issues, "The citation map is invalid.")
  if (length(setdiff(numbers, mapped))) issues <- c(issues, paste("Citations without a reference:", paste(sort(unique(setdiff(numbers, mapped))), collapse = ", ")))
  if (length(setdiff(mapped, numbers))) issues <- c(issues, paste("References never cited:", paste(sort(setdiff(mapped, numbers)), collapse = ", ")))
  first <- unique(numbers)
  if (!identical(first, seq_along(first))) issues <- c(issues, "References are not numbered in order of first citation.")
  if (length(setdiff(pmids, known))) issues <- c(issues, "A cited PubMed record is outside the verified reference library.")
  issues
}

web_r40_network_identifiers <- function(body) {
  text <- gsub("<!--[\\s\\S]*?-->", "", body, perl = TRUE)
  hits <- regmatches(text, gregexpr("\\b[a-f0-9]{32}\\b|\\bSCR_[0-9]+\\b|\\bF[0-9]{4}\\b|\\bnma_[a-z_]+\\.(csv|png|json|md)\\b|\\b(version|job|outcome_row)_id\\b",
    text, perl = TRUE))[[1]]
  unique(hits)
}

web_r40_network_coverage <- function(body, labels) {
  text <- gsub("<!--[\\s\\S]*?-->", "", body, perl = TRUE)
  m <- regmatches(text, gregexpr("(Tables?|Figures?) [0-9]+((\\s*(,|and|to|\u2013|-)\\s*[0-9]+)*)", text, perl = TRUE))[[1]]
  seen <- unlist(lapply(m, function(z) {
    kind <- if (startsWith(z, "Table")) "Table" else "Figure"
    rest <- sub("^(Tables?|Figures?) ", "", z)
    parts <- strsplit(rest, "\\s*(,|and)\\s*", perl = TRUE)[[1]]
    n <- unlist(lapply(parts, function(p) { b <- as.integer(strsplit(p, "\\s*(to|\u2013|-)\\s*", perl = TRUE)[[1]])
      b <- b[!is.na(b)]; if (length(b) == 2L) seq.int(b[[1]], b[[2]]) else b }))
    paste(kind, n)
  }))
  setdiff(labels, seen)
}

# ---- The network-only route --------------------------------------------------------
web_r40_network_run <- function(con, settings, actor, pid, version_id, pre, plan, check_lease,
                                transport = web_r40_ai_openai, mode = "LIVE") {
  x <- pre$packet; scope <- plan$execution_scope
  calls <- list()
  done <- function(result) c(result, list(route = "WEB_NETWORK", mode = mode, calls = calls,
    dispatched = sum(vapply(calls, function(a) isTRUE(a$dispatched), logical(1))),
    accounted_cost_microusd = sum(vapply(calls, function(a) as.double(a$cost_microusd %||b2% 0), numeric(1)))))
  if (!isTRUE(plan$native_ready)) return(done(list(state = "CANONICAL_DOSSIER_BINDING_REQUIRED")))
  canonical <- web_query(con, "SELECT canonical_id FROM projects WHERE id=?p", p = pid)$canonical_id
  policy <- srma_qc_policy_load(settings$engine_root)
  a <- web_revision_archive(con, settings, actor, pid, x)
  md_path <- a[["manuscript.md"]]$path; md_sha <- web_sha(md_path)
  md <- paste(readLines(md_path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  map <- jsonlite::read_json(a[["citation_map.json"]]$path, simplifyVector = FALSE)
  layout <- web_c2_source_read(a[["manuscript_source.json"]]$path, x, md_path, a[["citation_map.json"]]$path)$layout
  labels <- c(vapply(layout$tables %||b2% list(), function(t) as.character(t$label), ""),
    vapply(layout$figures %||b2% list(), function(t) as.character(t$label), ""))
  body <- sub("\n## References[\\s\\S]*$", "", md, perl = TRUE)
  # Evidence: the network facts (frozen files re-verified) and the included studies.
  root <- web_version_root(con, settings, actor, pid, version_id)$root
  facts <- web_nma_dossier_facts(root, x, settings$engine_root)
  include <- as.character(unlist(x$source$evidence$final_study_selection$study_ids, use.names = FALSE))
  evidence_lines <- c(facts$lines, "", "## Included studies (Human-finalized selection)", "",
    sprintf("- %d studies were included: %s.", length(include), paste(include, collapse = "; ")),
    web_r40_network_prisma_lines(x), web_r40_network_decision_lines(x))
  evidence <- paste(evidence_lines, collapse = "\n")
  known <- web_r40_network_numbers(evidence_lines)
  outcome_names <- web_r40_network_outcome_names(facts$lines)
  claim <- function(s) web_r40_network_claim_text(s, outcome_names)
  # Deterministic checks.
  traced <- web_r40_network_blocks(body)
  untraced <- unique(Filter(function(s) { v <- web_r40_network_numbers(claim(s))
    length(v) && !all(vapply(v, function(z) any(abs(known - z) < 1e-9), logical(1))) }, web_r40_network_sentences(paste(traced, collapse = " "))))
  numeric_findings <- lapply(head(untraced, 5L), function(s) list(sentence = substr(s, 1L, 400L),
    issue = "A number in the network text is not one of the approved network facts."))
  citations <- web_r40_network_citations(body, map, x$source$references)
  identifiers <- web_r40_network_identifiers(body)
  uncovered <- web_r40_network_coverage(body, labels)
  canonical_counts <- list(project_id = canonical, manuscript_sha256 = md_sha, final_evidence_ready = TRUE,
    numeric_claim_failures = length(untraced), citation_integrity_failures = length(citations),
    artifact_coverage_failures = length(uncovered), machine_identifier_leak_failures = length(identifiers),
    citation_issues = as.list(citations), uncovered_artifacts = as.list(uncovered), identifiers = as.list(identifiers))
  if (length(untraced) || length(citations) || length(uncovered) || length(identifiers))
    return(done(list(state = "DETERMINISTIC_FINDING_BLOCKS_AI", canonical = canonical_counts, numeric_findings = numeric_findings)))
  # AI step 1: numeric claim mapping for the sentences outside the traced network text.
  # Same scope as the pinned R/40: current-review numbers of the Abstract, Results
  # and Discussion. Methods is audited against the Protocol and the execution
  # records in step 2 (METHODS_PROTOCOL, STATISTICAL_METHODS_REPORTING).
  scoped <- web_r40_network_sections(body)[c("Abstract", "Results", "Discussion")]
  lines <- setdiff(unlist(strsplit(unlist(scoped, use.names = FALSE), "\n", fixed = TRUE)), traced)
  other <- web_r40_network_line_sentences(lines)
  other <- other[vapply(other, function(s) length(web_r40_network_numbers(claim(s))) > 0L, logical(1))]
  ids <- sprintf("S%03d", seq_along(other))
  fact_ids <- sprintf("N%03d", seq_along(evidence_lines))
  numbered <- nzchar(trimws(evidence_lines)) & grepl("[0-9]", evidence_lines)
  ask <- function(step, system, user) {
    req <- list(step = step, system = system, user = user, policy_sha256 = policy$sha256)
    record <- web_r40_ai_call(settings, scope, req, policy, transport, mode, check_lease)
    if (!is.null(record$id)) calls[[step]] <<- record[intersect(names(record),
      c("id", "state", "model", "provider_id", "usage", "cost_microusd", "reserve_microusd", "reused", "dispatched", "error", "service_tier"))]
    record
  }
  parse <- function(text) tryCatch(jsonlite::fromJSON(sub("^```[a-z]*\\s*|\\s*```\\s*$", "", trimws(text)), simplifyVector = FALSE),
    error = function(e) NULL)
  r1 <- ask(web_r40_ai_steps()[[1]], paste(
    "You map numeric sentences of a network meta-analysis manuscript to frozen source facts.",
    "Classify every sentence as CURRENT_REVIEW (a result of this review: list the fact IDs that contain each of its numbers),",
    "EXTERNAL_LITERATURE (a number from cited literature; the sentence must carry a citation) or NON_RESULT (no result, for example a method setting).",
    "A sentence that quotes a Human-recorded decision (registration, protocol amendment) is CURRENT_REVIEW and cites that decision's fact.",
    "Dates, software and tool versions, guideline editions and other method settings that report no result of this review are NON_RESULT;",
    "use EXTERNAL_LITERATURE only for numbers the sentence attributes to another publication.",
    "Return JSON only: {\"claims\":[{\"sentence_id\":\"S001\",\"classification\":\"CURRENT_REVIEW\",\"fact_ids\":[\"N001\"],\"reason\":\"...\"}]}.",
    "Every supplied sentence_id must appear exactly once."),
    paste("SOURCE FACTS:", paste(paste(fact_ids[numbered], evidence_lines[numbered], sep = " | "), collapse = "\n"),
      "MANUSCRIPT SENTENCES WITH NUMBERS:", if (length(other)) paste(paste(ids, other, sep = " | "), collapse = "\n") else "[none]", sep = "\n\n"))
  if (!identical(r1$state, "COMPLETE")) return(done(list(state = r1$state, canonical = canonical_counts)))
  mapping <- parse(r1$text)$claims
  got <- vapply(mapping %||b2% list(), function(c) as.character(c$sentence_id %||b2% ""), "")
  classes <- vapply(mapping %||b2% list(), function(c) toupper(as.character(c$classification %||b2% "")), "")
  if (!setequal(got, ids) || anyDuplicated(got) || !all(classes %in% c("CURRENT_REVIEW", "EXTERNAL_LITERATURE", "NON_RESULT")))
    return(done(list(state = "NUMERIC_MAPPING_CONTRACT_INVALID", canonical = canonical_counts)))
  for (c in mapping) {
    s <- other[[match(c$sentence_id, ids)]]; cls <- toupper(c$classification)
    bad <- if (identical(cls, "CURRENT_REVIEW")) {
      f <- as.character(unlist(c$fact_ids)); src <- evidence_lines[match(f, fact_ids)]
      v <- web_r40_network_numbers(claim(s)); allowed <- web_r40_network_numbers(src[!is.na(src)])
      !length(f) || anyNA(match(f, fact_ids)) || !all(vapply(v, function(z) any(abs(allowed - z) < 1e-9), logical(1)))
    } else if (identical(cls, "EXTERNAL_LITERATURE")) !grepl("\\[[0-9]+", s) else FALSE
    if (bad) numeric_findings[[length(numeric_findings) + 1L]] <- list(sentence = substr(s, 1L, 400L),
      issue = if (identical(cls, "CURRENT_REVIEW")) "A result number does not match the cited network facts." else "A literature number has no citation.")
  }
  canonical_counts$numeric_claim_failures <- length(numeric_findings)
  if (length(numeric_findings))
    return(done(list(state = "DETERMINISTIC_FINDING_BLOCKS_AI", canonical = canonical_counts, numeric_findings = head(numeric_findings, 5L))))
  # AI step 2: cross-section semantics and the semantic rules, with exact quotes.
  rules <- lapply(web_r40_semantic_rules(plan$rules), `[[`, "basis")
  sections <- web_r40_network_sections(body); methods <- sections$Methods %||b2% ""
  protocol <- tryCatch({ b <- pre$publication$r40_input_contract$binding$inputs$protocol$binding
    paste(readLines(file.path(web_version_root(con, settings, actor, pid, b$version)$root, "config/project_config.yml"),
      encoding = "UTF-8", warn = FALSE), collapse = "\n") }, error = function(e) "")
  search <- paste(web_r40_network_search_lines(root, x), collapse = "\n")
  stat <- plan$statistical_records
  system <- paste(
    "You audit a systematic review manuscript that reports network meta-analyses against its frozen evidence.",
    "Find contradictions between sections, unsupported interpretations and claims about analyses not performed.",
    "Also audit each requested rule independently. For each rule return id, result (PASS, FAIL, NOT_ASSESSED), manuscript_quote, evidence_quote and explanation.",
    "A PASS needs exact excerpts: each quote is one contiguous passage copied character for character from its source, without ellipses, joined fragments or added words.",
    "For METHODS_PROTOCOL the manuscript_quote is from the Methods and the evidence_quote from the approved Protocol configuration or the EXECUTED SEARCH RECORD (databases searched, last search date); for every other rule the evidence_quote is from the FROZEN EVIDENCE.",
    "Record a contradiction as FAIL and missing or ambiguous information as NOT_ASSESSED. Never infer approval.",
    "A deviation from the Protocol that the Methods state as a deviation, together with what was actually done (and, where given, its reason or its reporting as a limitation), is correctly reported: it is not a contradiction (PRISMA 2020 item 24c). FAIL METHODS_PROTOCOL only when the Methods contradict the Protocol without saying so, or misstate what was done.",
    if ("STATISTICAL_METHODS_REPORTING" %in% names(rules)) paste(sprintf("For STATISTICAL_METHODS_REPORTING return exactly %d witnesses,", length(web_stat_records_distinct(stat))),
      "one per supplied passage ID, each with id, result, evidence_quote (the passage text copied in full) and manuscript_quote (a contiguous Methods excerpt with equivalent meaning), and include unsupported_claims (an empty array when there are none)."),
    "Return JSON only: {\"semantic_pass\":true,\"issues\":[],\"checks\":[{\"id\":\"...\",\"result\":\"PASS\",\"manuscript_quote\":\"...\",\"evidence_quote\":\"...\",\"explanation\":\"...\"}]}.")
  user <- paste("RULES:", as.character(jsonlite::toJSON(rules, auto_unbox = TRUE)),
    if (length(stat)) paste("STATISTICAL METHODS PASSAGES:", as.character(jsonlite::toJSON(web_stat_records_distinct(stat), auto_unbox = TRUE)), sep = "\n"),
    "FROZEN EVIDENCE:", evidence, "APPROVED PROTOCOL CONFIGURATION:", protocol,
    if (nzchar(search)) paste("EXECUTED SEARCH RECORD:", search, sep = "\n"), "MANUSCRIPT:", body, sep = "\n\n")
  r2 <- ask(web_r40_ai_steps()[[2]], system, user)
  if (!identical(r2$state, "COMPLETE")) return(done(list(state = r2$state, canonical = canonical_counts)))
  parsed <- parse(r2$text)
  if (!is.list(parsed)) return(done(list(state = "SEMANTIC_RESPONSE_INVALID", canonical = canonical_counts)))
  quote <- web_r40_network_quote_in
  sha <- function(q) digest::digest(q, algo = "sha256", serialize = FALSE)
  clip <- function(z) { z <- unlist(z, use.names = FALSE); if (is.character(z) && length(z)) substr(paste(z, collapse = " "), 1L, 400L) }
  semantic_checks <- list()
  for (id in names(rules)) {
    row <- Filter(function(r) is.list(r) && identical(r$id, id), parsed$checks)
    if (length(row) != 1L) next
    row <- row[[1]]
    if (identical(row$result, "FAIL")) {
      semantic_checks[[id]] <- list(result = "FAIL", manuscript_quote = clip(row$manuscript_quote),
        issue = clip(c(row$unsupported_claims, row$explanation)))
      next
    }
    if (identical(id, "STATISTICAL_METHODS_REPORTING")) {
      if (identical(row$result, "PASS") && is.list(row$unsupported_claims %||b2% list()) && !length(row$unsupported_claims)) {
        proof <- web_stat_methods_witnesses(row$witnesses, stat, methods)
        if (length(proof)) semantic_checks[[id]] <- c(list(result = "PASS"), proof)
      }
      next
    }
    passage <- if (identical(id, "METHODS_PROTOCOL")) methods else body
    source <- if (identical(id, "METHODS_PROTOCOL")) paste(protocol, search, sep = "\n") else evidence
    if (identical(row$result, "PASS") && quote(row$manuscript_quote, passage) && web_r40_network_quote_lines(row$evidence_quote, source))
      semantic_checks[[id]] <- list(result = "PASS", evidence_document = if (identical(id, "METHODS_PROTOCOL"))
        "approved_protocol_configuration" else "network_facts", manuscript_quote_sha256 = sha(row$manuscript_quote),
        evidence_quote_sha256 = sha(row$evidence_quote))
  }
  semantic_pass <- isTRUE(parsed$semantic_pass) && is.list(parsed$issues %||b2% list()) && !length(parsed$issues)
  canonical_counts$deterministic_pass <- TRUE
  canonical_counts$semantic_pass <- semantic_pass
  canonical_counts$semantic_contradictions_or_unsupported <- length(parsed$issues %||b2% list())
  canonical_counts$semantic_issues <- lapply(head(parsed$issues %||b2% list(), 5L), clip)
  canonical_counts$overall_status <- if (semantic_pass) "NETWORK_WEB_CHECKS_PASS" else "NETWORK_WEB_CHECKS_FAIL"
  done(list(state = "COMPLETE", canonical = canonical_counts, semantic_checks = semantic_checks, numeric_findings = list()))
}
