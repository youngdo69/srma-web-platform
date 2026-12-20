# R/40 for network meta-analyses (plan §18, Phase 7.4): deterministic network
# rules, the NMA profile and methods register, the v3 rule matrix, and the
# network-only Web route end to end with a mock AI transport (no paid call).
source("web/load.R")
source("web/qc/runtime.R", encoding = "UTF-8")
`%||%` <- function(a, b) if (is.null(a)) b else a

# ---- 1. Deterministic network rules ---------------------------------------------
good <- paste("# Drugs for response: a systematic review and network meta-analysis", "", "## Abstract", "", "Text.", "",
  "## Methods", "", "### Network meta-analysis", "The geometry of the network was described by its directly compared pairs.",
  "Global inconsistency was assessed with the design-by-treatment test. Treatments were ranked by P-scores.", "",
  "## Results", "", "A P-score is not the probability of being best.", "", "## References", "", "1. Ref.", sep = "\n")
g <- web_r40_network_guards(good, c("Table 2. Treatments in the network: Response"), c("Figure 2. Network of treatments: Response"), "STAR")
stopifnot(identical(g$NMA_PRISMA$result, "PASS"), is.null(g$NMA_RANKING), is.null(g$NMA_GEOMETRY))
bad <- sub("network meta-analysis\n", "meta-analysis\n", good, fixed = TRUE)
bad <- sub("A P-score is not the probability of being best.", "Drug B was the best treatment. The results were consistent across comparisons.", bad, fixed = TRUE)
b <- web_r40_network_guards(bad, character(), character(), "NO_CLOSED_LOOPS")
stopifnot(identical(b$NMA_PRISMA$result, "FAIL"), grepl("title", b$NMA_PRISMA$issue), grepl("network figure", b$NMA_PRISMA$issue),
  identical(b$NMA_RANKING$result, "FAIL"), identical(b$NMA_GEOMETRY$result, "FAIL"))
# A closed-loop network may report consistency tests.
stopifnot(is.null(web_r40_network_guards(bad, character(), character(), "CLOSED_LOOPS")$NMA_GEOMETRY))
cat("PASS: deterministic PRISMA-NMA items and ranking/consistency wording guards\n")

# PRISMA flow counts are evidence when the frozen flow passed the canonical check;
# a guideline edition is a name; a figure marker or a paragraph end ends a sentence.
px <- list(production = list(qc = list(publication_9cd = list(prisma_status = "CANONICAL_R35_PASS",
  prisma_counts = list(`Records identified` = 1180L, `Studies included in review` = 3L)))))
pl <- web_r40_network_prisma_lines(px)
stopifnot(any(pl == "- Records identified: 1180."), any(pl == "- Studies included in review: 3."),
  !length(web_r40_network_prisma_lines(list(production = list(qc = list(publication_9cd = list(prisma_status = "PENDING", prisma_counts = list(a = 1))))))),
  !length(web_r40_network_numbers(web_r40_network_claim_text("This is reported as a limitation (PRISMA 2020 item 24a)."))),
  !length(web_r40_network_numbers(web_r40_network_claim_text("See PRISMA-NMA checklist items 7 and 13b."))),
  identical(web_r40_network_numbers(web_r40_network_claim_text("PRISMA 2020 item 5: 12 studies.")), 12))
# The approved outcome name is a name: its time window is not a result, but a
# result number in the same sentence is still checked.
# Quotes: word for word, except the case of a mid-sentence quote's first letter.
src <- "In the network, compared with Placebo: Hypericum OR 2.15 (95% CI 0.69 to 6.72)."
stopifnot(web_r40_network_quote_in("Compared with Placebo: Hypericum OR 2.15", src),
  web_r40_network_quote_in("compared with Placebo: Hypericum OR 2.15", src),
  !web_r40_network_quote_in("Compared With Placebo: Hypericum OR 2.15", src),
  !web_r40_network_quote_in("compared with placebo: Hypericum OR 2.15", src),
  !web_r40_network_quote_in("Hypericum OR 2.51", src), !web_r40_network_quote_in("OR 2.15", src))
nm <- web_r40_network_outcome_names(c("## Network facts", "### Network meta-analysis: Response at approximately 6 to 8 weeks", "- x"))
stopifnot(identical(nm, "Response at approximately 6 to 8 weeks"),
  !length(web_r40_network_numbers(web_r40_network_claim_text(
    "In the network meta-analysis of Response at approximately 6 to 8 weeks, no treatment differed from Placebo.", nm))),
  identical(web_r40_network_numbers(web_r40_network_claim_text("Response at approximately 6 to 8 weeks: OR 2.15.", nm)), 2.15),
  identical(web_r40_network_numbers(web_r40_network_claim_text("Response at 6 to 8 weeks: OR 2.15.", nm)), c(6, 8, 2.15)))
dl <- web_r40_network_decision_lines(list(source = list(registration_record = list(status = "Not registered", reason = "Replication of Smith 2015."),
  protocol_amendment = list(approved_at = "2026-12-20T05:33:00Z", retrospective = TRUE, reason = "Pilot."))))
stopifnot(any(grepl("Not registered; reason recorded by the review team: Replication of Smith 2015.", dl, fixed = TRUE)),
  any(grepl("approved on 2026-12-20, documented retrospectively; reason: Pilot.", dl, fixed = TRUE)),
  !length(web_r40_network_decision_lines(list(source = list()))))
# The executed search (databases, last search date) is rebuilt from the signed
# canonical search records; an unsigned or altered record gives nothing.
sr <- tempfile("srch-"); dir.create(file.path(sr, "data/processed/search"), recursive = TRUE); dir.create(file.path(sr, "data/raw/search/pubmed"), recursive = TRUE)
writeLines(c("database,pmid", "PubMed,1", "Embase,2"), file.path(sr, "data/processed/search/all_database_records_before_deduplication.csv"))
writeLines(c("pmid,downloaded_at", "1,2026-11-03T10:00:00Z", "2,2026-12-01T09:00:00Z"), file.path(sr, "data/raw/search/pubmed/export.csv"))
rels <- c("data/processed/search/all_database_records_before_deduplication.csv", "data/raw/search/pubmed/export.csv")
sx <- list(source = list(evidence_manifest = stats::setNames(lapply(rels, function(r) web_c2_9cd_sha(file.path(sr, r))), rels)))
sl <- web_r40_network_search_lines(sr, sx)
stopifnot(identical(sl, c("- Databases searched: Embase; PubMed.", "- Last search (latest database export): December 2026.")))
cat("tampered\n", file = file.path(sr, rels[[1]]), append = TRUE)
stopifnot(identical(web_r40_network_search_lines(sr, sx), "- Last search (latest database export): December 2026."),
  !length(web_r40_network_search_lines(sr, list(source = list()))))
ls <- web_r40_network_line_sentences(c("### Heading 1", "Figure 1 shows the flow. <!-- ARTIFACT: A_1 --> Tables 1 to 3 show it.", "the next paragraph has 5."))
stopifnot(identical(ls, c("Figure 1 shows the flow.", "Tables 1 to 3 show it.", "the next paragraph has 5.")))
# ---- 2. Citations, coverage, identifiers -------------------------------------------
map <- lapply(1:5, function(i) list(pmid = as.character(100 + i), citation_number = i))
lib <- lapply(1:5, function(i) list(pmid = as.character(100 + i)))
stopifnot(!length(web_r40_network_citations("A [1]. B [2, 3]. C [4–5].", map, lib)),
  length(web_r40_network_citations("A [2]. B [1, 3]. C [4-5].", map, lib)) == 1L,
  any(grepl("never cited", web_r40_network_citations("A [1]. B [2].", map, lib))),
  any(grepl("without a reference", web_r40_network_citations("A [1-6].", map, lib))),
  any(grepl("outside", web_r40_network_citations("A [1-5].", map, lib[1:4]))),
  # The manuscript source shape: list(records = ..., provider = ...).
  !length(web_r40_network_citations("A [1]. B [2, 3]. C [4–5].", map, list(records = lib, provider = "PubMed"))),
  any(grepl("outside", web_r40_network_citations("A [1-5].", map, list(records = lib[1:4])))))
stopifnot(!length(web_r40_network_coverage("See Tables 2 to 4 and Table 5, Figure 1 and Figures 2–3.",
  c(paste("Table", 2:5), paste("Figure", 1:3)))), identical(web_r40_network_coverage("See Table 2.", c("Table 2", "Figure 4")), "Figure 4"))
stopifnot(!length(web_r40_network_identifiers("Plain text <!-- ARTIFACT: A_1 --> [1].")),
  length(web_r40_network_identifiers(paste("Row SCR_000123 and", strrep("a", 32), "and nma_league_table.csv"))) == 3L)
cat("PASS: citation order and map, table/figure coverage, internal identifiers\n")

# ---- 3. NMA profile and the statistical methods register ----------------------------
net <- list(version_id = "nv1", nma_id = "n1", report_job_id = "rj", label = "Network meta-analysis: Response (8 weeks)",
  plan = list(group = "G1", outcome = "Response", timepoint = "8 weeks", method_tau = "REML", effect_measure = "OR",
    reference_treatment = "Placebo"),
  result = list(status = "PASS", R = "R version 4.6.1", packages = list(netmeta = "3.7.0")),
  result_review = list(gate_id = "g1"), geometry = list(class = "STAR", loops = 0, inconsistency_df = 0), files = list())
x <- list(evidence_version = "ev", source = list(route = "QUANTITATIVE", analyses = list(), networks = list(nv1 = net)))
e <- list(synthesis_plan = list(status = "HUMAN_CONFIRMED", actor = "a", at = "t",
  decisions = list(list(analysis_group = "G1", mode = "QUANTITATIVE_CANDIDATE"))))
m <- srma_qc_adaptive_methods(x, e, TRUE, character())
stopifnot(identical(vapply(m, `[[`, "", "method"), "NMA"), identical(m[[1]]$execution, "VERIFIED_EXECUTION"))
rep <- web_stat_report(x, e, c("CORE", "NMA"), list())
fields <- vapply(rep$records, `[[`, "", "field")
stopifnot(all(c("network_model", "network_software", "network_inconsistency", "network_ranking") %in% fields),
  identical(rep$status, "PASS"), grepl("could not be assessed", rep$records[[which(fields == "network_inconsistency")]]$text),
  !grepl("netmeta", web_stat_methods_prose(rep)))
cat("PASS: approved networks are the NMA profile; the methods register binds their methods\n")

# ---- 4. The v3 rule matrix ---------------------------------------------------------------
settings <- list(engine_root = normalizePath("."))
item <- function(status, binding = NULL) list(status = status, reason = "r", binding = binding)
contract <- list(sha256 = strrep("b", 64), ready = TRUE, binding = list(inputs = list(
  protocol = item("PASS", list(version = "pv")), study_selection = item("PASS"), outcome_harmonization = item("NOT_APPLICABLE"),
  analyses = item("NOT_APPLICABLE", list(networks_sha256 = "h")), human_confirmation = item("PASS"),
  r38 = item("NOT_APPLICABLE"), r39 = item("NOT_APPLICABLE"), qc_policy = item("PASS", list(sha256 = strrep("c", 64))),
  networks = item("PASS", list(nv1 = list(geometry = "STAR"))))),
  execution = list(scope = list(project_id = "p"), sha256 = strrep("d", 64), ready = TRUE))
links <- list(prisma = list(stage = "VERIFIED_SOURCE", approval = "APPROVED"), references = list(stage = "VERIFIED_SOURCE", approval = "APPROVED"))
plan <- web_r40_validation_plan(settings, contract, list(profiles = list("CORE", "NMA")), links, list(), list(), list())
stopifnot(isTRUE(plan$supported), identical(plan$binding$ruleset, "r40-submission-matrix-v3"),
  all(names(web_r40_network_rules()) %in% names(plan$rules)), identical(plan$rules$NMA_CONSISTENCY$applicability, "NOT_APPLICABLE"),
  identical(plan$rules$NMA_RANKING$applicability, "REQUIRED"),
  all(vapply(plan$rules[c("PAIRWISE_STUDY_COUNTS", "PAIRWISE_ESTIMATES_CI", "PAIRWISE_DIRECTION")], `[[`, "", "applicability") == "NOT_APPLICABLE"),
  all(c("NMA_RANKING", "NMA_ESTIMATES_CI") %in% names(web_r40_semantic_rules(plan$rules))), !"NMA_PRISMA" %in% names(web_r40_semantic_rules(plan$rules)),
  is.list(plan$execution_scope))
# A complete bound run carries the executed network PRISMA check into the receipt
# (it is deterministic, not semantic, so it needs its own place in the list).
stopifnot(identical(plan$rules$NMA_PRISMA$applicability, "REQUIRED"), "NMA_PRISMA" %in% web_r40_proof_rule_ids(plan$rules),
  !"NMA_PRISMA" %in% web_r40_proof_rule_ids(plan$rules[setdiff(names(plan$rules), "NMA_PRISMA")]))
# A network-only automatic draft (no route field) is approved through its production record.
stopifnot(web_c2_production_draft(list(source = list(networks = list(n = 1)), production = list(qc = list()))),
  web_c2_production_draft(list(source = list(route = "NARRATIVE"), production = list(qc = list()))),
  !web_c2_production_draft(list(source = list(), sections = list(Abstract = list()))),
  !web_c2_production_draft(list(production = list(qc = list()), revision = list(fingerprint = "f"))))
cat("PASS: rule matrix v3 adds the network rules; pairwise rules do not apply to a network-only review\n")

# ---- 5. The network-only route end to end (mock AI) -----------------------------------
root <- tempfile("nma-r40-"); dir.create(file.path(root, "config"), recursive = TRUE)
writeLines("protocol:\n  synthesis_method: network meta-analysis\n  model: random effects", file.path(root, "config/project_config.yml"))
facts <- c("## Network meta-analysis — approved network facts", "", "- Response (8 weeks): 4 studies, 3 treatments, 3 directly compared pairs.",
  "- Drug A versus Placebo: OR 1.81 (95% CI 0.97 to 3.40); P = 0.064; evidence: Direct only; certainty: Moderate.",
  "- Ranking: Drug A P-score 0.63 (rank 2 of 3; a P-score is not a probability of being best).")
manuscript <- function(network_text, intro) paste("# Drugs for response: a systematic review and network meta-analysis", "",
  "## Abstract", "", "Background: depression is common [1].", "", "## Introduction", "", intro, "",
  "## Methods", "", "### Network meta-analysis", "The geometry of the network was described. Inconsistency could not be assessed. Treatments were ranked by P-scores.", "",
  "## Results", "", "### Network meta-analysis results", network_text, "", "Tables 1 to 2 and Figures 1 to 2 show the results.", "",
  "## Discussion", "", "Rankings were uncertain [2].", "", "## References", "", "1. A.", "2. B.", sep = "\n")
write_case <- function(md) {
  writeLines(md, file.path(root, "manuscript.md"), useBytes = TRUE)
  jsonlite::write_json(list(list(pmid = "11", citation_number = 1), list(pmid = "12", citation_number = 2)),
    file.path(root, "citation_map.json"), auto_unbox = TRUE)
  writeLines("{}", file.path(root, "manuscript_source.json"))
}
step_answers <- list()
calls <- character()
stub <- new.env(parent = globalenv())
stub$web_query <- function(...) data.frame(canonical_id = "canonical")
stub$srma_qc_policy_load <- function(...) list(sha256 = "policy", text = "policy")
stub$web_revision_archive <- function(...) list(manuscript.md = list(path = file.path(root, "manuscript.md")),
  citation_map.json = list(path = file.path(root, "citation_map.json")), manuscript_source.json = list(path = file.path(root, "manuscript_source.json")))
stub$web_c2_source_read <- function(...) list(layout = list(tables = list(list(label = "Table 1"), list(label = "Table 2")),
  figures = list(list(label = "Figure 1"), list(label = "Figure 2"))))
stub$web_version_root <- function(...) list(root = root)
stub$web_nma_dossier_facts <- function(...) list(lines = facts)
stub$web_r40_ai_call <- function(settings, scope, req, policy, transport, mode, lease) {
  calls <<- c(calls, req$step)
  if (startsWith(req$step, "01")) {
    ids <- regmatches(req$user, gregexpr("S[0-9]{3}", req$user))[[1]]
    return(list(state = "COMPLETE", id = req$step, text = as.character(jsonlite::toJSON(list(claims = lapply(unique(ids), function(i)
      step_answers$map(i, req$user))), auto_unbox = TRUE))))
  }
  list(state = "COMPLETE", id = req$step, text = step_answers$semantic)
}
run <- web_r40_network_run; environment(run) <- stub
pre <- list(packet = list(source = list(networks = list(nv1 = net), references = list(list(pmid = "11"), list(pmid = "12")),
  evidence = list(final_study_selection = list(study_ids = list("S1", "S2", "S3", "S4"))))),
  publication = list(r40_input_contract = contract))
plan$native_ready <- TRUE
network_text <- "The network included 4 studies comparing 3 treatments. Compared with Placebo, Drug A had OR 1.81 (0.97 to 3.40)."
quote_m <- "Compared with Placebo, Drug A had OR 1.81"
step_answers$map <- function(i, user) list(sentence_id = i, classification = "CURRENT_REVIEW", fact_ids = list("N003"), reason = "count")
step_answers$semantic <- as.character(jsonlite::toJSON(list(semantic_pass = TRUE, issues = list(), checks = c(
  lapply(c("NMA_ESTIMATES_CI", "NMA_RANKING"), function(id) list(id = id, result = "PASS", manuscript_quote = quote_m,
    evidence_quote = "Drug A versus Placebo: OR 1.81 (95% CI 0.97 to 3.40)")),
  list(list(id = "NMA_CERTAINTY", result = "PASS", manuscript_quote = "invented quote that is not in the manuscript",
    evidence_quote = "certainty: Moderate")))), auto_unbox = TRUE))
write_case(manuscript(network_text, "Four studies have compared these drugs."))
native <- run(NULL, settings, "actor", "p", "v", pre, plan, function() TRUE, mode = "MOCK")
stopifnot(identical(native$state, "COMPLETE"), identical(native$route, "WEB_NETWORK"), identical(calls, c("01_numeric_claim_mapping", "02_cross_section_consistency")),
  identical(native$canonical$overall_status, "NETWORK_WEB_CHECKS_PASS"), identical(native$canonical$numeric_claim_failures, 0L),
  identical(native$semantic_checks$NMA_ESTIMATES_CI$result, "PASS"), is.null(native$semantic_checks$NMA_CERTAINTY))
rules <- web_r40_execution_rules(plan, native, native$canonical$manuscript_sha256, "canonical", list(job_id = "j"))
stopifnot(identical(rules$NUMERIC_CLAIMS$result, "PASS"), identical(rules$CITATION_INTEGRITY$result, "PASS"),
  identical(rules$CROSS_SECTION_SEMANTICS$result, "PASS"), identical(rules$NMA_ESTIMATES_CI$result, "PASS"),
  identical(rules$NMA_CERTAINTY$result, "NOT_ASSESSED"), !web_r40_execution_complete(rules, native))
# An untraced number in the deterministic network text blocks the AI steps (nothing is spent).
calls <- character()
write_case(manuscript(sub("1.81", "1.91", network_text, fixed = TRUE), "Four studies have compared these drugs."))
blocked <- run(NULL, settings, "actor", "p", "v", pre, plan, function() TRUE, mode = "MOCK")
stopifnot(identical(blocked$state, "DETERMINISTIC_FINDING_BLOCKS_AI"), !length(calls), blocked$canonical$numeric_claim_failures == 1L)
# A mapped result number that differs from its fact is a numeric finding.
calls <- character()
# (Same scope as the pinned R/40: Abstract, Results and Discussion.)
write_case(sub("Rankings were uncertain [2].", "Five studies were included in 2020 trials with 7 arms. Rankings were uncertain [2].",
  manuscript(network_text, "Four studies have compared these drugs."), fixed = TRUE))
step_answers$map <- function(i, user) list(sentence_id = i, classification = "CURRENT_REVIEW", fact_ids = list("N003"), reason = "x")
wrong <- run(NULL, settings, "actor", "p", "v", pre, plan, function() TRUE, mode = "MOCK")
stopifnot(identical(wrong$state, "DETERMINISTIC_FINDING_BLOCKS_AI"), identical(calls, "01_numeric_claim_mapping"), wrong$canonical$numeric_claim_failures >= 1L)
# Introduction and Methods numbers are not mapped (Methods is audited in step 2).
calls <- character(); seen <- character()
step_answers$map <- function(i, user) { seen <<- c(seen, user); list(sentence_id = i, classification = "NON_RESULT", fact_ids = list(), reason = "x") }
write_case(manuscript(network_text, "Five studies were included in 2020 trials with 7 arms."))
scoped <- run(NULL, settings, "actor", "p", "v", pre, plan, function() TRUE, mode = "MOCK")
stopifnot(!any(grepl("2020 trials", seen, fixed = TRUE)))
unlink(root, recursive = TRUE)
cat("PASS: network-only Web route: deterministic checks, two journalled AI steps, exact-quote rule results, numeric findings\n")

# An evidence quote may join non-adjacent whole fact lines; each line must be verbatim.
local({
  src <- "- Model: random effects, OR, reference Placebo.\n- Transitivity judgement: some concerns.\n- Hypericum versus Placebo: OR 2.15 (95% CI 0.69 to 6.72)."
  stopifnot(web_r40_network_quote_lines("- Model: random effects, OR, reference Placebo.\n- Hypericum versus Placebo: OR 2.15 (95% CI 0.69 to 6.72).", src),
    !web_r40_network_quote_lines("- Model: random effects, OR, reference Placebo.\n- Hypericum versus Placebo: OR 2.51 (95% CI 0.69 to 6.72).", src),
    !web_r40_network_quote_lines("", src), !web_r40_network_quote_lines(NA_character_, src))
})
cat("PASS: evidence quotes are checked line by line\n")
