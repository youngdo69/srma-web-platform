# Reference discovery builds PubMed queries from the approved search concepts
# when no project-specific queries are configured; configured queries still win.
`%||b2%` <- function(a,b) if(is.null(a)) b else a
source("web/R/core.R")
src <- readLines("web/R/manuscript.R", warn = FALSE)
grab <- function(name){ s <- grep(paste0("^", name, " <- function"), src); e <- s + which(grepl("^}", src[(s+1):length(src)]))[1]; eval(parse(text=src[s:e]), envir=globalenv()) }
for (n in c("web_c2_handoff_one","web_c2_handoff_vec","web_c2_ref_config_text","web_c2_ref_words","web_c2_ref_concept","web_c2_ref_dimensions","web_c2_ref_concept_blocks","web_c2_ref_queries",
  "web_c2_ref_concept_matchers","web_c2_ref_concept_hits","web_c2_ref_relevance","web_c2_ref_relevance_one")) grab(n)
concepts <- list(
  list(free_text_terms=c("cardiac surgery","heart surgery"), abbreviations="CABG", controlled_vocabulary=list(pubmed_mesh_candidates="Cardiac Surgical Procedures")),
  list(free_text_terms=c("dapagliflozin","empagliflozin"), abbreviations="SGLT2"),
  list(free_text_terms="acute kidney injury", controlled_vocabulary=list(pubmed_mesh_candidates="Acute Kidney Injury")))
cfg <- list(project=list(title="Drug X and kidney injury after cardiac surgery"),
  research_question=list(population="adults undergoing cardiac surgery", intervention="drug x"),
  analysis=list(manuscript=list(.approved_search_concepts=concepts)))
q <- web_c2_ref_queries(cfg)
stopifnot(nrow(q) >= 4L, nrow(q) <= 8L, all(nchar(q$query) <= 800L),
  all(q$purpose == "APPROVED_SEARCH_CONCEPTS"),
  grepl('"Acute Kidney Injury"[MeSH Terms]', q$query[1], fixed = TRUE),
  any(grepl("systematic review[Publication Type]", q$query, fixed = TRUE)))
# Every concept query keeps the anchor (first) concept.
stopifnot(all(grepl('"cardiac surgery"[Title/Abstract]', q$query, fixed = TRUE)))
# Relevance: the approved concepts (synonyms, abbreviations, MeSH, plurals)
# count when the protocol words do not; the anchor plus one more topic concept
# is required, a study-design concept is not a topic, animal-only work is out.
rel_cfg <- cfg
rel_cfg$analysis$manuscript$.approved_search_concepts <- c(concepts,
  list(list(concept_id = "study_design", label = "Randomized controlled trials", free_text_terms = "random*")))
rec <- function(title, abstract = "", mesh = "Humans") list(title = title, abstract = abstract, mesh_terms = mesh, publication_types = "Journal Article")
r <- web_c2_ref_relevance(list(
  rec("Empagliflozin after heart surgeries", "A cohort."),                       # anchor (plural) + intervention
  rec("SGLT2 inhibition and renal outcomes", "Patients after CABG."),            # abbreviations only
  rec("Kidney outcomes in a randomised cohort", "", "Acute Kidney Injury; Humans"), # one topic + design only
  rec("Heart surgery: a randomized trial", "Randomization."),                     # anchor + design only
  rec("Dapagliflozin in heart surgery rats", "", "Animals; Rats")), rel_cfg)        # animal-only
stopifnot(identical(vapply(r, function(x) isTRUE(x$eligible), logical(1)), c(TRUE, TRUE, FALSE, FALSE, FALSE)),
  identical(r[[1]]$reason, "APPROVED_CONCEPT_MATCH_REQUIRES_HUMAN_REVIEW"), r[[1]]$score > r[[2]]$score)
legacy_cfg <- rel_cfg; legacy_cfg$analysis$manuscript$.approved_search_concepts <- NULL
stopifnot(!isTRUE(web_c2_ref_relevance(list(rec("SGLT2 inhibition and renal outcomes", "Patients after CABG.")), legacy_cfg)[[1]]$eligible))
cfg$analysis$manuscript$reference_discovery_queries <- c("custom query one")
stopifnot(identical(web_c2_ref_queries(cfg)$query, "custom query one"))           # configured queries win
cfg$analysis$manuscript$reference_discovery_queries <- NULL; cfg$analysis$manuscript$.approved_search_concepts <- NULL
stopifnot(all(web_c2_ref_queries(cfg)$purpose != "APPROVED_SEARCH_CONCEPTS"))       # legacy fallback
cat("reference_concept_queries: PASS\n")
