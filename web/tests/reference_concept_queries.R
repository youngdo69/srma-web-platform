# Reference discovery builds PubMed queries from the approved search concepts
# when no project-specific queries are configured; configured queries still win.
`%||b2%` <- function(a,b) if(is.null(a)) b else a
source("web/R/core.R")
src <- readLines("web/R/manuscript.R", warn = FALSE)
grab <- function(name){ s <- grep(paste0("^", name, " <- function"), src); e <- s + which(grepl("^}", src[(s+1):length(src)]))[1]; eval(parse(text=src[s:e]), envir=globalenv()) }
for (n in c("web_c2_handoff_one","web_c2_handoff_vec","web_c2_ref_config_text","web_c2_ref_words","web_c2_ref_concept","web_c2_ref_dimensions","web_c2_ref_concept_blocks","web_c2_ref_queries")) grab(n)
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
cfg$analysis$manuscript$reference_discovery_queries <- c("custom query one")
stopifnot(identical(web_c2_ref_queries(cfg)$query, "custom query one"))           # configured queries win
cfg$analysis$manuscript$reference_discovery_queries <- NULL; cfg$analysis$manuscript$.approved_search_concepts <- NULL
stopifnot(all(web_c2_ref_queries(cfg)$purpose != "APPROVED_SEARCH_CONCEPTS"))       # legacy fallback
cat("reference_concept_queries: PASS\n")
