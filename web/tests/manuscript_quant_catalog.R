# The quantitative (meta-analysis) manuscript catalog must supply included-study
# PMIDs, a title and a language for one-click generation, like the narrative route.
m <- paste(readLines("web/R/manuscript.R", warn = FALSE), collapse = "\n")
i <- regexpr("web_c2_catalog <- function(con,settings,actor,project_id,version_id) {\n  c <- web_b2_context", m, fixed = TRUE)
stopifnot(i > 0)
blk <- substr(m, i, i + 2200)
for (s in c("out <- web_c2_catalog_canonical(", "web_c2_handoff_pmid_candidates(c$packet,",
            "web_b2_final_active_reports(c$packet,TRUE)", "out$pmids <-", "out$title <-", "out$language <-"))
  stopifnot(grepl(s, blk, fixed = TRUE))
u <- paste(readLines("web/ui/manuscript.R", warn = FALSE), collapse = "\n")
stopifnot(grepl("pmids<-unique(as.character(unlist(c$pmids", u, fixed = TRUE),
          grepl("title<-trimws(as.character(c$title", u, fixed = TRUE))
cat("manuscript_quant_catalog: PASS\n")
