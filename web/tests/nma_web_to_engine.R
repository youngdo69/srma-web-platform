# End to end without a browser: analysis-ready two-arm rows (three-arm
# studies stored as two rows sharing an arm) -> web/R/nma.R -> R/27N.
# The result must equal netmeta run directly on the original arm data.
source("web/tests/fixtures/nma_fixture.R")
source("web/R/nma.R")
source("web/tests/fixtures/nma_rows.R")
data(smokingcessation)
s <- smokingcessation; s$study <- sprintf("S%02d", seq_len(nrow(s)))
node_names <- c(A = "No contact", B = "Self-help", C = "Individual counselling", D = "Group counselling")

# Each study becomes rows "arm j vs arm 1", the way two-arm extraction stores them.
rows <- list(); labels <- list()
for (i in seq_len(nrow(s))) for (j in 2:3) {
  t <- s[[paste0("treat", j)]][i]
  if (is.na(t) || !nzchar(t)) next
  id <- sprintf("%s-%d", s$study[i], j)
  rows[[id]] <- nma_row(id, s$study[i], ie = s[[paste0("event", j)]][i], it = s[[paste0("n", j)]][i],
    ce = s$event1[i], ct = s$n1[i])
  labels[[id]] <- nma_labels(id, node_names[[t]], node_names[[s$treat1[i]]])
}
d <- do.call(rbind, rows); lab <- do.call(rbind, labels)
stopifnot(nrow(d) == 26)   # 22 two-arm studies + 2 three-arm studies x 2 rows

conv <- web_nma_convert(d, lab, "OR")
stopifnot(!nrow(conv$issues), nrow(conv$arms) == 50)
dict <- web_nma_suggest_dictionary(conv)
inp <- web_nma_build_inputs(conv, dict)
root <- tempfile("nma-web-")
web_nma_write_inputs(root, inp, nma_spec(reference_treatment = "No contact"))
r <- nma_run(NULL, root = root)
stopifnot(identical(r$status$status, "PASS"))

p <- pairwise(list(treat1, treat2, treat3), event = list(event1, event2, event3), n = list(n1, n2, n3),
  studlab = study, data = s, sm = "OR")
nm <- netmeta(p, reference.group = "A", small.values = "undesirable", method.tau = "REML", warn = FALSE)
est <- nma_table(r, "estimates_vs_reference")
code <- setNames(names(node_names), node_names)[est$treatment]
# Arms reach netmeta in a different order than in the direct call, so the REML
# optimiser stops at a slightly different point (about 1e-10): compare at 1e-8.
stopifnot(isTRUE(all.equal(est$te_analysis_scale, unname(nm$TE.random[code, "A"]), tolerance = 1e-8)),
  isTRUE(all.equal(est$se_analysis_scale, unname(nm$seTE.random[code, "A"]), tolerance = 1e-8)))
het <- nma_table(r, "heterogeneity_consistency")
stopifnot(isTRUE(all.equal(het$tau2, nm$tau2, tolerance = 1e-8)), het$multi_arm_studies == 2, het$studies == 24)
stopifnot(identical(web_nma_numeric_contract(r$root)$status, "PASS"))
cat("nma_web_to_engine: PASS\n")
