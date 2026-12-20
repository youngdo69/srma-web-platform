# R/27N, binary outcome with multi-arm trials (netmeta example data
# smokingcessation: 24 studies, 4 treatments, 2 three-arm studies).
source("web/tests/fixtures/nma_fixture.R")
data(smokingcessation)
s <- smokingcessation; s$study <- sprintf("S%02d", seq_len(nrow(s)))
arms <- nma_wide_to_arms(s, "study", c("treat1", "treat2", "treat3"),
  list(n = c("n1", "n2", "n3"), events = c("event1", "event2", "event3")))
p <- pairwise(list(treat1, treat2, treat3), event = list(event1, event2, event3), n = list(n1, n2, n3),
  studlab = study, data = s, sm = "OR")

for (method in c("DL", "REML")) {
  r <- nma_run(nma_spec(method_tau = method), arms)
  stopifnot(identical(r$status$status, "PASS"))
  nm <- netmeta(p, reference.group = "A", small.values = "undesirable", method.tau = method, warn = FALSE)
  nma_check_exact(r, nm, "A")
  stopifnot(identical(web_nma_numeric_contract(r$root)$status, "PASS"))
}

# Reference values for DL (the netmeta default), fixed after the first run.
r <- nma_run(nma_spec(method_tau = "DL"), arms)
est <- nma_table(r, "estimates_vs_reference")
stopifnot(identical(est$treatment, c("B", "C", "D")),
  isTRUE(all.equal(round(est$effect, 4), c(1.5162, 2.0822, 2.4653))))
het <- nma_table(r, "heterogeneity_consistency")
stopifnot(het$studies == 24, het$treatments == 4, het$multi_arm_studies == 2,
  round(het$tau2, 4) == 0.5989, round(het$design_by_treatment_q, 4) == 4.6635,
  het$design_by_treatment_df == 7)
tr <- nma_table(r, "treatments_and_ranking")
stopifnot(identical(tr$treatment[order(tr$p_score_rank)], c("D", "C", "B", "A")), sum(tr$is_reference) == 1)

# Direct vs indirect split: one row per comparison with direct evidence.
sp <- nma_table(r, "direct_indirect")
stopifnot(nrow(sp) == 6, all(sp$direct_studies > 0), all(sp$proportion_direct > 0 & sp$proportion_direct <= 1))

# Network structure and participants from arm data.
ns <- nma_table(r, "network_structure")
stopifnot(sum(ns$direct_studies) == 28, all(ns$studies_without_arm_counts == 0),
  ns$participants_from_arm_data[ns$treatment_1 == "A" & ns$treatment_2 == "B"] == 2867)

# The other ratio measure.
r2 <- nma_run(nma_spec(effect_measure = "RR"), arms)
p2 <- pairwise(list(treat1, treat2, treat3), event = list(event1, event2, event3), n = list(n1, n2, n3),
  studlab = study, data = s, sm = "RR")
nma_check_exact(r2, netmeta(p2, reference.group = "A", small.values = "undesirable", method.tau = "REML", warn = FALSE), "A")

# Same inputs give the same numbers.
r3 <- nma_run(nma_spec(method_tau = "DL"), arms)
for (t in web_nma_tables()) stopifnot(identical(nma_table(r, t), nma_table(r3, t)))

cat("nma_engine_binary: PASS\n")
