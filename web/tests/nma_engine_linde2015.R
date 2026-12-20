# Benchmark 2 (docs/NMA_IMPLEMENTATION_PLAN.md section 12.2):
# Linde K, et al. Ann Fam Med 2015;13:69-79 (doi:10.1370/afm.1687).
# Data: netmeta example Linde2015 (66 studies, 9 treatments). Outcome: response, OR.
# 1. Exact: R/27N equals netmeta run directly on the same data (1e-10).
# 2. Published: the paper's network ORs vs placebo (Table 3) came from a
#    Bayesian model, so they are matched within a stated tolerance:
#    |log OR difference| <= 0.05 and each estimate inside the published interval.
source("web/tests/fixtures/nma_fixture.R")
data(Linde2015)
d <- Linde2015
arms <- nma_wide_to_arms(d, "id", c("treatment1", "treatment2", "treatment3"),
  list(n = c("n1", "n2", "n3"), events = c("resp1", "resp2", "resp3")))
spec <- nma_spec(outcome = "Response", reference_treatment = "Placebo", method_tau = "REML")
r <- nma_run(spec, arms)
stopifnot(identical(r$status$status, "PASS"))

# Studies without response data in every arm are left out and listed, never imputed.
st <- nma_table(r, "studies")
left_out <- sort(as.integer(st$study_id[!st$used]))
stopifnot(identical(left_out, c(14L, 18L, 21L, 27L, 51L, 130L, 131L)),
  all(st$reason[!st$used] == "No data for this outcome"), sum(st$used) == 59)
het <- nma_table(r, "heterogeneity_consistency")
three_arm_used <- sum(nzchar(d$treatment3) & !is.na(d$treatment3) & !d$id %in% left_out)
stopifnot(het$studies == 59, het$treatments == 9, het$multi_arm_studies == three_arm_used)

# 1. Exact agreement with netmeta.
p <- pairwise(list(treatment1, treatment2, treatment3), event = list(resp1, resp2, resp3),
  n = list(n1, n2, n3), studlab = id, data = d, sm = "OR")
nm <- netmeta(p, reference.group = "Placebo", small.values = "undesirable", method.tau = "REML", warn = FALSE)
nma_check_exact(r, nm, "Placebo")

# 2. Published network ORs vs placebo for response (Linde 2015, Table 3).
published <- data.frame(
  treatment = c("TCA", "SSRI", "SNRI", "NRI", "Low-dose SARI", "NaSSa", "rMAO-A", "Hypericum"),
  or = c(1.75, 1.69, 1.75, 1.42, 1.80, 1.13, 1.06, 2.03),
  lower = c(1.42, 1.40, 1.24, 0.81, 1.17, 0.78, 0.67, 1.63),
  upper = c(2.15, 2.04, 2.47, 2.49, 2.76, 1.62, 1.66, 2.53), stringsAsFactors = FALSE)
est <- nma_table(r, "estimates_vs_reference")
m <- est[match(published$treatment, est$treatment), ]
stopifnot(!anyNA(m$effect), nrow(est) == 8)
gap <- abs(log(m$effect) - log(published$or))
if (any(gap > 0.05) || any(m$effect < published$lower | m$effect > published$upper)) {
  print(data.frame(published, toolkit = round(m$effect, 3), log_gap = round(gap, 3)))
  stop("Linde 2015 benchmark: estimates are outside the stated tolerance.")
}
stopifnot(identical(web_nma_numeric_contract(r$root)$status, "PASS"))
cat(sprintf("nma_engine_linde2015: PASS (largest log-OR gap %.3f)\n", max(gap)))
