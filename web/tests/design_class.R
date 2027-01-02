# R/26 design class: cross-sectional studies and surveys are observational
# designs. They used to fall into "Other_or_Unclear", which mislabels every
# prevalence review in the analysis plan.
exprs <- parse("R/26_finalize_human_verified_extraction.R", keep.source = FALSE)
env <- new.env()
for (e in exprs) {
  if (is.call(e) && identical(as.character(e[[1]]), "<-") &&
      is.name(e[[2]]) && as.character(e[[2]]) %in% c("clean_text", "infer_design_class"))
    eval(e, env)
}
stopifnot(is.function(env$infer_design_class))
got <- env$infer_design_class(c(
  "Hospital-based prospective cross-sectional study",
  "Institution-based cross sectional study",
  "Community survey",
  "Randomised controlled trial",
  "Retrospective cohort",
  "Case report"))
stopifnot(identical(got, c("Observational", "Observational", "Observational",
                           "RCT", "Observational", "Other_or_Unclear")))
# "Nonrandomized" is not a randomized trial: R/26 (analysis design) and R/36
# (risk-of-bias tool) must agree.
for (e in parse("R/36_generate_risk_of_bias.R", keep.source = FALSE))
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && is.name(e[[2]]) && as.character(e[[2]]) == "infer_design_class") {
    r36 <- new.env(); eval(e, r36)
  }
not_rct <- c("Retrospective review of a prospective, nonrandomized, two-center cohort", "Non-randomized controlled trial",
  "Non randomised comparative study", "Quasi-randomized trial", "Patients were not randomized")
rct <- c("Randomized controlled trial", "Cluster-randomised trial", "Randomized trial with a nonrandomized comparison arm")
stopifnot(all(env$infer_design_class(not_rct) == "Observational"), all(env$infer_design_class(rct) == "RCT"),
  all(vapply(not_rct, r36$infer_design_class, "") == "NRSI"), all(vapply(rct, r36$infer_design_class, "") == "RCT"))
cat("design_class: PASS\n")
