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
cat("design_class: PASS\n")
