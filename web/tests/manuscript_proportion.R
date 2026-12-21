# Single-group proportion (PROP) manuscripts: no comparator wording, no P value,
# pooled values as percentages. Project-neutral fixtures; no scientific runtime.
source("web/load.R",encoding="UTF-8")

prop<-function(role,outcome,est,lo,hi)list(
  plan=list(role=role,outcome=outcome,timepoint="At examination",effect_measure="PROP"),
  result=list(summary=list(studies=9L,effect_measure="PROP",pooled_effect=est,lower_ci=lo,upper_ci=hi,
    prediction_lower=.0913,prediction_upper=.5616,i2=95.31,tau2=.2729,
    model_name="Random-effects",tau2_method="REML",inference_test="Knapp-Hartung"),
    study_effects=list(list(study_id="S1",meta_input_type="raw_proportion"))))
x<-list(source=list(route="QUANTITATIVE",
  research_question=list(population="Adults with a chronic condition",
    intervention="The condition being measured",comparator="No comparator",
    outcomes="Proportion of adults who have the complication"),
  analyses=list(a1=prop("PRIMARY","Any complication",.26398,.19206,.35111)),
  certainty=list(entries=list(list(outcome="Any complication",certainty="Low")))))
stopifnot(web_c2_9b_single_group(x))

# Abstract result: percentage, no P value.
ab<-web_c2_9b_quant_abstract(x)
stopifnot(identical(ab,paste0("For Any complication (At examination; 9 studies), the pooled proportion was 26.4% (95% CI 19.2",
  intToUtf8(8211L),"35.1%); I",intToUtf8(178L)," 95%.")))
# Conclusion: the pooled proportion and certainty, never "compared with".
co<-web_c2_9b_quant_conclusion(x)
stopifnot(identical(co,paste0("Conclusions: In the primary analysis, the pooled proportion with any complication was 26.4% (95% CI 19.2",
  intToUtf8(8211L),"35.1%) (low certainty of evidence).")))
# Methods: logit-scale pooling.
stopifnot(identical(web_c2_9b_quant_methods_sentence(x),
  "Proportions were pooled on the logit scale using random-effects models (REML estimator; Knapp-Hartung confidence intervals) and back-transformed to percentages."))
# Review question: what was estimated, not "versus".
ra<-web_c2_9b_rationale(x)
stopifnot(identical(ra,"Among adults with a chronic condition, the review estimated the proportion of adults who have the complication."))
y<-x;y$source$research_question$outcomes<-"Diabetic retinopathy"
stopifnot(identical(web_c2_9b_rationale(y),"Among adults with a chronic condition, the review estimated the proportion with diabetic retinopathy."))
# Results line: percentages; tau-squared on the logit scale.
row<-as.data.frame(x$source$analyses$a1$result$summary,stringsAsFactors=FALSE)
row$analysis_group<-"PRIMARY Any complication At examination"
stopifnot(identical(web_c2_prop_result_line(row),paste0("PRIMARY Any complication At examination: k=9; pooled proportion 26.4% (95% CI 19.2 to 35.1%); ",
  "95% prediction interval 9.1 to 56.2%; I",intToUtf8(178L),"=95.3%; ",intToUtf8(964L),intToUtf8(178L),"=0.273 (logit scale)")))
stopifnot(identical(web_c2_pct(NA),"NR"))

# Comparative manuscripts are unchanged.
z<-x;z$source$analyses$a1$plan$effect_measure<-"RR";z$source$analyses$a1$result$summary$effect_measure<-"RR"
z$source$analyses$a1$result$summary$p_value<-.2
stopifnot(!web_c2_9b_single_group(z),grepl("; P=0.200;",web_c2_9b_quant_abstract(z),fixed=TRUE),
  grepl(" compared with no comparator",web_c2_9b_quant_conclusion(z),fixed=TRUE),
  grepl(" versus no comparator",web_c2_9b_rationale(z),fixed=TRUE))

# Statistical-methods phrases: readable design and no doubled "at".
stopifnot(identical(web_stat_design_phrase("Observational"),"observational studies"),
  identical(web_stat_design_phrase("RCT"),"randomized trials"),
  identical(web_stat_design_phrase("Quasi-experimental"),"studies of Quasi-experimental design"),
  identical(web_stat_timepoint_phrase("At study examination"),"at study examination"),
  identical(web_stat_timepoint_phrase("30 days"),"at 30 days"))
cat("manuscript_proportion: PASS\n")
