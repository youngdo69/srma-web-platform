# Single-group mean (MEAN) and incidence-rate (IR) manuscripts: one group,
# no comparator wording, no P value, the unit or rate scale with every pooled
# value. Project-neutral fixtures; no scientific runtime.
source("web/load.R",encoding="UTF-8")
dash<-intToUtf8(8211L)
an<-function(measure,outcome,est,lo,hi,unit,pl,pu)list(
  plan=list(role="PRIMARY",outcome=outcome,timepoint="During follow-up",effect_measure=measure),
  result=list(summary=list(studies=6L,effect_measure=measure,pooled_effect=est,lower_ci=lo,upper_ci=hi,
    prediction_lower=pl,prediction_upper=pu,i2=96.12,tau2=.2939,q=128.4,q_df=5L,effect_unit=unit,
    model_name="Random-effects",tau2_method="REML",inference_test="Knapp-Hartung"),
    study_effects=list(list(study_id="S1"))))
q<-list(population="Adults with type 2 diabetes",intervention="",comparator="",outcomes="HbA1c")
mx<-list(source=list(route="QUANTITATIVE",research_question=q,
  analyses=list(a1=an("MEAN","HbA1c",7.9712,7.3801,8.5655,"%",6.46,9.49)),
  certainty=list(entries=list(list(outcome="HbA1c",certainty="Moderate")))))
rq<-q;rq$outcomes<-"stroke"
rx<-list(source=list(route="QUANTITATIVE",research_question=rq,
  analyses=list(a1=an("IR","Stroke",6.9312,5.3841,8.9206,"per 1,000 person-years",5.38,8.92)),
  certainty=list(entries=list(list(outcome="Stroke",certainty="Low")))))
stopifnot(web_c2_9b_single_group(mx),web_c2_9b_single_group(rx))

# Abstract: the pooled value with its unit, no P value.
stopifnot(identical(web_c2_9b_quant_abstract(mx),paste0("For HbA1c (during follow-up; 6 studies), the pooled mean was 7.97% (95% CI 7.38",
  dash,"8.57%); I",intToUtf8(178L)," 96%.")),
  identical(web_c2_9b_quant_abstract(rx),paste0("For stroke (during follow-up; 6 studies), the pooled incidence rate was 6.93 per 1,000 person-years (95% CI 5.38",
  dash,"8.92); I",intToUtf8(178L)," 96%.")))
# Conclusion.
stopifnot(identical(web_c2_9b_quant_conclusion(mx),paste0("Conclusions: In the primary analysis, the pooled mean HbA1c was 7.97% (95% CI 7.38",
  dash,"8.57%) (moderate certainty of evidence).")),
  identical(web_c2_9b_quant_conclusion(rx),paste0("Conclusions: In the primary analysis, the pooled incidence rate of stroke was 6.93 per 1,000 person-years (95% CI 5.38",
  dash,"8.92) (low certainty of evidence).")))
# Methods.
stopifnot(identical(web_c2_9b_quant_methods_sentence(mx),
  "Means were pooled on their original scale using random-effects models (REML estimator; Knapp-Hartung confidence intervals)."),
  identical(web_c2_9b_quant_methods_sentence(rx),
  "Incidence rates were pooled on the log scale using random-effects models (REML estimator; Knapp-Hartung confidence intervals) and back-transformed to rates per person-time."))
# Review question.
stopifnot(identical(web_c2_9b_rationale(rx),"Among adults with type 2 diabetes, the review estimated the incidence rate of stroke."),
  grepl("the review estimated the mean ",web_c2_9b_rationale(mx),fixed=TRUE))
# Results lines.
row<-function(x){r<-as.data.frame(x$source$analyses$a1$result$summary,stringsAsFactors=FALSE);r$analysis_group<-"PRIMARY";r}
lm<-web_c2_single_result_line(row(mx),mx$source$analyses$a1)
lr<-web_c2_single_result_line(row(rx),rx$source$analyses$a1)
stopifnot(identical(lm,paste0("PRIMARY: k=6; pooled mean 7.97% (95% CI 7.38 to 8.57%); 95% prediction interval 6.46 to 9.49%; I",
  intToUtf8(178L),"=96.1%; ",intToUtf8(964L),intToUtf8(178L),"=0.294; Cochran's Q=128.40 with 5 degrees of freedom")),
  grepl("pooled incidence rate 6.93 per 1,000 person-years (95% CI 5.38 to 8.92)",lr,fixed=TRUE),
  grepl("=0.294 (log scale)",lr,fixed=TRUE), !grepl("P=",paste(lm,lr)))
# GRADE methods name single-group estimates, not prevalence, for these measures.
g<-list(analyses=rx$source$analyses,certainty=list(entries=list(list(start="High",design="Observational"))))
stopifnot(grepl("pooled single-group estimates from observational studies started at high certainty",
  web_c2_9b_rob_certainty_methods(g),fixed=TRUE))
# Mixed-case terms keep their case; ordinary words are lower-cased.
stopifnot(identical(web_c2_lcfirst("HbA1c"),"HbA1c"),identical(web_c2_lcfirst("LDL-C level"),"LDL-C level"),
  identical(web_c2_lcfirst("Any complication"),"any complication"),identical(web_c2_lcfirst("Stroke"),"stroke"))
g$evidence$tables$Overall_Review<-list(list(rob_tool="Hoy prevalence (2012)"))
stopifnot(grepl("Hoy prevalence (2012), applied to the single-group estimate of each study (incidence rate);",
  web_c2_9b_rob_certainty_methods(g),fixed=TRUE))
# Mid-sentence outcome, population and time-point names keep acronyms
# ("follow-up on ART", never "art") and lower-case only ordinary first words.
stopifnot(identical(web_stat_lcfirst("Incident tuberculosis"), "incident tuberculosis"),
  identical(web_stat_lcfirst("HIV-positive adults"), "HIV-positive adults"),
  identical(web_c2_lcfirst("Follow-up on ART"), "follow-up on ART"))
ms <- paste(readLines("web/R/manuscript.R", warn = FALSE), collapse = "\n")
stopifnot(!grepl("tolower(web_c2_9cd_stem(a$plan$timepoint))", ms, fixed = TRUE),
  grepl('paste(c(MEAN="mean",IR="incidence rate",COR="correlation coefficient")[used],collapse=" or ")', ms, fixed = TRUE),
  grepl('". Approved ",web_c2_lcfirst(web_c2_9cd_stem(a$plan$outcome))', ms, fixed = TRUE),
  grepl("Do not write numbers out in words", ms, fixed = TRUE))
cat("manuscript_single_group: PASS\n")
