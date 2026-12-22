# Diagnostic test accuracy (DTA) manuscripts: the pooled sensitivity and
# specificity pair of a bivariate model, reported as percentages with their
# confidence intervals; no comparator, effect or P value wording. Covers the
# Abstract, Methods, Results line, conclusion, QUADAS-2 / GRADE-DTA methods,
# the DTA tables (pooled accuracy, study 2x2, summary of findings), the
# PRISMA-DTA appendix, the statistical methods records and the R/40 facts.
# Project-neutral fixtures; no scientific runtime.
source("web/load.R",encoding="UTF-8")
dash<-intToUtf8(8211L)
joint<-list(analysis_group="G1",studies=4L,total_n=1200L,diseased_n=200L,non_diseased_n=1000L,
  rebuilt_tables=1L,completed_tables=0L,zero_cell_studies=0L,
  model_name="Bivariate binomial GLMM (correlated random effects)",model_structure="full",fallback_reason=NA_character_,
  tau2_logit_sensitivity=.4123,tau2_logit_specificity=.2211,rho=-.35,
  sensitivity=.8512,sensitivity_lower=.7811,sensitivity_upper=.9034,sensitivity_pred_lower=.62,sensitivity_pred_upper=.95,
  specificity=.9021,specificity_lower=.8533,specificity_upper=.9361,specificity_pred_lower=.74,specificity_pred_upper=.97,
  dor=52.71,dor_lower=25.1,dor_upper=110.62,lr_positive=8.69,lr_positive_lower=5.6,lr_positive_upper=13.5,
  lr_negative=.1652,lr_negative_lower=.107,lr_negative_upper=.254,
  sa_model_name="Reitsma bivariate normal-approximation model (correlated random effects)",sa_fallback_reason=NA_character_,
  sa_sensitivity=.8401,sa_sensitivity_lower=.77,sa_sensitivity_upper=.89,sa_specificity=.8977,sa_specificity_lower=.85,sa_specificity_upper=.93,
  sa_zero_cell_correction="0.5 added to every cell of 0 studies with a zero cell",
  deeks_status="NOT_DONE",deeks_note="Fewer than 10 studies (k = 4); Deeks' test was not done.")
study<-list(
  list(outcome_row_id="R1",screening_id="SCR_1",study="Alpha 2019",tp=45L,fp=20L,fn=5L,tn=180L,
    sensitivity=.9,sensitivity_lower=.78,sensitivity_upper=.97,specificity=.9,specificity_lower=.85,specificity_upper=.94,table_source="reported_2x2"),
  list(outcome_row_id="R2",screening_id="SCR_2",study="Beta 2021",tp=48L,fp=35L,fn=12L,tn=105L,
    sensitivity=.8,sensitivity_lower=.68,sensitivity_upper=.89,specificity=.75,specificity_lower=.67,specificity_upper=.82,
    table_source="rebuilt_from_sensitivity_specificity"))
comp<-function(k,m,est)list(dta_component=k,effect_measure=m,pooled_effect=est,lower_ci=joint[[paste0(k,"_lower")]],
  upper_ci=joint[[paste0(k,"_upper")]],tau2=joint[[paste0("tau2_logit_",k)]],studies=4L)
a1<-list(plan=list(role="PRIMARY",outcome="Type 2 diabetes",timepoint="At testing",effect_measure="DTA"),
  result=list(summary=list(studies=4L,effect_measure="DTA",pooled_effect=NA_real_,model_name=joint$model_name,
    tau2_method="Maximum likelihood (Laplace)",inference_test="Wald z"),
    dta=list(components=list(comp("sensitivity","SENS",joint$sensitivity),comp("specificity","SPEC",joint$specificity)),joint=joint),
    study_effects=study))
q<-list(population=list(description="Adults without known diabetes tested with both tests",values=list("Adults without known diabetes")),
  intervention=list(description="Index test: point-of-care HbA1c measurement",values="Point-of-care HbA1c test"),
  comparator=list(description="Reference standard: OGTT",values=list("Oral glucose tolerance test")),
  framework_elements=list(list(label="Population",values="Adults without known diabetes"),
    list(label="Diagnosis of interest",values="Type 2 diabetes")))
dom<-function(imp=0L)list(risk_of_bias=list(downgrade=0L),inconsistency=list(downgrade=0L),indirectness=list(downgrade=0L),
  imprecision=list(downgrade=imp),publication_bias=list(downgrade=0L))
cert<-list(entries=list(
  list(analysis_version="v1",component="sensitivity",outcome="Type 2 diabetes",certainty="Moderate",start="High",
    sof_prevalence=.1,sof_prevalence_source="MEDIAN_OF_INCLUDED_STUDIES",domains=dom(1L)),
  list(analysis_version="v1",component="specificity",outcome="Type 2 diabetes",certainty="High",start="High",
    sof_prevalence=.1,sof_prevalence_source="MEDIAN_OF_INCLUDED_STUDIES",domains=dom())))
ev<-list(tables=list(
  Overall_Review=list(list(screening_id="SCR_1",rob_tool="QUADAS-2 (2011)"),list(screening_id="SCR_2",rob_tool="QUADAS-2 (2011)")),
  Target_Study_Verification=list(list(screening_id="SCR_1",index_test="POC HbA1c (DCA Vantage)",reference_standard="75 g OGTT"),
    list(screening_id="SCR_2",index_test="POC HbA1c (Afinion)",reference_standard="75 g OGTT")),
  Target_Outcome_Verification=list(list(outcome_row_id="R1",threshold="6.5%"),list(outcome_row_id="R2",human_verified_threshold="6.1%"))))
x<-list(spec=list(title="Point-of-care HbA1c for diagnosing type 2 diabetes: diagnostic test accuracy"),
  source=list(route="QUANTITATIVE",research_question=q,analyses=list(v1=a1),certainty=cert,evidence=ev))

stopifnot(web_c2_9b_dta_review(x),web_c2_9b_is_dta(a1),!web_c2_9b_single_group(x),!web_c2_9b_is_single(a1))

# Abstract: both components as percentages, the participants, no P value or I-squared.
ab<-web_c2_9b_quant_abstract(x)
stopifnot(identical(ab,paste0("For type 2 diabetes (at testing; 4 studies, 1200 participants), the pooled sensitivity was 85.1% (95% CI 78.1",
  dash,"90.3%) and the pooled specificity was 90.2% (95% CI 85.3",dash,"93.6%).")),!grepl("P=|I\u00b2",ab))
# Secondary analyses are listed briefly.
x2<-x;a2<-a1;a2$plan$role<-"SENSITIVITY";x2$source$analyses$v2<-a2
stopifnot(grepl("Secondary analyses: Type 2 diabetes (4 studies): sensitivity 85.1%",web_c2_9b_quant_abstract(x2),fixed=TRUE))
# Methods sentence names the bivariate model, the sensitivity analysis and the SROC.
ms<-web_c2_9b_quant_methods_sentence(x)
stopifnot(grepl("^Sensitivity and specificity were pooled jointly with a bivariate random-effects binomial model",ms),
  grepl("The Reitsma bivariate model was fitted as a sensitivity analysis.",ms,fixed=TRUE),
  grepl("summary receiver operating characteristic (SROC) curve",ms,fixed=TRUE),!grepl("reduced model",ms))
xr<-x;xr$source$analyses$v1$result$dta$joint$fallback_reason<-"Fewer than 4 studies (k = 3): reduced model with uncorrelated random effects."
stopifnot(grepl("a reduced model with uncorrelated random effects was fitted",web_c2_9b_quant_methods_sentence(xr),fixed=TRUE))
# Conclusion: index test, target condition and per-component certainty; no comparison wording.
cc<-web_c2_9b_quant_conclusion(x)
stopifnot(identical(cc,paste0("Conclusions: In the primary analysis, the pooled sensitivity of the point-of-care HbA1c test for type 2 diabetes was 85.1% (95% CI 78.1",
  dash,"90.3%) (moderate certainty of evidence) and the pooled specificity was 90.2% (95% CI 85.3",dash,"93.6%) (high certainty of evidence).")),
  !grepl("compared with|associated|significant|effect|comparator",cc))
# Review question and eligibility.
stopifnot(identical(web_c2_9b_rationale(x),paste0("Among adults without known diabetes, the review estimated the diagnostic accuracy (sensitivity and specificity)",
  " of the point-of-care HbA1c test for type 2 diabetes, with the oral glucose tolerance test as the reference standard.")))
me<-web_c2_9b_methods(x)
stopifnot(grepl("Eligible studies enrolled adults without known diabetes, applied the point-of-care HbA1c test and the oral glucose tolerance test (the reference standard) to the same participants",me,fixed=TRUE),
  grepl("Risk of bias and concerns about applicability were assessed with QUADAS-2 (2011): risk of bias in four domains",me,fixed=TRUE),
  grepl("rated with GRADE for diagnostic test accuracy, separately for the sensitivity and the specificity",me,fixed=TRUE),
  grepl("case-control (two-gate) designs at low certainty",me,fixed=TRUE),
  grepl("at the median prevalence of the included studies",me,fixed=TRUE),!grepl("compared point-of-care",me))
# Certainty results name the component.
cr<-web_c2_9b_certainty_results(x$source)
stopifnot(grepl("- Type 2 diabetes, sensitivity: moderate certainty (downgraded for imprecision).",cr,fixed=TRUE),
  grepl("- Type 2 diabetes, specificity: high certainty.",cr,fixed=TRUE))
# Results line.
row<-as.data.frame(Filter(function(v)length(v)==1,a1$result$summary),stringsAsFactors=FALSE);row$analysis_group<-"PRIMARY Type 2 diabetes At testing"
rl<-web_c2_dta_result_line(row,a1)
stopifnot(grepl("^PRIMARY Type 2 diabetes At testing: k=4; 1200 participants \\(200 with and 1000 without the target condition\\)",rl),
  grepl("pooled sensitivity 85.1% (95% CI 78.1 to 90.3%), 95% prediction interval 62.0 to 95.0%",rl,fixed=TRUE),
  grepl("pooled specificity 90.2% (95% CI 85.3 to 93.6%)",rl,fixed=TRUE),
  grepl("diagnostic odds ratio 52.71 (95% CI 25.10 to 110.62)",rl,fixed=TRUE),
  grepl("negative likelihood ratio 0.17 (95% CI 0.11 to 0.25)",rl,fixed=TRUE),
  grepl("Model: Bivariate binomial GLMM (correlated random effects).",rl,fixed=TRUE),
  grepl("In the sensitivity analysis with the Reitsma bivariate normal-approximation model (correlated random effects), sensitivity was 84.0%",rl,fixed=TRUE),
  grepl("Deeks' test was not done.",rl,fixed=TRUE),!grepl("P=",rl))
# DTA tables.
fmt<-list(format_num=function(v)formatC(as.numeric(v),format="f",digits=2L))
tabs<-web_c2_9cd_dta_tables(x,"v1",a1,fmt)
stopifnot(length(tabs)==3L,
  identical(tabs[[1]]$title,"Approved type 2 diabetes (At testing) quantitative synthesis: pooled diagnostic accuracy"))
pt<-tabs[[1]]$data;val<-function(s)pt$Value[pt$Statistic==s]
stopifnot(identical(val("Studies"),"4"),identical(val("Participants (with / without the target condition)"),"200 / 1,000"),
  identical(val("Pooled sensitivity"),paste0("85.1% (95% CI 78.1",dash,"90.3%)")),
  identical(val("95% prediction interval, specificity"),"74.0 to 97.0%"),
  identical(val("Positive likelihood ratio"),paste0("8.69 (95% CI 5.60",dash,"13.50)")),
  identical(val("Correlation (rho)"),"-0.35"),!"Model note" %in% pt$Statistic,
  identical(val("Sensitivity analysis: specificity"),paste0("89.8% (95% CI 85.0",dash,"93.0%)")),
  identical(val("Deeks' funnel-plot asymmetry test"),joint$deeks_note))
st<-tabs[[2]]$data
stopifnot(grepl("index test results against the reference standard",tabs[[2]]$title,fixed=TRUE),
  identical(names(st),c("Study","Index test","Threshold","Reference standard","TP","FP","FN","TN",
    "Sensitivity, % (95% CI)","Specificity, % (95% CI)","2x2 table")),
  identical(st$Threshold,c("6.5%","6.1%")),identical(st$`Index test`[[1]],"POC HbA1c (DCA Vantage)"),
  identical(st$TP,c("45","48")),identical(st$`2x2 table`,c("Reported","Rebuilt from reported sensitivity and specificity")),
  identical(st$`Sensitivity, % (95% CI)`[[1]],paste0("90.0 (78.0",dash,"97.0)")))
sof<-tabs[[3]]$data;ref<-web_dta_sof(joint,.1)
stopifnot(identical(sof$`Test result`,ref$result),
  identical(sof$`Number per 1,000 (95% CI)`,paste0(ref$per_1000," (",ref$lower," to ",ref$upper,")")),
  identical(ref$per_1000,c(85,15,812,88)),identical(sof$`Certainty of evidence (GRADE)`,c("Moderate","Moderate","High","High")),
  grepl("At a prevalence of 10.0% (median of the included studies)",tabs[[3]]$note,fixed=TRUE))
# Without an approved GRADE-DTA record there is no summary-of-findings table.
xn<-x;xn$source$certainty<-NULL
stopifnot(length(web_c2_9cd_dta_tables(xn,"v1",a1,fmt))==2L)
# Assets: numbered DTA tables, the SROC figure title and the PRISMA-DTA appendix.
assets<-web_c2_9cd_quant_assets(list(tables=list(list(title="Table 1. Study characteristics",data=data.frame(a=1))),figures=list()),
  x,tempdir(),getwd(),tempdir())
titles<-vapply(assets$tables,`[[`,character(1),"title")
stopifnot(identical(substr(titles,1L,8L),c("Table 1.","Table 2.","Table 3.","Table 4.")),length(assets$checklists)==1L)
assets$figures<-list(list(title="Figure 2. Paired forest plot of sensitivity and specificity: Type 2 diabetes (At testing)"),
  list(title="Figure 3. Summary receiver operating characteristic (SROC) plot: Type 2 diabetes (At testing)"))
pd<-web_c2_9b_prisma_dta_items(x,assets)
where<-function(item)pd$`Where reported`[pd$Item==item]
stopifnot(identical(names(pd),c("Section","Item","Where reported")),
  identical(where("Results of individual studies: 2x2 data with sensitivity and specificity and their confidence intervals, with a forest or ROC plot"),
    "Reported: Table 3; Figure 2"),
  identical(where("Synthesis of results with confidence intervals and variability"),"Reported: Results; Table 2; Figure 3"),
  identical(where("Risk of bias and concerns about applicability"),"Reported: Methods, Risk of bias and certainty assessment (QUADAS-2)"),
  identical(where("Certainty of evidence and summary of findings"),"Reported: Results, Certainty of evidence; Table 4"),
  identical(where("Clinical role of the index test (intended use; minimally acceptable accuracy where applicable)"),"Author to complete"),
  identical(where("Identifies the report as a systematic review (and meta-analysis) of diagnostic test accuracy studies"),"Reported: Title"))
# An intervention review gets no PRISMA-DTA appendix.
ia<-list(plan=list(role="PRIMARY",outcome="Death",timepoint="1 year",effect_measure="RR"),result=list(summary=list(studies=3L,effect_measure="RR")))
stopifnot(!web_c2_9b_dta_review(list(source=list(analyses=list(v9=ia)))),!web_c2_9b_is_dta(ia))
# Statistical methods records: bivariate model, SROC, sensitivity analysis, Deeks' rule; no Q/I-squared or weighting claims.
recs<-list();add<-function(id,field,text,proof)recs[[length(recs)+1L]]<<-list(field=field,text=text)
web_stat_dta_records(add,"v1",list(outcome="Type 2 diabetes",definition="OGTT-defined",timepoint="At testing",design="Cross-sectional",
  population="Adults without known diabetes",methods=list(confidence="95%")),
  list(R="R 4.6.1",packages=list(lme4="1.1-35",metafor="4.6-0"),dta=list(joint=joint)),list(),TRUE)
fields<-vapply(recs,`[[`,character(1),"field");text<-paste(vapply(recs,`[[`,character(1),"text"),collapse=" ")
stopifnot(identical(fields,c("design_effect","model_ci","software","heterogeneity","sroc","dta_sensitivity_analysis","small_study_effects")),
  grepl("the table was rebuilt from them",text,fixed=TRUE),grepl("using lme4 version 1.1-35 and metafor version 4.6-0",text,fixed=TRUE),
  grepl("Cochran's Q and I-squared were not used",text,fixed=TRUE),grepl("at least 10 studies and was not done",text,fixed=TRUE),
  !grepl("inverse of their sampling variance",text,fixed=TRUE))
# The full statistical methods report passes for an approved DTA analysis:
# the plan's default model settings are not a conflict, and no Q, I-squared,
# weight or effect-direction gap is raised.
source("web/qc/runtime.R",encoding="UTF-8")
sha<-strrep("a",64L);fig<-strrep("b",64L);sroc<-strrep("c",64L)
pp<-list(group="g",outcome="Type 2 diabetes",definition="OGTT-defined",timepoint="At testing",design="Cross-sectional",
  population="adults without known diabetes",estimate_basis="RAW",effect_measure="DTA",methods=web_c1_methods(),
  role="PRIMARY",diagnostics=FALSE,exploratory=FALSE)
aa<-list(stage="APPROVED",evidence_version="e",plan=pp,result_review=list(gate_id="approval"),
  result=list(status="PASS",evidence_version="e",plan_sha256=web_c1_hash(pp),job_id="job",
    summary=a1$result$summary,dta=a1$result$dta,R="R version 4.6.1",packages=list(metafor="4.8-0",lme4="1.1-35"),
    canonical_scripts=list("27_run_universal_meta_analysis.R"=sha),study_effects=study,
    consistency=list(status="PASS",figure_sha256=fig,figure_annotation_source_sha256=sha,sroc_sha256=sroc),
    output_hashes=list("summary.csv"=sha,"forest.pdf"=fig,"sroc.pdf"=sroc)))
sp<-list(statistical_methods=list(missing_data="AVAILABLE_VERIFIED_INPUTS",significance=list(alpha=.05,sidedness="TWO_SIDED"),analyses=list()))
sx<-list(evidence_version="e",source=list(analyses=list(a=aa)))
sr<-web_stat_report(sx,list(),"PAIRWISE_META",sp,"a",NULL)
stext<-web_stat_methods_prose(sr)
stopifnot(identical(sr$status,"PASS"),grepl("bivariate random-effects binomial model",stext,fixed=TRUE),
  grepl("lme4 version 1.1-35",stext,fixed=TRUE),!grepl("REML|Knapp-Hartung|inverse of their sampling variance|Cochran's Q, I",stext))
# A plan for another measure is still a conflict.
bad<-sx;bad$source$analyses$a$plan$effect_measure<-"OR";bad$source$analyses$a$result$plan_sha256<-web_c1_hash(bad$source$analyses$a$plan)
stopifnot(identical(web_stat_report(bad,list(),"PAIRWISE_META",sp,"a",NULL)$status,"FAIL"))
# The renderer registers the joint values as facts; Final QC compares both table rows.
rs<-paste(readLines("web/R/manuscript_render.R",warn=FALSE),collapse="\n")
qc<-paste(readLines("web/R/final_qc_checks.R",warn=FALSE),collapse="\n")
stopifnot(grepl('add(paste0("A",v,".dta.",k)',rs,fixed=TRUE),
  grepl('if(identical(a$result$summary$effect_measure,"DTA")) {',qc,fixed=TRUE),
  grepl("a$result$consistency$sroc_sha256",qc,fixed=TRUE))
# R/40 registers the DTA joint values (also as percents) and each study's 2x2 counts.
root<-tempfile("r40dta-");dir.create(file.path(root,"G1"),recursive=TRUE)
utils::write.csv(as.data.frame(Filter(function(v)!is.null(v),joint),stringsAsFactors=FALSE),file.path(root,"G1/dta_joint_summary.csv"),row.names=FALSE)
utils::write.csv(do.call(rbind,lapply(study,as.data.frame,stringsAsFactors=FALSE)),file.path(root,"G1/study_effects_used.csv"),row.names=FALSE)
exprs<-parse("R/40_validate_manuscript_numerics_citations_consistency.R",keep.source=FALSE)
src<-vapply(exprs,function(e)paste(deparse(e,width.cutoff=500L)[[1L]],collapse=""),character(1))
from<-which(startsWith(src,"add_dta_fact <- "));to<-which(startsWith(src,"for (joint_path in dta_joint_files)"))
stopifnot(length(from)==1L,length(to)==1L,to>from)
env<-new.env(parent=globalenv())
env$r27_root<-root;env$fact_rows<-list();env$normalize_slash<-function(x)chartr("\\","/",x)
env$safe_num<-function(x)suppressWarnings(as.numeric(x))
env$safe_chr<-function(x,default="")if(is.null(x)||!length(x)||all(is.na(x)))default else trimws(as.character(x[[1]]))
env$safe_read_csv<-function(path)readr::read_csv(path,show_col_types=FALSE,progress=FALSE)
env$add_fact<-function(source,analysis_group,metric,value,unit="",source_text="")
  data.frame(metric=metric,canonical_value=as.numeric(value),stringsAsFactors=FALSE)
for(i in from:to)eval(exprs[[i]],env)
f<-do.call(rbind,env$fact_rows);fv<-function(m)f$canonical_value[f$metric==m]
stopifnot(isTRUE(all.equal(fv("dta_sensitivity_percent"),85.12)),isTRUE(all.equal(fv("dta_specificity_pred_lower_percent"),74)),
  isTRUE(all.equal(fv("dta_dor_upper"),110.62)),isTRUE(all.equal(fv("dta_sa_sensitivity_percent"),84.01)),
  identical(fv("dta_total_n"),1200),identical(fv("dta_study::tp"),c(45,48)),
  isTRUE(all.equal(fv("dta_study::sensitivity_lower_percent"),c(78,68))),!any(grepl("model_name",f$metric)))
r40<-paste(readLines("R/40_validate_manuscript_numerics_citations_consistency.R",warn=FALSE),collapse="\n")
stopifnot(grepl('%in% c("PROP", "SENS", "SPEC")',r40,fixed=TRUE))
# The SROC plot of a DTA analysis is a selectable manuscript figure.
mr<-paste(readLines("web/R/manuscript.R",warn=FALSE),collapse="\n")
stopifnot(grepl("as.character(result$sroc_path %||b2% character())",mr,fixed=TRUE),
  grepl("This is a review of diagnostic test accuracy.",mr,fixed=TRUE))
cat("manuscript_dta: PASS\n")

# The manuscript worker loads the module that defines the DTA summary of
# findings (it runs in the engine entry, not in the app).
entry<-paste(readLines("web/adapter/engine_entry.R",warn=FALSE),collapse="\n")
defs<-vapply(parse("web/R/protocol_certainty.R",keep.source=FALSE),function(e)
  if(is.call(e)&&identical(as.character(e[[1]]),"<-")&&is.name(e[[2]]))as.character(e[[2]]) else "",character(1))
stopifnot("web_dta_sof" %in% defs,grepl('"web/R/protocol_certainty.R"',entry,fixed=TRUE),
  grepl("web_dta_sof(",paste(readLines("web/R/manuscript.R",warn=FALSE),collapse="\n"),fixed=TRUE))
cat("PASS: manuscript worker loads the DTA summary of findings\n")

# Pilot findings (2026-12-22):
# - the SROC figure is recognised by its artifact name (staged paths are hashed);
# - the summary-of-findings table is named as such in the figures/tables sentence;
# - a proper-name test ("American Diabetes Association ...") keeps its capital;
# - the PRISMA-DTA appendix survives the frozen layout and reaches the Word file.
ms<-paste(readLines("web/R/manuscript.R",warn=FALSE),collapse="\n")
stopifnot(grepl('basename(c(as.character(art$name %||b2% ""),art$path))',ms,fixed=TRUE),
  any(grepl("^sroc.*[.](pdf|png)$|sroc_plot[.](pdf|png)$",basename(c("sroc_primary_type_2_diabetes_bbef6d0b.png","config/generated/manuscript_assets/ab12.png")),ignore.case=TRUE)),
  !any(grepl("^sroc.*[.](pdf|png)$|sroc_plot[.](pdf|png)$",basename(c("forest_primary_type_2_diabetes_bbef6d0b.png","config/generated/manuscript_assets/ab12.png")),ignore.case=TRUE)))
stopifnot(identical(web_c2_table_sentence(c("Table 1. Study characteristics","Table 2. Approved type 2 diabetes (at testing) quantitative synthesis",
  "Table 3. Study-level 2x2 data","Table 4. Summary of findings: type 2 diabetes")),
  "Study characteristics are presented in Tables 1 and 3, the approved pooled analyses in Table 2 and the summary of findings in Table 4."))
stopifnot(identical(web_c2_lcfirst("American Diabetes Association risk test"),"American Diabetes Association risk test"),
  identical(web_c2_lcfirst("Fasting glucose"),"fasting glucose"),identical(web_c2_lcfirst("Postoperative AKI"),"postoperative AKI"),
  identical(web_stat_lcfirst("Single test visit (cross-sectional)"),"single test visit (cross-sectional)"))
lay<-web_c2_source_layout(list(tables=list(),figures=list(),checklists=list(list(title="Appendix. PRISMA-DTA",
  data=data.frame(Section="Title",Item="Identify as DTA",`Where reported`="Reported: Title",check.names=FALSE),origin="PRISMA-DTA"))),tempdir())
back<-web_c2_source_assets(jsonlite::fromJSON(jsonlite::toJSON(lay,auto_unbox=TRUE,null="null"),simplifyVector=FALSE),list(),tempdir())
stopifnot(length(back$checklists)==1L,identical(back$checklists[[1]]$data$`Where reported`,"Reported: Title"),
  is.null(web_c2_source_layout(list(tables=list(),figures=list()),tempdir())$checklists))
if(all(vapply(c("officer","flextable"),requireNamespace,logical(1),quietly=TRUE))) {
  e<-list(style_map=list(heading1="heading 1",normal="Normal"))
  doc<-web_c2_9e_append_endmatter(officer::read_docx(),back,e)
  txt<-officer::docx_summary(doc)$text
  stopifnot(any(txt=="Appendix. PRISMA-DTA"),any(grepl("Identify as DTA",txt,fixed=TRUE)))
}
# A Discussion may name the verified positivity threshold of the index test.
np<-web_c2_defs(getwd(),40);xt<-x
xt$source$evidence$tables$Target_Outcome_Verification<-list(list(.verified_by="reviewer",threshold="Risk score \u22655"))
txt5<-"Referral at the threshold of 5 or more changes the yield."
stopifnot(isTRUE(tryCatch({web_c2_9f_numeric_source_gate(txt5,"Discussion",xt,np);TRUE},error=function(e)FALSE)))
xt$source$evidence$tables$Target_Outcome_Verification[[1]]$.verified_by<-""
stopifnot(!isTRUE(tryCatch({web_c2_9f_numeric_source_gate(txt5,"Discussion",xt,np);TRUE},error=function(e)FALSE)))
cat("PASS: DTA manuscript pilot findings\n")
