# T1 (2026-12): generated Abstract/Methods/Results sentences state recorded facts.
# Project-neutral fixtures; no provider, no scientific runtime.
source("web/load.R",encoding="UTF-8")

advice<-c("require the canonical search record","final author assessment is required",
  "Interpret the approved","must be confirmed against","require confirmation from",
  "should be stated in the submitted","no PRISMA counts are inferred","The author must verify",
  "require the same-review R/35","require the corresponding source-backed")
no_advice<-function(text)for(a in advice)stopifnot(!grepl(a,text,fixed=TRUE))

row<-function(id,cls,ni,nc,type="raw_dichotomous")list(study_id=id,design_class=cls,
  final_intervention_total=ni,final_comparator_total=nc,meta_input_type=type)
analysis<-function(role,outcome,rows,est,lo,hi,measure="RR")list(
  plan=list(role=role,outcome=outcome,timepoint="30 days",effect_measure=measure),
  result=list(summary=list(studies=length(rows),effect_measure=measure,pooled_effect=est,lower_ci=lo,upper_ci=hi,
    p_value=.2,i2=10,model_name="Random-effects",tau2_method="REML",inference_test="Knapp-Hartung"),
    study_effects=rows))
trials<-list(row("T1","RCT",100,101),row("T2","RCT",50,49),row("T3","RCT",20,25))
cohorts<-list(row("C1","Observational",300,900),row("C2","Observational",40,80))
x<-list(source=list(route="QUANTITATIVE",
  research_question=list(population=list(description="Adults undergoing elective surgery"),
    intervention=list(description="Drug A"),comparator=list(description="Placebo or usual care"),
    outcomes=list(primary="Complication")),
  search=list(databases=list(medline=list(enabled=TRUE,display_name="MEDLINE"),
    trialreg=list(enabled=TRUE,display_name="Trial Register"),other=list(enabled=FALSE))),
  analyses=list(a1=analysis("PRIMARY","Complication (trials)",trials,.6,.3,1.2),
    a2=analysis("SECONDARY","Complication (cohorts)",cohorts,.7,.5,.9),
    a3=analysis("SECONDARY","Death (trials)",trials[1:2],1,.5,2)),
  certainty=list(entries=list(list(outcome="Complication (trials)",certainty="Low")))))

# --- Search sentence: from the executed record; planned-but-unsearched sources named.
rec<-list(databases=list("MEDLINE"),last_searched="March 2025")
s<-web_c2_9b_search_sentence(x$source,rec,body=TRUE)
stopifnot(identical(s,"MEDLINE was searched; the last search was run in March 2025. Trial Register was specified in the protocol but not searched."))
stopifnot(identical(web_c2_9b_search_sentence(x$source,rec),"MEDLINE was searched; the last search was run in March 2025."))
missing<-web_c2_9b_search_sentence(x$source,NULL)
stopifnot(startsWith(missing,"[AUTHOR REQUIRED:"))
# The marked field is caught by the existing Final QC placeholder rule.
stopifnot(grepl("AUTHOR[- ]REQUIRED",missing,ignore.case=TRUE))
stopifnot(identical(web_c2_9b_configured_databases(list(search=list(databases=list(pubmed=TRUE,embase=FALSE)))),
  c(pubmed="pubmed")))

# --- Participants: frozen per-arm totals, largest analysis per design, all studies covered.
p<-web_c2_9b_participants(x,5L)
stopifnot(identical(p,paste0("Of these, three were randomized trials (170 participants analyzed in the intervention arms and 175 in the comparator arms)",
  " and two were observational studies (340 participants analyzed in the intervention arms and 980 in the comparator arms).")))
stopifnot(identical(web_c2_9b_participants(x,6L),""))       # designs do not account for every study
y<-x;y$source$analyses$a2$result$study_effects[[1L]]$final_comparator_total<-NA
stopifnot(identical(web_c2_9b_participants(y,5L),""))       # a missing arm total is never filled in
y<-x;y$source$analyses$a1$result$study_effects[[2L]]$study_id<-"T1"
stopifnot(identical(web_c2_9b_participants(y,5L),""))       # multi-row studies are not double-counted
y<-x;y$source$analyses$a1$result$study_effects[[1L]]$final_intervention_total<-NULL
y$source$analyses$a1$result$study_effects[[1L]]$final_intervention_n<-100
stopifnot(grepl("170 participants",web_c2_9b_participants(y,5L),fixed=TRUE))  # continuous outcomes use *_n
y<-x;y$source$analyses$a4<-analysis("SECONDARY","Death (other trials)",list(row("T1","RCT",100,101),row("T4","RCT",9,9)),1,.5,2)
stopifnot(identical(web_c2_9b_participants(y,6L),""))       # a trial outside the chosen analysis: no totals
# Body Methods (not revisable in the app) state gaps as facts, never as a marker.
stopifnot(identical(web_c2_9b_search_sentence(x$source,NULL,body=TRUE),"The canonical search record does not name the databases searched."))
stopifnot(identical(web_c2_9b_search_sentence(list(),list(databases=list("MEDLINE")),body=TRUE),
  "MEDLINE was searched. The database exports do not record the search date."))

# --- Conclusion: factual, from the primary analysis and its recorded certainty.
cc<-web_c2_9b_quant_conclusion(x)
stopifnot(identical(cc,"Conclusions: In the primary analysis, drug A was not associated with a statistically significant difference in Complication (trials) compared with placebo or usual care (low certainty of evidence)."))
y<-x;y$source$analyses$a1$result$summary$upper_ci<-.9
stopifnot(grepl("was associated with a lower risk of Complication (trials)",web_c2_9b_quant_conclusion(y),fixed=TRUE))
y$source$analyses$a1$result$study_effects<-lapply(trials,function(r){r$meta_input_type<-"reported_effect";r})
stopifnot(grepl("statistically significant difference in",web_c2_9b_quant_conclusion(y),fixed=TRUE))
y<-x;y$source$analyses$a1$result$summary$lower_ci<-NA
stopifnot(startsWith(web_c2_9b_quant_conclusion(y),"[AUTHOR REQUIRED:"))
stopifnot(identical(web_c2_9b_quant_methods_sentence(x),
  "Effect estimates (RR) were pooled using random-effects models (REML estimator; Knapp-Hartung confidence intervals)."))

# --- PRISMA sentences from the R/35 count audit.
counts<-list("Records identified"=223L,"Duplicate records removed"=1L,"Records after deduplication"=222L,
  "Records screened"=222L,"Records excluded at title/abstract"=209L,"Reports sought for retrieval"=13L,
  "Reports not retrieved"=1L,"Reports assessed for eligibility"=12L,
  "Reports excluded after eligibility assessment"=5L,"Studies included in review"=5L)
long<-web_c2_9cd_prisma_sentence(counts,5L)
stopifnot(identical(long,paste0("The search identified 223 records; after 1 duplicate was removed, 222 were screened by title and abstract and 209 excluded. ",
  "Of 13 reports sought for retrieval, 1 could not be retrieved; 12 full-text reports were assessed for eligibility and 5 excluded, leaving 5 included studies (Figure 1).")))
stopifnot(identical(web_c2_9cd_prisma_sentence(counts,7L),""))            # count conflict: no sentence
stopifnot(identical(web_c2_9cd_prisma_sentence(counts[-3L][-1L],5L),""))  # incomplete audit: no sentence
f<-tempfile(fileext=".csv")
writeLines(c("item,count",paste0(names(counts),",",unlist(counts))),f)
stopifnot(identical(web_c2_9cd_prisma_counts(f),counts))
# JSON round trip (production QC record) keeps the sentence identical.
rt<-jsonlite::fromJSON(jsonlite::toJSON(counts,auto_unbox=TRUE),simplifyVector=FALSE)
stopifnot(identical(web_c2_9cd_prisma_sentence(rt,5L),long))

# --- Search record from canonical, hash-verified snapshot files only.
root<-tempfile("snap");dir.create(file.path(root,"data/raw/search/db"),recursive=TRUE)
dir.create(file.path(root,"data/processed/search"),recursive=TRUE)
all<-file.path(root,"data/processed/search/all_database_records_before_deduplication.csv")
writeLines(c("database,title","MEDLINE,a","Trial Register,b","MEDLINE,c"),all)
raw<-file.path(root,"data/raw/search/db/export.csv")
writeLines(c("database,downloaded_at","MEDLINE,2025-03-02 10:00:00","MEDLINE,2025-02-27 09:00:00"),raw)
manifest<-list("data/raw/search/db/export.csv"=web_c2_9cd_sha(raw))
r<-web_c2_9cd_search_record(root,manifest,c(all_database_records_before_deduplication.csv=all))
stopifnot(identical(unlist(r$databases),c("MEDLINE","Trial Register")),identical(r$last_searched,"March 2025"))
manifest[[1L]]<-strrep("0",64L)                                          # altered export: date not used
stopifnot(identical(web_c2_9cd_search_record(root,manifest,c(all_database_records_before_deduplication.csv=all))$last_searched,""))

# --- Full Abstract: no advice text; flow and participants follow "Results:".
abs<-web_c2_9b_abstract(x,"","",search_record=rec)
abs<-web_c2_9cd_abstract(abs,list(prisma_status="CANONICAL_R35_PASS",studies_included=5L,prisma_counts=counts),x)
no_advice(abs)
stopifnot(grepl("Results: Of 222 records screened, 5 studies were included (Figure 1). Of these, three were randomized trials",abs,fixed=TRUE))
stopifnot(grepl("Methods: MEDLINE was searched; the last search was run in March 2025. Effect estimates (RR)",abs,fixed=TRUE))
labels<-c("Background:","Methods:","Results:","Conclusions:","Registration:")
pos<-vapply(labels,function(z)regexpr(z,abs,fixed=TRUE)[1L],integer(1))
stopifnot(all(pos>0L),!is.unsorted(pos,strictly=TRUE))
# Without a canonical PRISMA audit the earlier included-count sentence is kept.
old<-web_c2_9cd_abstract(web_c2_9b_abstract(x,"",""),list(prisma_status="CANONICAL_R35_PASS",studies_included=5L),x)
stopifnot(grepl("Results: 5 studies were included (Figure 1). Of these,",old,fixed=TRUE))

# --- Body Methods: search and eligibility from records.
m<-web_c2_9b_methods(x,narrative=FALSE,search_record=rec)
no_advice(m)
stopifnot(grepl("Eligible studies enrolled adults undergoing elective surgery and compared drug A with placebo or usual care.",m,fixed=TRUE))
stopifnot(grepl("Trial Register was specified in the protocol but not searched.",m,fixed=TRUE))

# --- Results paragraph and narrative wording; earlier archives stay reproducible.
res<-web_c2_9cd_results("### Base",list(prisma_status="CANONICAL_R35_PASS",studies_included=5L,prisma_counts=counts))
stopifnot(grepl(long,res,fixed=TRUE))
legacy<-web_c2_9cd_results("### Base",list(prisma_status="CANONICAL_R35_PASS",studies_included=5L))
stopifnot(grepl("The selection flow was verified against the same-review canonical records (Figure 1). 5 studies were included.",legacy,fixed=TRUE))
n<-list(source=list(route="NARRATIVE",narrative=list(rows=list(),unresolved_rob=FALSE)),evidence_version="e")
now<-web_c2_9b_results(n);before<-web_c2_9b_results(n,legacy=TRUE)
no_advice(now)
stopifnot(grepl("The author must verify",before,fixed=TRUE),
  grepl("Risk-of-bias assessment was recorded as complete for the included studies.",now,fixed=TRUE),
  !grepl("AUTHOR REQUIRED",now,fixed=TRUE))
cat("manuscript_generator_text: PASS\n")
