# R/34 Table 2 for multi-arm studies: the per-arm helper reads every extracted
# arm in order with its baseline values. R/34 is a script, so only its
# top-level function definitions are evaluated here.
env<-new.env()
for(e in parse("R/34_generate_manuscript_tables.R",keep.source=FALSE))
  if(is.call(e) && identical(as.character(e[[1]]),"<-") && is.call(e[[3]]) &&
     identical(as.character(e[[3]][[1]]),"function"))eval(e,env)
study_arms<-get("study_arms",env)
rows<-data.frame(group_index=c("2","1","3",NA),group_name=c("Imipramine","Hypericum","Placebo",NA),
  group_role=c("Comparator","Intervention","Comparator",NA),sample_size=c("110","106","47",NA),
  age_mean=c("48","47","43",NA),age_sd=c("12","12","12",NA),female_n=c("79","80","38",NA),
  study_design=c(NA,NA,NA,"RCT"),.source_rank=1:4,stringsAsFactors=FALSE)
arms<-study_arms(rows)
stopifnot(length(arms)==3L,
  identical(vapply(arms,`[[`,character(1),"arm"),c("Hypericum","Imipramine","Placebo")),
  identical(arms[[3]]$n,"47"),identical(arms[[1]]$age,"47 ± 12"),identical(arms[[2]]$female,"79/110 (71.8%)"))
# Arms named only by index, and studies without arm records.
unnamed<-data.frame(group_index=c("1","2"),sample_size=c("10","12"),stringsAsFactors=FALSE)
stopifnot(identical(vapply(study_arms(unnamed),`[[`,character(1),"arm"),c("Arm 1","Arm 2")),
  !length(study_arms(data.frame(study_design="RCT"))),!length(study_arms(NULL)))
src<-paste(readLines("R/34_generate_manuscript_tables.R",warn=FALSE),collapse="\n")
stopifnot(grepl("any(table2_arm_counts > 2L)",src,fixed=TRUE),
  grepl('table2_required_cols <- c("Study", "Arm", "N")',src,fixed=TRUE),
  grepl('setdiff(names(resolved), ".arms")',src,fixed=TRUE))
cat("PASS: Table 2 lists every arm of a multi-arm study\n")

# Tables 1-3 say when their characteristics are unverified AI extractions.
source("web/load.R")
ev<-function(...)list(source=list(evidence=list(tables=list(AI_study_characteristics=list(...)))))
row<-function(v)list(screening_id="S1",.verification=v)
stopifnot(grepl("have not been individually verified",web_c2_9cd_unverified_note(ev(row("UNVERIFIED"),row("unverified")))),
  grepl("^Some of these",web_c2_9cd_unverified_note(ev(row("UNVERIFIED"),row("VERIFIED")))),
  identical(web_c2_9cd_unverified_note(ev(row("VERIFIED"))),""),
  identical(web_c2_9cd_unverified_note(list(source=list(evidence=list(tables=list())))),""))
src<-paste(readLines("web/R/manuscript.R",warn=FALSE),collapse="\n")
stopifnot(grepl("note<-web_c2_9cd_unverified_note(x)",src,fixed=TRUE))
# One group per study (prevalence, mean, incidence rate): Table 2 shows that
# group's N and baseline values, not all-NR intervention/comparator columns.
src<-paste(readLines("R/34_generate_manuscript_tables.R",warn=FALSE),collapse="\n")
stopifnot(grepl("all(table2_arm_counts <= 1L) && any(table2_arm_counts == 1L)",src,fixed=TRUE),
  grepl('table2_required_cols <- c("Study", "N")',src,fixed=TRUE))
one<-study_arms(data.frame(group_index="1",group_name="Single cohort",group_role="Single cohort",sample_size="492",
  male_n="228",female_n="264",stringsAsFactors=FALSE))
stopifnot(length(one)==1L,identical(one[[1]]$n,"492"),grepl("^264/492",one[[1]]$female))
cat("PASS: Tables 1-3 carry a note for unverified AI-extracted characteristics\n")

# Only the analysed groups (pilot: Table 2 listed thalassaemia groups of a study
# whose healthy-control correlation alone was analysed).
cor_rows<-data.frame(screening_id="S2",group_index=c("1","2","3"),group_name=c("Healthy control","Thalassemia major","Trait"),
  sample_size=c("34","71","30"),stringsAsFactors=FALSE)
kept<-study_arms(cor_rows,keep_groups="1")
stopifnot(length(kept)==1L,identical(kept[[1]]$arm,"Healthy control"),identical(kept[[1]]$n,"34"),
  length(study_arms(cor_rows,keep_groups=c("1","3")))==2L,
  length(study_arms(cor_rows,keep_groups="9"))==3L,     # an unknown group number keeps all groups
  length(study_arms(cor_rows))==3L)
src<-paste(readLines("R/34_generate_manuscript_tables.R",warn=FALSE),collapse="\n")
stopifnot(grepl('"config", "generated", "table2_analysed_groups.csv"',src,fixed=TRUE),
  grepl("study_arms(study_rows, analysed_groups_for(study_rows))",src,fixed=TRUE),
  grepl("`Group` = if (any(table2_filtered)) col(\"arm\") else NULL",src,fixed=TRUE))
# The web step lists a study's groups only when every analysed row names one,
# from the row itself or from its source AI row; otherwise nothing is listed.
x<-list(source=list(analyses=list(a=list(plan=list(row_ids=list("WEB_HM_1","S1_OUT_002","S3_OUT_001")))),
  evidence=list(tables=list(
    Target_Outcome_Verification=list(
      list(outcome_row_id="WEB_HM_1",screening_id="S2",.source_ai_row_id="ai-7"),
      list(outcome_row_id="S1_OUT_002",screening_id="S1",source_group_index="1;2"),
      list(outcome_row_id="S3_OUT_001",screening_id="S3",source_group_index="")),
    AI_outcome_data=list(list(.row_id="ai-7",screening_id="S2",outcome_row_id="S2_OUT_001",source_group_index="1"),
      list(.row_id="ai-9",screening_id="S3",outcome_row_id="S3_OUT_001",source_group_index="whole sample"))))))
g<-web_c2_9cd_analysed_groups(x)
stopifnot(identical(g$screening_id,c("S2","S1","S1")),identical(g$group_index,c("1","1","2")))
x$source$analyses$b<-list(plan=list(row_ids=list("MISSING")))
stopifnot(!nrow(web_c2_9cd_analysed_groups(x)))
src<-paste(readLines("web/R/manuscript.R",warn=FALSE),collapse="\n")
stopifnot(grepl("config/generated/table2_analysed_groups.csv",src,fixed=TRUE),
  grepl("Only the study groups whose results were analysed are shown.",src,fixed=TRUE))
# AI extraction asks for the group of each outcome row.
schema<-yaml::read_yaml("config/data_extraction_schema.yml")
r25<-paste(readLines("R/25_run_multimodal_data_extraction.R",warn=FALSE),collapse="\n")
stopifnot("source_group_index" %in% unlist(schema$outcome_data$fields),
  grepl("7f. source_group_index names the participants",r25,fixed=TRUE),
  grepl("It does not replace the ",r25,fixed=TRUE),
  grepl('prompt_version <- "multimodal_data_extraction_v4"',r25,fixed=TRUE))
cat("PASS: Table 2 keeps only the analysed groups when every analysed row names its group\n")
