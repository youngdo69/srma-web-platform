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
stopifnot(grepl("note=web_c2_9cd_unverified_note(x))",src,fixed=TRUE))
cat("PASS: Tables 1-3 carry a note for unverified AI-extracted characteristics\n")
