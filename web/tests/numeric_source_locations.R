# Analysis summaries record file locations next to results. A job folder name
# such as 56261428e683976403 must not be read as a number (it overflowed and
# stopped every manuscript draft); result values must still be kept.
# The renv library of the running R version only (an R 4.6 library cannot load in R 4.3).
lib<-file.path(getwd(),"renv/library/windows",paste0("R-",R.version$major,".",sub("[.].*$","",R.version$minor)),"x86_64-w64-mingw32")
if(dir.exists(lib)).libPaths(c(lib,.libPaths()))
web_assert<-function(ok,msg,code=NULL){if(!isTRUE(all(ok)))stop(code,": ",msg)}
source("web/adapter/evidence.R")
`%||b2%`<-function(x,y)if(is.null(x)||!length(x)||is.na(x[1]))y else x
ex<-parse("web/R/manuscript.R",keep.source=FALSE)
for(e in ex) if(is.call(e)&&identical(as.character(e[[1]]),"<-")&&
  grepl("^web_c2_(defs|9b_one|9b_verified_rows|9b_dta_analyses|9b_is_dta|9b_measure|9f_)",as.character(e[[2]])))eval(e,globalenv())
n<-web_c2_defs(getwd(),40)
summary<-list(analysis_group="primary | Postoperative period (up to 7 days)",studies=3,
  pooled_effect=0.6726,lower_ci=0.2534,upper_ci=1.785,i2=84.78,
  dataset_file="C:\\data\\jobs\\fb95e33b\\56261428e683976403fc2637\\project\\data.csv",
  forest_plot="C:/data/jobs/fb95e33b/56261428e683976403fc2637/forest.png",
  summary_path="results/meta_analysis/56261428e683976403/summary.csv")
v<-web_c2_9f_summary_values(summary)
stopifnot(length(v)==6L,!any(grepl("56261428e683976403",v,fixed=TRUE)),"0.6726"%in%v)
x<-list(source=list(route="QUANTITATIVE",analyses=list(list(result=list(summary=summary))),
  references=list(records=list())))
facts<-web_c2_9f_approved_numeric_sources(x,n)
stopifnot(length(facts)>=6L)
ok<-web_c2_9f_numeric_source_gate("The pooled risk ratio was 0.6726 (0.2534 to 1.785).","Discussion",x,n)
stopifnot(identical(ok$gate,"SOURCE_BOUND_TOKEN_SEQUENCE_PRECHECK"))
# Unbound values in AI prose still fail closed.
bad<-tryCatch({web_c2_9f_numeric_source_gate("Risk fell by 0.4321.","Discussion",x,n);FALSE},error=function(e)TRUE)
stopifnot(bad)
cat("numeric_source_locations: PASS\n")
