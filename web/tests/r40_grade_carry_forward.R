# R/40 evidence package: a GRADE entry recorded for an analysis that was re-run
# from the same approved plan and re-approved with identical pooled results is
# carried forward to the re-approved analysis; any plan or result difference is not.
source("web/load.R");source("web/qc/runtime.R",encoding="UTF-8")
summ<-function(est)list(pooled_effect=est,lower_ci=0.3,upper_ci=1.21,i2=0,k=4)
an<-function(group,role="Primary",est=0.6)list(plan=list(group=group,role=role,outcome=group),result=list(summary=summ(est)))
x<-list(source=list(analyses=list(new1=an("AKI (RCTs)"),new2=an("AF (RCTs)","Secondary"))))
old<-list(old1=an("AKI (RCTs)"),old2=an("AF (RCTs)","Secondary",est=0.7),old3=an("AKI (RCTs)"),old4=an("Gone"))
shas<-c(old1="p1",new1="p1",old2="p2",new2="p2",old3="changed",old4="p4")
# Synthetic stores; the rule under test is real.
web_c1_context<-function(con,settings,actor,pid,v,...){a<-old[[v]];if(is.null(a))stop("no analysis");list(packet=a)}
web_query<-function(con,sql,...){v<-list(...)$v;data.frame(plan_sha256=if(v %in% names(shas))shas[[v]] else character(),stringsAsFactors=FALSE)}
f<-function(id)web_dossier_grade_analysis(NULL,NULL,"a","p",x,id)
stopifnot(identical(f("new1")$plan$group,"AKI (RCTs)"),identical(f("old1")$plan$group,"AKI (RCTs)"))
cat("PASS: same plan and identical results carry GRADE forward to the re-approved analysis\n")
stopifnot(is.null(f("old2")),is.null(f("old3")),is.null(f("old4")),is.null(f("missing")))
cat("PASS: changed results, a changed plan, no matching analysis or an unknown version are not carried forward\n")
