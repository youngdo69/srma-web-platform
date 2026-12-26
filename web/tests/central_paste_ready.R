# CENTRAL plan (PLAN_VERSION 2): opens with a paste-ready Search Manager
# strategy in standard Cochrane syntax, keeps the step-by-step UI actions as
# an alternative with the same line numbers, and the validator rejects a
# broken strategy or typed syntax in the step-by-step part.
ok<-function(cond,msg){if(!isTRUE(cond))stop("FAIL: ",msg);cat("PASS:",msg,"\n")}
load_functions<-function(path,env){
  for(e in parse(path,keep.source=FALSE))
    if(is.call(e)&&identical(e[[1]],as.name("<-"))&&is.call(e[[3]])&&identical(e[[3]][[1]],as.name("function")))
      eval(e,env)
}
env<-new.env()
assign("%||%",function(a,b) if(is.null(a)) b else a,envir=env)
load_functions("R/11_generate_search_strategies.R",env)
load_functions("R/12_validate_search_strategies.R",env)
concepts<-list(
  list(concept_id="condition",label="Condition",pubmed_mesh=list("Aortic Aneurysm, Abdominal","Aortic Aneurysm/surgery"),
       free_text_terms=list("thoracoabdominal aortic aneurysm","TAAA")),
  list(concept_id="procedure",label="Procedure",pubmed_mesh=list(),
       free_text_terms=list("fenestrated endovascular aortic repair","F/BEVAR","FB-EVAR")))
plan<-env$build_central_guided_plan(concepts)
pr<-env$split_central_paste_ready(plan)
ok(pr$present,"plan opens with a paste-ready strategy")
ok(identical(pr$lines,c(
  '#1 [mh "Aortic Aneurysm, Abdominal"]',
  '#2 ("thoracoabdominal aortic aneurysm" OR TAAA):ti,ab,kw',
  '#3 #1 OR #2',
  '#4 ("fenestrated endovascular aortic repair" OR "F BEVAR" OR FB-EVAR):ti,ab,kw',
  '#5 #3 AND #4')),"standard Cochrane lines; qualified MeSH omitted; slash removed")
ok(regexpr("PASTE-READY",plan)<regexpr("STEP-BY-STEP ALTERNATIVE",plan),"strategy comes before the step-by-step alternative")
ok(grepl("SEARCH_MANAGER_LINE: #5",pr$rest,fixed=TRUE)&&grepl("COMBINE: #3 AND #4",pr$rest,fixed=TRUE),"step-by-step plan uses the same numbers")
ok(!grepl("/",plan,fixed=TRUE),"no slash anywhere in the plan")
passed<-function(text){r<-env$validate_central(text);bad<-Filter(function(x)!isTRUE(x$passed),r);if(length(bad))print(lapply(bad,`[[`,"message"));all(vapply(r,function(x)isTRUE(x$passed),logical(1)))}
ok(passed(plan),"generated plan passes the CENTRAL validator")
r<-env$validate_central(sub("#3 #1 OR #2\n","",plan,fixed=TRUE))
ok(!isTRUE(r$paste_ready_strategy$passed),"a missing strategy line is rejected")
r<-env$validate_central(sub("#3 #1 OR #2","#3 #1 OR #4",plan,fixed=TRUE))
ok(!isTRUE(r$paste_ready_strategy$passed),"a combination of a later line is rejected")
r<-env$validate_central(sub("SEARCH_TEXT: (","SEARCH_TEXT: [mh \"X\"] (",plan,fixed=TRUE))
ok(!isTRUE(r$no_direct_mesh_syntax$passed),"typed [mh] in the step-by-step part is still rejected")
r<-env$validate_central(sub("END_PASTE_READY_STRATEGY\n","",sub("PASTE-READY SEARCH MANAGER STRATEGY\n","",plan,fixed=TRUE),fixed=TRUE))
ok(!isTRUE(r$paste_ready_strategy$passed),"a version 2 plan without the strategy is rejected")
v1<-sub("PLAN_VERSION: 2","PLAN_VERSION: 1",sub("(?s)PASTE-READY SEARCH MANAGER STRATEGY.*?END_PASTE_READY_STRATEGY\n","",plan,perl=TRUE))
ok(passed(v1),"an earlier version 1 plan still validates")
load_functions("R/TASK018_database_input_gate_hardening.R",env)
ok(grepl('#1 [mh ^"Aortic Aneurysm, Abdominal"]',env$task018_refine_central_term_only(plan),fixed=TRUE),"the unexploded CENTRAL candidate applies to the paste-ready MeSH lines")
cat("central_paste_ready: PASS\n")
