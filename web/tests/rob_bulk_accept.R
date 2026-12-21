# Risk of bias: one reviewed Human action accepts the saved AI judgements that
# are still pending. Human-entered rows are never changed; unclear or invalid
# AI proposals, and the overall judgement of a study whose domain a Human
# changed, stay for manual entry.
source("web/load.R");source("web/ui/app.R");source("web/tests/fixture.R")
reject<-function(expr){e<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(e,"error"));invisible(e)}
s<-web_settings(data_root=tempfile("rob-bulk-"));con<-web_db(s);web_migrate(con,s);web_local_identity(con)
actor<-"local-researcher";f<-web_fixture(tempfile("rob-bulk-source-"),"rob-bulk-synthetic")
v<-web_import_project(con,s,actor,"local-workspace",f)
# Only a synthetic RoB packet is supplied; persistence and the Human action stay real.
seed<-function(x){
 r<-tempfile("seed-",s$data_root);dir.create(r);web_copy_version(con,s,actor,v$project_id,v$version_id,r)
 web_b2_write(r,x);out<-web_b2_save_snapshot(con,s,actor,v$project_id,v$version_id,r,x$stage);unlink(r,recursive=TRUE);out}
rob2<-"RoB 2 (2019)";robins<-"ROBINS-I"
ai<-function(sid,tool,d,j,o,q="1")list(.row_id=web_id(),screening_id=sid,rob_tool=tool,domain_id=d,question_id=q,
  provisional_domain_judgement=j,domain_rationale=paste("AI reason",sid,d),
  agent_overall_provisional_judgement=o,agent_overall_rationale=paste("AI overall",sid),.source="AI RECOMMENDATION")
dom<-function(sid,tool,d,...)utils::modifyList(list(.row_id=web_id(),screening_id=sid,rob_tool=tool,domain_id=d,
  domain=paste("Domain",d),author_domain_judgement="",author_domain_rationale="",author_override=""),list(...))
ovr<-function(sid,tool)list(.row_id=web_id(),screening_id=sid,rob_tool=tool,target_result="Response",
  author_final_overall_judgement="",author_final_overall_rationale="",author_reviewer="",author_reviewed_at="")
packet<-list(stage="ROB",history=list(),tables=list(
 Author_Final_Review=list(list(.row_id=web_id(),screening_id="A",study_id="Alpha 2001")),
 AI_Risk_of_Bias=list(
  ai("A",rob2,"D1","Low","High"),ai("A",rob2,"D2","High","High"),
  ai("B",rob2,"D1","Low","Low"),ai("B",rob2,"D2","Some concerns","Low"),
  ai("C",rob2,"D1","Low","Low","1"),ai("C",rob2,"D1","High","Low","2"),   # ambiguous domain proposal
  ai("D",robins,"D1","Some concerns","Some concerns")),                   # not ROBINS-I vocabulary
 Domain_Review=list(dom("A",rob2,"D1"),dom("A",rob2,"D2"),dom("B",rob2,"D1"),
  dom("B",rob2,"D2",author_domain_judgement="Low",author_domain_rationale="Human disagrees with the AI",
    author_override="Yes",.actor="local-researcher"),
  dom("C",rob2,"D1"),dom("D",robins,"D1")),
 Overall_Review=list(ovr("A",rob2),ovr("B",rob2),ovr("C",rob2),ovr("D",robins))))
v<-seed(packet)
ctx<-function()web_b2_context(con,s,actor,v$project_id,v$version_id)$packet
cand<-web_b2_rob_bulk_candidates(ctx())
pick<-function(l)vapply(l,function(z)paste0(z$screening_id,":",z$domain_id %||b2% "overall","=",z$judgement),character(1))
stopifnot(identical(pick(cand$domains),c("A:D1=Low","A:D2=High","B:D1=Low")),
  identical(pick(cand$overall),"A:overall=High"),cand$left_for_manual==5L,
  identical(cand$domains[[1]]$study,"Alpha 2001"),identical(cand$domains[[3]]$study,"B"))
cat("PASS: only pending, unambiguous, valid AI judgements are offered; a Human domain change holds back that study's overall\n")
bulk<-function(confirm)web_b2_edit(con,s,actor,v$project_id,v$version_id,"__ROB_ACCEPT_AI__","__ALL_PENDING__",list(confirm=confirm))
reject(bulk(""))
v<-bulk("yes");x<-ctx();d<-x$tables$Domain_Review;o<-x$tables$Overall_Review
stopifnot(identical(vapply(d,function(a)a$author_domain_judgement,character(1)),c("Low","High","Low","Low","","")),
  all(vapply(d[1:3],function(a)identical(a$.actor,actor)&&isTRUE(a$.ai_proposal_accepted)&&identical(a$author_override,"No")&&
    startsWith(a$author_domain_rationale,"Agree with the AI proposal after reading the report: AI reason"),logical(1))),
  identical(d[[4]]$author_domain_rationale,"Human disagrees with the AI"),identical(d[[4]]$author_override,"Yes"),
  is.null(d[[4]]$.ai_proposal_accepted),is.null(d[[5]]$.actor),is.null(d[[6]]$.actor),
  identical(o[[1]]$author_final_overall_judgement,"High"),identical(o[[1]]$author_reviewer,actor),
  grepl("AI overall A",o[[1]]$author_final_overall_rationale),
  all(vapply(o[2:4],function(a)is.null(a$.actor)&&identical(a$author_final_overall_judgement,""),logical(1))),
  identical(tail(x$history,1)[[1]]$event,"HUMAN_BULK_ACCEPT_AI_ROB"),x$stage=="ROB")
cat("PASS: accepted judgements are recorded as Human decisions with the AI reason; Human rows are unchanged\n")
reject(bulk("yes"))                                      # nothing left to accept
p2<-packet;p2$stage<-"EXTRACTION";v<-seed(p2);reject(bulk("yes"))
cat("PASS: refused without confirmation, with nothing left, and outside risk-of-bias review\n")
# The visible page: the table, the confirmation and the one-step save.
v<-seed(packet)
Sys.setenv(SRMA_WEB_TEST_IDP="1")
web_exec(con,"INSERT INTO external_identities VALUES('local-test',?u,?u)",u=actor)
p<-web_test_provider(actor);token<-web_sign_in(con,p$provider,p$credential);csrf<-web_secret();upload_root<-tempfile("up-")
shiny::testServer(function(input,output,session){
 notice<-shiny::reactiveVal("");refresh<-shiny::reactiveVal(0L)
 safe<-function(expr)tryCatch(expr,error=function(e){notice(conditionMessage(e));NULL})
 request<-function(action,args=list())web_request(con,token,action,args,csrf,csrf,s,upload_root)
 web_b2_server(input,output,session,request,safe,notice,refresh);output$notice<-shiny::renderText(notice())
},{
 session$setInputs(project=v$project_id,version=v$version_id);session$flushReact()
 session$setInputs(evidence_refresh=1);session$flushReact()
 h<-output$evidence_rob_bulk_ui$html
 stopifnot(grepl("Accept 4 judgements",h),grepl("Alpha 2001",h),grepl("5 other judgements",h),grepl("AI reason A D2",h))
 session$setInputs(evidence_rob_bulk_save=1);session$flushReact()
 stopifnot(grepl("Confirm that you read",output$notice))
 session$setInputs(evidence_rob_bulk_confirm=TRUE,evidence_rob_bulk_save=2);session$flushReact()
 latest<-web_query(con,"SELECT id FROM project_versions WHERE project_id=?p ORDER BY version DESC LIMIT 1",p=v$project_id)$id
 x<-web_b2_context(con,s,actor,v$project_id,latest)$packet
 stopifnot(sum(vapply(c(x$tables$Domain_Review,x$tables$Overall_Review),function(a)isTRUE(a$.ai_proposal_accepted),logical(1)))==4L)
})
# Tools with ten or more domains (Hoy prevalence: D1-D10) list them in reading order.
stopifnot(identical(web_b2_domain_order(c("D1","D10","D2","D3","D9")),c("D1","D2","D3","D9","D10")),
  identical(web_b2_domain_order(c("D2","Overall","D1")),c("D1","D2","Overall")))
# With nothing left to accept, judgements that need the reviewer's own entry
# are still announced instead of the panel disappearing.
ev_ui<-paste(readLines("web/ui/evidence.R",warn=FALSE),collapse="\n")
stopifnot(grepl("if(!n && cand$left_for_manual>0L)return(",ev_ui,fixed=TRUE),
  grepl(" risk-of-bias judgement still needs",ev_ui,fixed=TRUE))
cat("PASS: the page shows the AI judgement table and saves all of them after one confirmation\n")
