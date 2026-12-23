source("web/load.R")
source("web/qc/runtime.R",encoding="UTF-8")

local({
  root<-tempfile("r40-phase-b-")
  dir.create(root)
  on.exit(unlink(root,recursive=TRUE),add=TRUE)
  settings<-list(engine_root=web_root,data_root=root)
  hash<-web_c2_hash(list("fixture"))
  inputs<-setNames(lapply(c("protocol","study_selection","outcome_harmonization","human_confirmation","r38","r39"),
    function(k)web_r40_item("PASS",paste("Verified",k),list(version=k,sha256=hash))),
    c("protocol","study_selection","outcome_harmonization","human_confirmation","r38","r39"))
  inputs$analyses<-web_r40_item("NOT_APPLICABLE","Approved narrative plan specifies no pooling.")
  inputs$qc_policy<-web_r40_item("PASS","Pinned policy",list(sha256=hash,r40_script_sha256=web_r40_script_sha(web_root)))
  contract<-list(ready=TRUE,sha256=hash,binding=list(inputs=inputs),
    execution=list(ready=TRUE,sha256=hash,scope=list(project_id="project",manuscript_version_id="manuscript")))
  adaptive<-list(profiles=list("CORE","NARRATIVE_SWIM"),r40_required=TRUE)
  link<-list(stage="VERIFIED_SOURCE",approval="APPROVED",version="artifacts")
  links<-list(prisma=link,references=link,rob=link)
  build<-function(c=contract,a=adaptive,l=links,meta=list())web_r40_validation_plan(settings,c,a,l,meta)
  plan<-build()
  pooling<-startsWith(names(plan$rules),"PAIRWISE_")
  stopifnot(plan$ready,all(vapply(plan$rules[pooling],function(a)a$applicability=="NOT_APPLICABLE",logical(1))),
    all(vapply(plan$rules[c("INPUT_R38","INPUT_R39")],function(a)a$applicability=="REQUIRED",logical(1))),
    identical(plan$rules$INPUT_STUDY_SELECTION$source$version,"study_selection"))
  mixed<-build(a=list(profiles=list("CORE","NARRATIVE_SWIM","PAIRWISE_META")))
  stopifnot(mixed$rules$MIXED_CONSISTENCY$result=="NOT_ASSESSED",
    mixed$rules$PAIRWISE_STUDY_COUNTS$applicability=="REQUIRED",
    !build(a=list(profiles=list("CORE","NMA")))$ready)

  file<-file.path(root,"audit.csv")
  writeLines(c("check,status","fixture,PASS"),file)
  sha<-web_sha(file)
  sources<-list(artifacts=list(list(id="audit",version="manuscript",checksum=sha)),
    read_artifact=function(a)file)
  verify<-function(a)web_r40_verify_check(sources,"manuscript",a)
  need<-Filter(function(a)a$applicability=="REQUIRED" && a$result=="NOT_ASSESSED",plan$rules)
  receipt<-list(status="PASS",id="receipt",version="manuscript",sha256=hash,docx_sha256=hash,
    input_contract_sha256=contract$sha256,validation_fingerprint=plan$fingerprint,
    validation_ruleset=web_r40_full_ruleset(),validation_checks=lapply(need,function(a)
      list(result="PASS",source_ref=a$id,artifact_id="audit",sha256=sha)))
  reuse<-function(p=plan,z=receipt)web_r40_reuse_matrix(p,list(z),verify)
  valid<-reuse()
  stopifnot(is.list(valid),valid$rules$NUMERIC_CLAIMS$execution=="REUSED",
    valid$rules$NUMERIC_CLAIMS$source$source_version=="manuscript")
  blocked<-contract
  blocked$ready<-FALSE
  blocked$binding$inputs$r38<-web_r40_item("NOT_ASSESSED","Hash mismatch")
  publication<-list(blockers=list("ROB_APPROVAL_PENDING"),adaptive=adaptive)
  missing<-web_r40_apply_input_contract(publication,blocked,build(blocked))
  pending<-web_r40_apply_input_contract(publication,contract,plan)
  complete<-web_r40_apply_input_contract(publication,contract,plan,valid)
  stopifnot(!missing$r40_integration$R40_VALIDATION_COMPLETE,!pending$r40_integration$R40_VALIDATION_COMPLETE,
    "R40_SOURCE_BINDING_PENDING" %in% missing$blockers,"R40_RECEIPT_BINDING_PENDING" %in% pending$blockers,
    complete$r40_integration$R40_VALIDATION_COMPLETE,identical(complete$blockers,list("ROB_APPROVAL_PENDING")),
    !is.null(complete$r40[[1L]]$docx_sha256),is.null(reuse(build(meta=list(selection_conflict=TRUE)))))
  expect_failure<-function(expr)inherits(tryCatch(force(expr),error=identity),"srma_web_error")
  stopifnot(expect_failure(web_c3_require_submission(pending)))
  changed<-contract
  changed$sha256<-web_c2_hash(list("new sources"))
  stale_rules<-plan
  stale_rules$binding$ruleset<-"later-rules"
  incomplete<-receipt
  incomplete$validation_checks$CROSS_SECTION_SEMANTICS<-NULL
  unassessed<-receipt
  unassessed$validation_checks$CROSS_SECTION_SEMANTICS$result<-"NOT_ASSESSED"
  stopifnot(is.null(reuse(build(changed))),is.null(reuse(stale_rules)),is.null(reuse(z=incomplete)),
    is.null(reuse(z=unassessed)),is.null(reuse(build(l=list(prisma=link,references=list(approval="UNREVIEWED"))))))
  sources$artifacts[[1]]$version<-"other-version"
  stopifnot(is.null(reuse()))
  sources$artifacts[[1]]$version<-"manuscript"
  writeLines("tampered",file)
  stopifnot(is.null(reuse()))

  r27paths<-paste0("results/meta_analysis/analysis_group/",c("meta_analysis_summary.csv","study_effects_used.csv"))
  result<-list(output_hashes=setNames(list(hash,sha),r27paths))
  archived<-list(artifacts=list(list(relative_path=r27paths[[1L]],artifact_id="summary",checksum=hash),
    list(relative_path=r27paths[[2L]],artifact_id="study-effects",checksum=sha)))
  stopifnot(identical(names(web_r40_r27_files(result,archived)),r27paths))
  archived$artifacts[[2L]]$checksum<-hash
  stopifnot(is.null(web_r40_r27_files(result,archived)))

  con<-DBI::dbConnect(RSQLite::SQLite(),":memory:")
  on.exit(DBI::dbDisconnect(con),add=TRUE)
  for(sql in c("CREATE TABLE jobs(id,project_id,version_id,engine_id,operation,state,worker_token,idempotency_key,result_json)",
    "CREATE TABLE projects(id,workspace_id,canonical_id)","CREATE TABLE workspace_members(workspace_id,user_id)",
    "INSERT INTO projects VALUES('project','workspace','canonical')",
    "INSERT INTO workspace_members VALUES('workspace','owner')"))DBI::dbExecute(con,sql)
  settings$r40_worker_connection<-con
  job<-"bound-job"
  work<-file.path(root,"jobs",job,"lease","project")
  dir.create(work,recursive=TRUE)
  web_exec(con,"INSERT INTO jobs VALUES(?j,'project','manuscript','engine',?o,'RUNNING','lease',?k,NULL)",
    j=job,o=web_r40_full_operation(),k=web_r40_full_key(plan))
  scope<-new.env(parent=environment(web_r40_full_worker_execute))
  for(name in c("srma_run","web_r40_full_worker_execute","web_r40_bound_cli","web_r40_full_start",
    "web_r40_full_job")) {
    f<-get(name,mode="function")
    environment(f)<-scope
    assign(name,f,scope)
  }
  scope$web_c3_collect_inputs<-function(...)list()
  scope$web_r40_inspect<-function(...)list(verification="PASS",checks=list(numerics="PASS"))
  # The Word structure check runs first; this test covers the missing canonical runtime, so the Word archive passes.
  scope$web_r40_check_word<-function(...)web_r40_rule("DOCUMENT_STRUCTURE","Synthetic Word archive","PASS","EXECUTED",list())
  scope$web_science_settings<-function(...)stop("No canonical runtime configured")
  scope$web_engine_call<-function(...)stop("Wrong engine adapter")
  scope$web_r40_full_preflight<-function(...)list(packet=list(),publication=pending)
  stopifnot(expect_failure(scope$srma_run(settings,"other",web_r40_full_operation(),list(),job,work,"engine",root,"manuscript")),
    expect_failure(scope$srma_run(settings,"canonical",web_r40_full_operation(),list(),job,root,"engine",root,"manuscript")))
  run<-function()scope$srma_run(settings,"canonical",web_r40_full_operation(),list(),job,work,"engine",root,"manuscript")
  out<-run()
  path<-out$artifacts[[1L]]$path
  first<-web_sha(path)
  # Technical completion and deterministic subset PASS do not confer approval.
  registered<-out
  registered$artifacts<-list(list(logical_name=web_r40_full_artifact(),checksum=first,artifact_id="worker-receipt"))
  registered$provenance$project_version_id<-"manuscript"
  web_exec(con,"UPDATE jobs SET state='USER_ACTION_REQUIRED',result_json=?r WHERE id=?j",r=as.character(web_json(registered)),j=job)
  scope$web_c3_artifact<-function(...)list(row=list(version_id="manuscript"),path=path)
  worker<-scope$web_r40_full_job(con,settings,"owner","project","manuscript",plan)
  stopifnot(out$status=="USER_ACTION_REQUIRED",worker$execution=="USER_ACTION_REQUIRED",!length(worker$inspection$native$calls),
    worker$inspection$deterministic_subset$verification=="PASS",worker$inspection$approval=="UNREVIEWED",
    worker$inspection$validation=="NOT_ASSESSED",
    worker$inspection$native$state=="CANONICAL_SCIENTIFIC_RUNTIME_REQUIRED",
    web_r40_inspection_rules(worker$inspection)[[1L]]$execution=="EXECUTED",
    web_r40_inspection_rules(worker$inspection)[[1L]]$applicability=="OPTIONAL")
  # Simulate a retry of the same scoped job; it remains a zero-call inspection.
  unlink(path)
  web_exec(con,"UPDATE jobs SET state='RUNNING' WHERE id=?j",j=job)
  stopifnot(run()$status=="USER_ACTION_REQUIRED",identical(web_sha(path),first))
  scope$web_r40_full_preflight<-function(...)list(publication=complete)
  scope$web_submit<-function(...)stop("Do not dispatch a job when full approval can be reused")
  scope$web_r40_status<-function(...)"REUSED"
  stopifnot(scope$web_r40_full_start(con,settings,"owner","project","manuscript")=="REUSED")
  cat("Phase B PASS: applicability, exact approval reuse and invalidation, submission block, scoped Worker and zero-call retry\n")

  scientific_r<-Sys.getenv("SRMA_R40_TEST_RSCRIPT","")
  scientific_library<-Sys.getenv("SRMA_R40_TEST_LIBRARY","")
  if(nzchar(scientific_r) && nzchar(scientific_library)) {
    cli<-file.path(root,"canonical-fixture")
    dir.create(cli)
    write_source<-function(path,lines) {
      path<-file.path(cli,path)
      dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
      writeLines(lines,path,useBytes=TRUE)
    }
    paths<-web_r40_cli_paths(web_root)
    write_source("config/project_config.yml",c("project:","  id: synthetic-fixture",
      "analysis:","  manuscript:","    reverify_pubmed_references: true"))
    write_source(paths[["r38_state"]],c("manuscript_production:","  status: FINAL_EVIDENCE_READY"))
    write_source(paths[["r38_results"]],c("## Results","- A total of 27 participants contributed data."))
    write_source(paths[["r38_registry"]],c("metric,status","fixture,PASS"))
    write_source(paths[["r38_artifact_registry"]],paste(c("artifact_id","artifact_type","title","manuscript_role",
      "manuscript_priority","coverage_required","coverage_token","source_relative_path"),collapse=","))
    write_source(paths[["r39_state"]],c("manuscript_drafting:","  drafting_status: DRAFT_COMPLETE_READY_FOR_R40_VALIDATION"))
    manuscript<-c("## Abstract","The review used narrative synthesis.","## Results",
      "A total of 27 participants contributed data.","## Discussion","The evidence was summarized narratively.",
      "## References","1. Synthetic fixture.")
    write_source(paths[["manuscript"]],manuscript)
    write_source(paths[["token_manuscript"]],manuscript)
    write_source(paths[["citation_map"]],c("pmid,citation_number","10000000,1"))
    write_source(paths[["citation_audit"]],c("check,status","fixture,PASS"))
    write_source(paths[["literature_selected"]],c("pmid,title,doi","10000000,Synthetic fixture,"))
    old_libs<-Sys.getenv("R_LIBS",unset=NA_character_)
    on.exit(if(is.na(old_libs))Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS=old_libs),add=TRUE)
    Sys.setenv(R_LIBS=scientific_library)
    output<-file.path(cli,"preflight.json")
    script<-list.files(file.path(web_root,"R"),pattern="^40_",full.names=TRUE)
    launched<-system2(scientific_r,shQuote(c("--vanilla",file.path(web_root,"web/adapter/r40_bound_preflight.R"),
      script,cli,output,web_r40_script_sha(web_root))),stdout=TRUE,stderr=TRUE,timeout=60)
    if(!file.exists(output))stop(paste(launched,collapse="\n"),call.=FALSE)
    state<-jsonlite::read_json(output,simplifyVector=FALSE)
    stopifnot(state$ai_calls==0L,state$state=="NUMERIC_MAPPING_NEEDS_AUTHORIZATION",
      file.exists(file.path(cli,"results/manuscript/production/qc/canonical_numeric_fact_registry.csv")),
      !file.exists(file.path(cli,"results/manuscript/production/qc/manuscript_qc_state.yml")))
    cat("Pinned R/40 fixture PASS: native fact registry built; blocked at first semantic request without any provider call\n")
  }
})
