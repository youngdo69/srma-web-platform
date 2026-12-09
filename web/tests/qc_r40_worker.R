source("web/load.R")
source("web/qc/runtime.R",encoding="UTF-8")

local({
  engine<-web_root
  root<-tempfile("r40-worker-")
  dir.create(root)
  on.exit(unlink(root,recursive=TRUE),add=TRUE)
  con<-DBI::dbConnect(RSQLite::SQLite(),":memory:")
  on.exit(DBI::dbDisconnect(con),add=TRUE)
  settings<-list(data_root=root,engine_root=engine,r40_worker_connection=con,mode="development")
  pid<-"project"
  vid<-"approved-manuscript"
  ev<-"evidence"
  job<-"registered-job"
  lease<-"worker-attempt"
  work<-file.path(root,"jobs",job,lease,"project")
  dir.create(work,recursive=TRUE)
  manifest<-list("registered.pdf"=strrep("a",64L))
  digest<-web_c2_hash(list("source"))
  selection<-list(status="HUMAN_CONFIRMED",source_version=ev,source_digest=digest,
    source_manifest_sha256=web_c2_hash(manifest),study_ids=list("study"),count=1L)
  ref<-list(pmid="12345",title="Example intervention study",authors="Baker P",
    year="2020",journal="Example Journal",metadata_verified=TRUE)
  x<-list(stage="APPROVED",evidence_version=ev,sections=list(),spec=list(),
    source=list(route="NARRATIVE",references=list(records=list(ref)),
      narrative=list(finalization_scope="NARRATIVE_ANALYSIS_LOCKED; NOT_CANONICAL_R26",
        source_digest=digest,source_manifest=manifest,human_final_selection=selection,
        rows=list(list(study_id="study",study_label="Baker P, 2020",common_variable="Outcome",
          original_outcome="Repeat procedure",reported_timepoint="12 months",decision="CONFIRMED",
          numeric_summary="Intervention 3/20; comparator 4/18")))))
  x$source_sha256<-web_c2_hash(x$source)
  x$reference_sha256<-web_c2_hash(x$source$references)
  x$production<-list(qc=list(publication_9cd=list(prisma_status="CANONICAL_R35_PASS",included_studies=1L)))
  base<-file.path(work,"config/generated/final_qc_assets")
  dir.create(base,recursive=TRUE)
  word<-file.path(base,"manuscript.docx")
  zip_root<-file.path(root,"docx")
  dir.create(file.path(zip_root,"word/media"),recursive=TRUE)
  writeLines("<w:document><w:body><w:tbl><w:tblGrid></w:tblGrid></w:tbl><w:tbl><w:tblGrid></w:tblGrid></w:tbl></w:body></w:document>",
    file.path(zip_root,"word/document.xml"))
  writeBin(as.raw(c(137,80,78,71)),file.path(zip_root,"word/media/figure.png"))
  zip::zipr(word,c("word/document.xml","word/media/figure.png"),root=zip_root,mode="mirror")
  x$docx<-list(docx_sha256=web_sha(word))
  map<-data.frame(pmid="12345",citation_number=1L,stringsAsFactors=FALSE)
  ref_file<-file.path(base,"verified_reference_expansion.json")
  jsonlite::write_json(list(base_library_sha256=x$reference_sha256,all_records=list(ref)),ref_file,auto_unbox=TRUE)
  result_file<-file.path(base,"result.json")
  archive<-list(job_id="word-job",version_id="word-version",evidence_version=ev,source_sha256=x$source_sha256,
    reference_sha256=x$reference_sha256,content_sha256=web_c2_hash(x$sections),docx_sha256=x$docx$docx_sha256,
    verified_literature_sha256=web_sha(ref_file))
  jsonlite::write_json(archive,result_file,auto_unbox=TRUE)
  map_file<-file.path(base,"citation_map.json")
  jsonlite::write_json(map,map_file)
  renderer<-web_c2_defs(engine,39)
  expected<-web_c2_9cd_results(web_c2_9b_results(x),
    list(prisma_status="CANONICAL_R35_PASS",studies_included=1L))
  md<-file.path(base,"manuscript.md")
  write_manuscript<-function(results)writeLines(c("## Results",
    renderer$replace_tokens_with_numbers(results,map),"## Discussion","Review the outcomes.","## References",
    paste0("1. ",renderer$format_vancouver_reference(ref))),md,useBytes=TRUE)
  write_manuscript(expected)
  outputs<-setNames(lapply(c(md,map_file,ref_file,result_file),function(p)
    list(path=file.path("config/generated/final_qc_assets",basename(p)),sha256=web_sha(p))),
    basename(c(md,map_file,ref_file,result_file)))
  proof<-list(manuscript_version=vid,evidence_version=ev,source_sha256=x$source_sha256,
    reference_sha256=x$reference_sha256,content_sha256=web_c2_hash(x$sections),docx=x$docx,
    outputs=outputs,docx_job=list(id="word-job",version="word-version"),lock_sha256=web_sha("renv.lock"))

  full_legacy<-list(module="R40",project_id=pid,version_id=vid,evidence_version_id=ev,
    docx_sha256=x$docx$docx_sha256,source_sha256=x$source_sha256,status="PASS",
    source_ref="approved record",source_verified=TRUE,approval_state="APPROVED")
  full<-c(full_legacy,list(verification_scope="STANDALONE_R40",lineage_sha256=web_c2_hash(web_r40_binding(x,pid,vid)),
    analysis_versions=list(),deterministic_state="PASS",semantic_state="PASS"))
  stopifnot(web_r40_approved_binding(full,x,pid,vid),web_r40_approved_binding(full_legacy,x,pid,vid),
    !web_r40_approved_binding(full,x,"foreign",vid),!web_r40_approved_binding(full,x,pid,"different"))
  wrong<-full
  wrong$analysis_versions<-list("other-analysis")
  stopifnot(!web_r40_approved_binding(wrong,x,pid,vid))
  wrong<-full
  wrong$semantic_state<-"NOT_ASSESSED"
  stopifnot(!web_r40_approved_binding(wrong,x,pid,vid))
  wrong<-full
  wrong$evidence_version_id<-"other-evidence"
  stopifnot(!web_r40_approved_binding(wrong,x,pid,vid))
  changed<-x
  changed$source$analyses<-list(unrelated=list())
  stopifnot(!web_r40_approved_binding(full_legacy,changed,pid,vid))

  for(sql in c("CREATE TABLE jobs(id,project_id,version_id,engine_id,operation,state,worker_token,idempotency_key,created_at,result_json)",
    "CREATE TABLE projects(id,workspace_id,canonical_id)",
    "CREATE TABLE workspace_members(workspace_id,user_id)",
    "CREATE TABLE artifacts(id,project_id,version_id,job_id,logical_name,status,checksum,approval_state,storage_locator)",
    "INSERT INTO projects VALUES('project','workspace','canonical')",
    "INSERT INTO workspace_members VALUES('workspace','owner')"))
    DBI::dbExecute(con,sql)
  key<-web_r40_job_key(settings,web_r40_binding(x,pid,vid))
  web_exec(con,"INSERT INTO jobs VALUES(?j,?p,?v,'engine',?o,'RUNNING',?t,?k,'now',NULL)",
    j=job,p=pid,v=vid,o=web_r40_operation(),t=lease,k=key)
  scope<-new.env(parent=environment(web_r40_worker_execute))
  scope$web_c2_context<-function(con,settings,actor,project_id,version_id) {
    stopifnot(actor=="owner",project_id==pid,version_id==vid)
    list(packet=x)
  }
  scope$web_c3_source<-function(con,settings,actor,project_id,version_id) {
    web_assert(x$stage=="APPROVED","Requires author approval.")
    scope$web_c2_context(con,settings,actor,project_id,version_id)
  }
  scope$web_b2_context<-function(...)list(packet=list(narrative_source_finalization=list(
    status="FINALIZED",source_digest=digest)))
  scope$web_c3_collect_inputs<-function(con,settings,actor,project_id,version_id,x,root) {
    stopifnot(identical(root,work),actor=="owner",project_id==pid,version_id==vid)
    proof
  }
  scope$web_authorize<-function(con,actor,project_id)stopifnot(actor=="owner",project_id==pid)
  scope$web_engine_call<-function(...)stop("Engine subprocess or provider must not be called.")
  scope$web_scoped_job<-function(con,actor,project_id,version_id,job_id,operation)
    web_query(con,"SELECT * FROM jobs WHERE project_id=?p AND version_id=?v AND id=?j AND operation=?o",
      p=project_id,v=version_id,j=job_id,o=operation)
  for(name in c("srma_run","web_r40_guard","web_r40_worker_execute","web_r40_start","web_r40_status",
                "web_r40_approved","web_c3_artifact")) {
    f<-get(name,mode="function")
    environment(f)<-scope
    assign(name,f,scope)
  }
  x$stage<-"REVIEW_REQUIRED"
  stopifnot(inherits(tryCatch(scope$web_r40_guard(con,settings,"owner",pid,vid),error=identity),"srma_web_error"))
  x$stage<-"APPROVED"
  x$source$route<-"NMA"
  stopifnot(inherits(tryCatch(scope$web_r40_guard(con,settings,"owner",pid,vid),error=identity),"srma_web_error"))
  x$source$route<-"NARRATIVE"
  scope$web_submit<-function(con,settings,actor,project_id,version_id,operation,idempotency_key) {
    stopifnot(project_id==pid,version_id==vid,operation==web_r40_operation(),identical(idempotency_key,key))
    job
  }
  stopifnot(identical(scope$web_r40_start(con,settings,"owner",pid,vid)$job_id,job),
    identical(scope$web_r40_start(con,settings,"owner",pid,vid)$job_id,job))
  status<-scope$web_r40_status(con,settings,"owner",pid,vid)
  stopifnot(identical(status$execution,"RUNNING"),identical(status$deterministic,"NOT_ASSESSED"))
  wrong_work<-file.path(root,"foreign")
  dir.create(wrong_work)
  stopifnot(inherits(tryCatch(scope$srma_run(settings,"canonical",web_r40_operation(),list(),job,
    wrong_work,"engine",root,vid),error=identity),"srma_web_error"))
  worker<-scope$srma_run(settings,"canonical",web_r40_operation(),list(),job,work,"engine",root,vid)
  stopifnot(identical(worker$status,"COMPLETE"),identical(worker$provenance$verification,"PASS"))
  path<-worker$artifacts[[1L]]$path
  stored<-web_store(settings)$put(path,"ab/01")
  web_exec(con,"INSERT INTO artifacts VALUES('worker-result',?p,?v,?j,?n,'AVAILABLE',?h,'UNREVIEWED',?l)",
    p=pid,v=vid,j=job,n=web_r40_artifact_name(),h=stored$checksum,l=stored$locator)
  registered<-list(artifacts=list(list(artifact_id="worker-result",logical_name=web_r40_artifact_name(),checksum=stored$checksum)))
  web_exec(con,"UPDATE jobs SET state='COMPLETE',result_json=?r WHERE id=?j",r=as.character(web_json(registered)),j=job)
  status<-scope$web_r40_status(con,settings,"owner",pid,vid)
  stopifnot(identical(status$registration,"REGISTERED"),identical(status$execution,"COMPLETE"),
    identical(status$deterministic,"PASS"),identical(status$checks$numerics,"PASS"),
    identical(status$semantic,"NOT_ASSESSED"),identical(status$approval,"UNREVIEWED"),
    identical(status$standalone,"NOT_ASSESSED"))
  write_manuscript(sub("3/20","8/20",expected,fixed=TRUE))
  stopifnot(inherits(tryCatch(web_r40_narrative_numerics(x,proof,work,engine),error=identity),"srma_web_error"))

  accepted_file<-file.path(root,"accepted.json")
  jsonlite::write_json(full,accepted_file,auto_unbox=TRUE,null="null")
  accepted<-web_store(settings)$put(accepted_file,"ab/02")
  web_exec(con,"INSERT INTO artifacts VALUES('approved-result',?p,?v,?j,'r40_exact.json','AVAILABLE',?h,'APPROVED',?l)",
    p=pid,v=vid,j=job,h=accepted$checksum,l=accepted$locator)
  scope$web_submit<-function(...)stop("An approved result must prevent another Worker submission.")
  reused<-scope$web_r40_start(con,settings,"owner",pid,vid)
  stopifnot(identical(reused$registration,"REUSED"),identical(reused$approval,"APPROVED"))
  gate_proof<-proof
  gate_proof$publication_qc<-list(blockers=list("R40_REQUIRED_RESULT_PENDING"))
  stopifnot(identical(web_c3_narrative_checks(x,gate_proof,work,engine)$checks$canonical_r40,"FAIL"))
  partial<-web_r40_inspect
  environment(partial)<-new.env(parent=environment(web_r40_inspect))
  environment(partial)$requireNamespace<-function(...)FALSE
  environment(partial)$web_c3_checks<-function(x,proof,root,engine,check_docx_xml) {
    stopifnot(!check_docx_xml)
    list(machine_pass=TRUE,checks=list(numerics="PASS",docx="NOT_ASSESSED"))
  }
  x$source$route<-"QUANTITATIVE"
  stopifnot(identical(partial(x,proof,work,engine)$verification,"NOT_ASSESSED"))
  cat("R/40 exact provenance, isolated deterministic Worker, semantic/approval separation and approved reuse PASS\n")
})
