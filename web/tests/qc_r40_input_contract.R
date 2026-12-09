source("web/load.R")
source("web/qc/runtime.R",encoding="UTF-8")

local({
  paths<-web_r40_cli_paths(web_root)
  r38<-paths[startsWith(names(paths),"r38_")]
  stopifnot(length(r38)==4L,length(paths)==10L,all(startsWith(paths,"results/manuscript/production/")))
  root<-tempfile("r40-input-contract-")
  dir.create(root)
  on.exit(unlink(root,recursive=TRUE),add=TRUE)
  files<-setNames(file.path(root,basename(r38)),names(r38))
  for(path in files)writeLines("Registered stage output",path)
  yaml::write_yaml(list(manuscript_production=list(project_id="canonical",status="FINAL_EVIDENCE_READY")),
    files[["r38_state"]])
  artifacts<-lapply(names(r38),function(k)list(id=k,kind=basename(r38[[k]]),job="job",
    version="research",approved=TRUE,checksum=web_sha(files[[k]])))
  input<-list("config/generated/web_evidence.json"=strrep("a",64L))
  job_result<-list(status="COMPLETE",operation="archived_stage",project_id="canonical",job_id="job",engine_version="engine",
    provenance=list(project_version_id="research",input_hashes=input),
    artifacts=lapply(artifacts,function(a)list(artifact_id=a$id,checksum=a$checksum,
      relative_path=unname(r38[[a$id]]))))
  job_at<-function(job,version) {
    stopifnot(identical(job,"job"),identical(version,"research"))
    data.frame(engine_id="engine",operation="archived_stage",state="COMPLETE",
      result_json=as.character(web_json(job_result)))
  }
  read<-function(a)files[[a$id]]
  validate<-function(s)identical(s$manuscript_production$project_id,"canonical") &&
    identical(s$manuscript_production$status,"FINAL_EVIDENCE_READY")
  dossier<-function()web_r40_dossier(r38,artifacts,read,job_at,input,"canonical","r38_state",validate)
  proof<-dossier()
  stopifnot(identical(proof$version,"research"),length(proof$artifacts)==4L)
  artifacts[[1L]]$approved<-FALSE
  stopifnot(is.null(dossier()))
  artifacts[[1L]]$approved<-TRUE
  job_result$provenance$input_hashes[[1L]]<-strrep("b",64L)
  stopifnot(is.null(dossier()))
  job_result$provenance$input_hashes<-input
  writeLines("Modified output",files[["r38_results"]])
  stopifnot(is.null(dossier()))

  record<-list(status="HUMAN_CONFIRMED",actor="reviewer",at="decision-time",source_version="parent",
    study_ids=list("included"))
  packet<-list(final_study_selection=record,history=list(c(record[c("actor","source_version","study_ids")],
    list(event="FINAL_STUDY_SELECTION",at="event-time"))))
  ancestry<-data.frame(version_id="selection",parent_version_id="parent",stage="EXTRACTION")
  approved<-function(saved)web_r40_evidence_approval(packet,ancestry,"final_study_selection",
    "FINAL_STUDY_SELECTION","evidence",input[[1L]],function(v) {
      stopifnot(identical(v,"selection"))
      saved
    })
  stopifnot(identical(approved(packet)$version,"selection"),is.null(approved(list())))

  receipt<-list(status="PASS",input_contract_sha256="prior")
  publication<-list(blockers=list("ROB_APPROVAL_PENDING"),adaptive=list(r40_required=TRUE),
    r40=list(receipt))
  missing<-web_r40_apply_input_contract(publication,list(ready=FALSE,sha256="current"),list())
  stopifnot("R40_SOURCE_BINDING_PENDING" %in% unlist(missing$blockers),!length(missing$r40),
    !missing$r40_integration$R40_VALIDATION_COMPLETE)
  stale<-web_r40_apply_input_contract(publication,list(ready=TRUE,sha256="current"),list())
  stopifnot("R40_RECEIPT_BINDING_PENDING" %in% unlist(stale$blockers),!length(stale$r40))
  publication$r40[[1L]]$input_contract_sha256<-"current"
  matched<-web_r40_apply_input_contract(publication,list(ready=TRUE,sha256="current"),list())
  stopifnot(!matched$r40_integration$R40_VALIDATION_COMPLETE,
    "ROB_APPROVAL_PENDING" %in% matched$blockers,!length(matched$r40))
  cat("R/40 pinned paths, approved dossier, immutable decisions and receipt-bound submission gate PASS\n")
})
