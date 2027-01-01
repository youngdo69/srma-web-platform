# Real B2/C1 state; genuine cached PubMed bibliography; no private data or fabricated statistics.
cat("C2 reconciliation starting\n")
fetch_original<-web_c2_fetch_references;child_original<-web_c2_pubmed_child_main
# The real isolated R/39 child parses the PubMed record; only its download is
# replaced by the cached genuine XML in web/tests/fixtures/c2_reference.xml.
child_src<-paste(deparse(child_original,width.cutoff=500L),collapse="\n");download<-"e$pubmed_fetch_xml(ids)"
stopifnot(length(gregexpr(download,child_src,fixed=TRUE)[[1]])==1L,grepl(download,child_src,fixed=TRUE))
web_c2_pubmed_child_main<-eval(parse(text=sub(download,'paste(readLines(Sys.getenv("SRMA_TEST_PUBMED_XML"),warn=FALSE,encoding="UTF-8"),collapse="\\n")',child_src,fixed=TRUE)))
Sys.setenv(SRMA_TEST_PUBMED_XML=normalizePath("web/tests/fixtures/c2_reference.xml",winslash="/"))
web_c2_fetch_references<-function(engine,pmids,settings=NULL){
 stopifnot(identical(pmids,"33782057"));r<-fetch_original(engine,pmids,settings)
 r$provider<-"PubMed EFetch cached genuine metadata; development fixture";r
}
cat2<-web_c2_catalog(con,s,actor,ready$project_id,ready$version_id)
selected<-c(primary$version_id,sens_approved$version_id);aids<-cat2$artifacts$id[cat2$artifacts$analysis_version %in% selected]
mspec<-list(title="Author-review workflow demonstration",language="English",analyses=as.list(selected),artifacts=as.list(aids),pmids=list("33782057"),rationale="Non-private synthetic evidence; genuine reporting-guideline reference")
# Follow-ups of the study notes on real versions: shared patients stop pooling,
# an approved sensitivity analysis settles itself, open ones stop the manuscript.
fu<-function(kind,studies,note)web_study_followup_add(con,s,actor,ready$project_id,ready$version_id,kind,as.list(studies),note)$key
fu_state<-function()web_study_followup_view(con,s,actor,ready$project_id,ready$version_id)
stopifnot(!length(fu_state()$items))
fu_packet<-web_b2_context(con,s,actor,ready$project_id,ready$version_id)$packet
fu_of<-function(v)web_study_of_reports(fu_packet,web_c1_context(con,s,actor,ready$project_id,v)$packet$plan$report_ids)
fu_all<-fu_of(primary$version_id);fu_out<-setdiff(fu_all,fu_of(sens_approved$version_id));stopifnot(length(fu_all)>1L,length(fu_out)>0L)
fu_sens<-fu("SENSITIVITY",fu_out[1L],"Synthetic: repeat the analysis without this study")
stopifnot(identical(fu_state()$items[[1L]]$status,"DONE"),fu_state()$open==0L)
fu_over<-fu("OVERLAP",fu_all[1:2],"Synthetic: same registry")
fu_plan<-web_c1_context(con,s,actor,ready$project_id,primary$version_id)$packet$plan
e<-reject(web_study_overlap_assert(con,ready$project_id,fu_packet,fu_plan$report_ids));stopifnot(grepl("share patients",conditionMessage(e)))
e<-reject(web_c2_plan(con,s,actor,ready$project_id,ready$version_id,mspec));stopifnot(grepl("share patients",conditionMessage(e)))
invisible(web_study_followup_save(con,s,actor,ready$project_id,ready$version_id,fu_over,"NOT_NEEDED","Synthetic: different years"))
fu_dev<-fu("DEVIATION",fu_all[1L],"the synthetic window was wider than planned")
e<-reject(web_c2_plan(con,s,actor,ready$project_id,ready$version_id,mspec));stopifnot(grepl("Settle the follow-ups",conditionMessage(e)))
fu_text<-paste(fu_all[1L],"was included as a protocol deviation: the synthetic window was wider than planned.")
invisible(web_study_followup_save(con,s,actor,ready$project_id,ready$version_id,fu_dev,"DONE",fu_text))
mp<-web_c2_plan(con,s,actor,ready$project_id,ready$version_id,mspec)
fu_x<-web_c2_context(con,s,actor,mp$project_id,mp$version_id,TRUE,TRUE)$packet
stopifnot(length(fu_x$source$study_followups)==2L,
 !web_study_followups_changed(con,s,actor,mp$project_id,fu_x,fu_packet),
 all(c(paste0("note_",fu_dev,"/study_followup"),paste0("note_",fu_sens,"/study_followup")) %in% names(fu_x$source$statistical_methods$records)) ||
  identical(unlist(fu_x$source$statistical_methods$gaps),"approved_protocol"))
cat("PASS: study note follow-ups block, settle and reach the manuscript plan\n")
# Plans are FINAL_MANUSCRIPT_ONLY: no plan gate; the author approves the finished manuscript.
stopifnot(identical(web_c2_context(con,s,actor,mp$project_id,mp$version_id,TRUE,TRUE)$packet$review_mode,"FINAL_MANUSCRIPT_ONLY"),
 !nrow(web_query(con,"SELECT id FROM gates WHERE version_id=?v AND gate_type='manuscript_plan'",v=mp$version_id)))
mv<-web_c2_begin(con,s,actor,mp$project_id,mp$version_id)
x<-web_c2_view(con,s,actor,mv$project_id,mv$version_id);stopifnot(x$current,x$stage=="DRAFT")
for(vv in selected)for(k in c("pooled_effect","lower_ci","upper_ci","i2","tau2","p_value","studies")) {
 actual<-x$source$facts[[paste0("A",vv,".",k)]]$value;expected<-web_c1_view(con,s,actor,mp$project_id,vv)$result$summary[[k]]
 stopifnot(identical(actual,expected))
}
cat("PASS: immutable primary and sensitivity numbers exactly equal approved C1 registry, no recomputation\n")
base<-list(project_id=mv$project_id,version_id=mv$version_id)
reject(req("manuscript_view",base,auth="bad"));reject(web_c2_view(con,s,"c1-outsider",mv$project_id,mv$version_id));reject(web_c2_view(con,s,actor,other$project_id,mv$version_id))
for(k in c("actor","reviewer","source","references","output_path","script"))reject(req("manuscript_edit",c(base,setNames(list("injected"),k))))
reject(req("manuscript_begin",base,csrf_value="stale"));reject(web_c2_edit(con,s,actor,mv$project_id,mv$version_id,"forged-section","text","SAVE","reason"))
reject(web_c2_edit(con,s,actor,mv$project_id,mv$version_id,"Methods","/workspace/private/key","SAVE","reason"))
Sys.setenv(OPENAI_API_KEY="c2-secret-fixture-never-publish");reject(web_c2_edit(con,s,actor,mv$project_id,mv$version_id,"Methods","c2-secret-fixture-never-publish","SAVE","reason"));Sys.unsetenv("OPENAI_API_KEY")
reject(web_c2_prepare_ai(con,s,actor,mv$project_id,mv$version_id,"Methods"))
reject(web_exec(con,"UPDATE manuscript_versions SET stage='APPROVED' WHERE version_id=?v",v=mv$version_id));reject(web_exec(con,"DELETE FROM manuscript_versions WHERE version_id=?v",v=mv$version_id))
bad<-mspec;bad$analyses<-list(res$version_id);reject(web_c2_plan(con,s,actor,ready$project_id,ready$version_id,bad))
bad<-mspec;bad$artifacts<-list("forged");reject(web_c2_plan(con,s,actor,ready$project_id,ready$version_id,bad))
bad<-mspec;bad$references<-list(verified=TRUE);reject(web_c2_plan(con,s,actor,ready$project_id,ready$version_id,bad))
cat("PASS: auth/project/version/CSRF/actor/reviewer/paths/secrets/reference-artifact substitution and immutable schema\n")
# Author text is manual; structured Methods/Results are injected separately by canonical presentation functions.
texts<-setNames(as.list(rep("Author-reviewed interpretation is limited to the selected evidence.",length(web_c2_sections()))),web_c2_sections())
texts$Introduction<-"Transparent reporting is supported by the cited reporting guideline. [[PMID:33782057]]"
texts$Discussion<-"Reporting should make evidence and uncertainty explicit. [[PMID:33782057]]"
texts$Declarations<-"Author declarations have been reviewed for this demonstration. Publication is not authorized."
texts$Keywords<-"Evidence synthesis; reproducibility; author review"
texts$Results<-paste0("The primary pooled effect is {{FACT:A",primary$version_id,".pooled_effect}}. See {{ARTIFACT:",aids[1],"}}.")
if(identical(Sys.getenv("C3_VALID_FIXTURE"),"1"))texts$Results<-paste(texts$Results,"The selected tables and figures substantiate these results and preserve their separate analysis roles.",paste0("{{ARTIFACT:",aids,"}}",collapse=" "))
for(k in names(texts))mv<-web_c2_edit(con,s,actor,mv$project_id,mv$version_id,k,texts[[k]],"APPROVE","Human reviewed source grounding and wording")
x<-web_c2_view(con,s,actor,mv$project_id,mv$version_id);print(x$precheck);stopifnot(x$precheck$status=="PASS")
rr<-web_c2_render(x,s$engine_root);stopifnot(identical(rr$text,web_c2_render(x,s$engine_root)$text),grepl("PRISMA 2020",rr$text),grepl("PRIMARY",rr$text),grepl("SENSITIVITY",rr$text),nrow(rr$citations)==1)
for(badtext in c("Pooled effect is [999].","Pooled effect is nine.","{{ARTIFACT:forged}}",paste0("The PRIMARY effect is {{FACT:A",sens_approved$version_id,".pooled_effect}}."),"Pooled effect is 999.","Unknown [[PMID:999999999]]","{{FACT:missing}}")) {y<-x;y$sections$Results$text<-badtext;stopifnot(web_c2_check(y,s$engine_root)$status=="FAIL")}
y<-x;y$source$references$records[[1]]$metadata_verified<-FALSE;stopifnot(web_c2_check(y,s$engine_root)$status=="FAIL")
refs<-x$source$references;refs$records<-rep(refs$records,2);stopifnot(length(web_c2_normalize_refs(refs,s$engine_root)$records)==1)
cat("PASS: numeric conflict/unresolved fact/invalid citation/unverified metadata blocked; deterministic numbering and genuine DOI/PMID dedup\n")
# Section rejection/re-edit preserves original and history, no inherited approval.
old<-mv;mv<-web_c2_edit(con,s,actor,mv$project_id,mv$version_id,"Discussion",texts$Discussion,"REJECT","Reject wording for author revision")
stopifnot(web_c2_view(con,s,actor,mv$project_id,mv$version_id)$precheck$status=="FAIL")
reject(web_c2_edit(con,s,actor,old$project_id,old$version_id,"Discussion",texts$Discussion,"APPROVE","Stale edit"))
mv<-web_c2_edit(con,s,actor,mv$project_id,mv$version_id,"Discussion",paste(texts$Discussion,"The author retained the uncertainty statement."),"APPROVE","Human wording revised")
stopifnot(length(web_c2_view(con,s,actor,mv$project_id,mv$version_id)$sections$Discussion$history)>=3)
# Real worker and canonical Word paragraph/table helpers, no fabricated completion job.
docjob<-web_submit(con,s,actor,mv$project_id,mv$version_id,"generate_manuscript_docx")
stopifnot(identical(docjob,web_submit(con,s,actor,mv$project_id,mv$version_id,"generate_manuscript_docx")))
web_worker_once(con,s);job<-web_query(con,"SELECT * FROM jobs WHERE id=?j",j=docjob)
if(job$state!="COMPLETE"){print(web_parse(job$result_json));stop("C2 DOCX worker failed")}
# Later Human edit makes completed output stale; it must never overwrite the edit.
old<-mv;mv<-web_c2_edit(con,s,actor,mv$project_id,mv$version_id,"Conclusions","Interpretation remains bounded by the approved evidence.","APPROVE","Later Human text")
reject(web_c2_accept(con,s,actor,old$project_id,old$version_id,docjob));reject(web_c2_accept(con,s,actor,mv$project_id,mv$version_id,docjob))
docjob<-web_submit(con,s,actor,mv$project_id,mv$version_id,"generate_manuscript_docx");web_worker_once(con,s)
mv<-web_c2_accept(con,s,actor,mv$project_id,mv$version_id,docjob)
x<-web_c2_view(con,s,actor,mv$project_id,mv$version_id);stopifnot(x$stage=="REVIEW_REQUIRED")
doc<-file.path(s$data_root,"c2-manuscript.docx");web_download(con,s,actor,mv$project_id,x$docx$artifact_id,doc);stopifnot(web_sha(doc)==x$docx$docx_sha256)
reject(web_download(con,s,"c1-outsider",mv$project_id,x$docx$artifact_id,tempfile()))
# Word XML read as text: the web library has no XML parser (xml2 is in the scientific runtime only).
tmp<-tempfile();dir.create(tmp);unzip(doc,exdir=tmp);xml<-paste(readLines(file.path(tmp,"word/document.xml"),warn=FALSE,encoding="UTF-8"),collapse="")
tags<-function(tag){m<-gregexpr(paste0("<w:",tag,"[ >/]"),xml,perl=TRUE)[[1]];sum(m>0)}
stopifnot(tags("p")>10,tags("tbl")==length(x$source$analyses),tags("pStyle")>0)
# Each selected figure is embedded once, after its legend.
stopifnot(length(list.files(file.path(tmp,"word/media")))==sum(vapply(x$source$artifacts,function(a)identical(a$type,"figure"),logical(1))))
runs<-regmatches(xml,gregexpr("<w:t(?:\\s[^>]*)?>[^<]*</w:t>",xml,perl=TRUE))[[1]]
visible<-paste(gsub("<[^>]+>","",runs),collapse=" ");stopifnot(grepl("PRISMA 2020",visible),!grepl("/workspace/|/home/|\\{\\{|\\[\\[PMID|c2-secret",visible))
cat("PASS: DOCX DEVELOPMENT SMOKE — actual worker, editable paragraphs/tables, headings, references, image artifacts, checksum and authorized download\n")
reject(web_c2_approve(con,s,actor,mv$project_id,mv$version_id,FALSE,"not confirmed"))
# Approval waits for the R/40 scientific validation of this exact Word file (no paid AI in tests).
reject(web_c2_approve(con,s,actor,mv$project_id,mv$version_id,TRUE,"Before R/40 validation"))
cat("PASS: author approval is refused until R/40 validation of this exact Word file is complete\n")
# Approval, its screen (c2_ui.R) and Final QC (c3_*.R) need the paid R/40 semantic
# check and are not run in this chain. The narrative route covers them without cost
# in manuscript_acceptance.R; R/40 itself is covered by the qc_r40_* tests.
# Test-only: this draft approved once with the R/40 readiness check switched off, so that the
# real upstream revisions below must write the audit event for approved manuscripts.
ready_original<-web_qc_author_review_ready;web_qc_author_review_ready<-function(...)TRUE # test-only, this one approval
approved_copy<-tryCatch(web_c2_approve(con,s,actor,mv$project_id,mv$version_id,TRUE,"Test-only approval without R/40")$version_id,finally=web_qc_author_review_ready<-ready_original)
stopifnot(identical(web_query(con,"SELECT stage FROM manuscript_versions WHERE version_id=?v",v=approved_copy)$stage,"APPROVED"))
audits<-function()web_query(con,"SELECT detail_json FROM audit_events WHERE event_type='DOWNSTREAM_MANUSCRIPT_INVALIDATED' AND project_id=?p",p=primary$project_id)$detail_json
mp2<-web_c2_plan(con,s,actor,ready$project_id,ready$version_id,mspec)
# A new analysis version: earlier manuscripts are no longer current; the audit names the approved one.
revision<-web_c1_plan(con,s,actor,ready$project_id,ready$version_id,spec)
n_audit<-length(audits());stopifnot(!web_c2_view(con,s,actor,mv$project_id,mv$version_id)$current,n_audit>=1L,all(grepl(approved_copy,audits(),fixed=TRUE)))
reject(web_c2_begin(con,s,actor,mp2$project_id,mp2$version_id))
# A new evidence version: analyses and manuscripts are stale and new plans are refused.
up<-web_b2_context(con,s,actor,ready$project_id,ready$version_id)$packet
new_evidence<-web_b2_edit(con,s,actor,ready$project_id,ready$version_id,"Target_Outcome_Verification",up$tables$Target_Outcome_Verification[[1]]$.row_id,list(intervention_events="1"))
draft<-web_c2_view(con,s,actor,mv$project_id,mv$version_id)
stopifnot(!web_c1_view(con,s,actor,primary$project_id,primary$version_id)$current,!draft$current,draft$precheck$status=="FAIL",
 length(audits())>n_audit,all(grepl(approved_copy,audits(),fixed=TRUE)))
reject(web_c2_plan(con,s,actor,ready$project_id,ready$version_id,mspec));reject(web_c2_begin(con,s,actor,mp2$project_id,mp2$version_id))
cat("PASS: new analysis or evidence versions make manuscripts stale, block new plans and audit the invalidated approved manuscript\n")
web_c2_fetch_references<-fetch_original;web_c2_pubmed_child_main<-child_original;Sys.unsetenv("SRMA_TEST_PUBMED_XML")
cat("PASS: C2 manuscript sources, section drafts, Word file, approval guard and upstream invalidation\n")
