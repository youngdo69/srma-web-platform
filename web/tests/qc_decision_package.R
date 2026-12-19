source("web/load.R")
source("web/qc/runtime.R",encoding="UTF-8")

verified<-function(approval="APPROVED",provenance=NULL)
  list(stage="VERIFIED_SOURCE",approval=approval,provenance=provenance)
payload<-list(configuration=list(research_question=list(question="<source question>",
  outcomes=list(primary="Primary endpoint")),risk_of_bias=list(nonrandomized="ROBINS-I"),
  certainty_of_evidence=list(framework="GRADE")),upstream=list(
    registration_drafts=list(list(version="draft"))))
snapshot<-list(links=list(protocol_definition=verified(),registration_draft=verified("DRAFT_ONLY"),
  search_execution=verified("UNREVIEWED",list(list(execution_approval="APPROVED"))),
  selection=verified(),outcomes=verified(),prisma=verified("UNREVIEWED"),
  references=verified("HUMAN_SELECTION_REQUIRED")),
  adaptive=list(profiles=list("NARRATIVE_SWIM"),certainty_required=TRUE,
    rob=list(studies=list(list(study_id="study-a",status="NOT_ASSESSED")))),
  meta=list(primary_outcome_inventory=list(list(label="Primary endpoint",state="REVIEW_PENDING"))))
x<-list(source=list())
evidence<-list(final_study_selection=list(study_ids=list("study-a","study-b")),
  synthesis_plan=list(decisions=list(list(mode="NARRATIVE"))))
plan<-web_qc_decision_package(payload,snapshot,x,evidence,list(),TRUE)
stopifnot(identical(names(plan$open),c("protocol","registration","primary","rob","grade","prisma","references")),
  identical(plan$protocol_draft$question$state,"VERIFIED"),
  identical(plan$protocol_draft$search_history$state,"VERIFIED"),
  identical(plan$protocol_draft$statistical_plan$state,"MISSING"),
  identical(plan$protocol_draft$registration_draft$state,"DRAFT"),
  identical(plan$open$registration$approval,"Draft"),grepl("2 studies",plan$open$prisma$current,fixed=TRUE))
ui<-htmltools::renderTags(srma_qc_decision_package_ui(plan))$html
stopifnot(grepl("&lt;source question&gt;",ui,fixed=TRUE),
  all(vapply(c("srma_qc_go_human_review","srma_qc_go_evidence","srma_qc_go_manuscript_review"),
    grepl,logical(1),x=ui,fixed=TRUE)))

partial<-web_qc_decision_package(payload,snapshot,x,evidence,
  list(list(family="primary"),list(family="rob")),TRUE)
stopifnot(!any(c("primary","rob") %in% names(partial$open)),
  identical(partial$assessment_pages,"Screening / Evidence"))

snapshot$links$protocol<-verified()
x$source$registration<-list(status="IN_PROGRESS",registration_id="draft-identifier")
plan<-web_qc_decision_package(payload,snapshot,x,evidence,list(),TRUE)
stopifnot(is.null(plan$open$protocol),is.list(plan$open$registration))
x$source$registration$status<-"REGISTERED"
con<-DBI::dbConnect(RSQLite::SQLite(),":memory:")
invisible(DBI::dbExecute(con,paste("CREATE TABLE gates (id TEXT,project_id TEXT,version_id TEXT,gate_type TEXT,",
  "status TEXT,rationale TEXT)")))
gates<-data.frame(id=c("in_progress","complete","foreign"),project_id=c("p","p","q"),version_id="v",
  gate_type="protocol_registration",status="APPROVED",rationale=c("Registration status: In progress",
    "Registration status: Registered\nRegistration ID or URL: draft-identifier",
    "Registration status: Registered\nRegistration ID or URL: draft-identifier"))
stopifnot(DBI::dbAppendTable(con,"gates",gates)==3L)
registered<-function(id)web_qc_registered_protocol(con,"p",list(approval_ids=list(id),approval_version="v"),
  x$source$registration)
stopifnot(!registered("in_progress"),!registered("foreign"),registered("complete"),
  !registered(c("complete","foreign")))
DBI::dbDisconnect(con)
snapshot$links$prisma<-verified()
snapshot$links$references<-verified()
snapshot$links$rob<-verified()
snapshot$links$certainty<-verified()
snapshot$meta$primary_outcome_inventory[[1L]]$state<-"VERIFIED_ROWS"
stopifnot(!length(web_qc_decision_package(payload,snapshot,x,evidence,list(),TRUE,TRUE)$open))

snapshot$links$certainty<-NULL
x$source$protocol$certainty<-list(applicable=FALSE,rationale="Approved methods exemption")
stopifnot(is.null(web_qc_decision_package(payload,snapshot,x,evidence,list(),TRUE)$open$grade))
snapshot$links$protocol<-NULL
stopifnot(is.list(web_qc_decision_package(payload,snapshot,x,evidence,list(),TRUE)$open$grade))

local({
  root<-tempfile("p3-confirmation-")
  dir.create(root)
  root<-web_inside(root,tempdir())
  on.exit(unlink(root,recursive=TRUE),add=TRUE)
  item<-list(id="prisma-item",family="prisma",proposal="Review flow and exclusion rationale",
    sources=list(list(included_studies=2L)),impact=list("prisma","manuscript"))
  binding<-list(project_id="p",manuscript_version_id="m",evidence_version_id="e")
  context<-list(scope=web_c2_hash(binding),binding=binding,items=list(item))
  isolated<-web_qc_confirmation_save
  environment(isolated)<-environment()
  web_qc_confirmation_context<-function(...) context
  event<-isolated(NULL,list(data_root=root),"reviewer","p","m",item$id,"CONFIRM","Flow reviewed")
  record<-web_qc_confirmation_log(list(data_root=root),context)$events[[1L]]
  stopifnot(identical(event$actor,"reviewer"),identical(record$binding,binding),
    identical(record$revalidation,"CONFIRMED_FOR_REVIEW"),
    identical(plan$open$prisma$approval,"Awaiting review"))
})
cat("P3 decision package: version-bound approvals, deduplication, draft isolation and navigation PASS\n")
