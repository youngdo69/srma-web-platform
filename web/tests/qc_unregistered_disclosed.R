# Final QC accepts a Human-recorded "Not registered" status with a reason as a
# valid, disclosed registration status; registered reviews still need proof.
source("web/load.R")
source("web/qc/runtime.R",encoding="UTF-8")
verified<-function(approval="APPROVED",provenance=NULL) list(stage="VERIFIED_SOURCE",approval=approval,provenance=provenance)
payload<-list(configuration=list(research_question=list(question="q",outcomes=list(primary="P")),
  certainty_of_evidence=list(framework="GRADE")),upstream=list(registration_drafts=list(list(version="draft"))))
snapshot<-list(links=list(protocol_definition=verified(),registration_draft=verified("DRAFT_ONLY"),
  selection=verified(),outcomes=verified(),prisma=verified("UNREVIEWED"),references=verified("HUMAN_SELECTION_REQUIRED")),
  adaptive=list(profiles=list("NARRATIVE_SWIM"),certainty_required=TRUE,rob=list(studies=list())),
  meta=list(primary_outcome_inventory=list()))
evidence<-list(final_study_selection=list(study_ids=list("a","b")),synthesis_plan=list(decisions=list(list(mode="NARRATIVE"))))
open_with<-function(rec)names(web_qc_decision_package(payload,snapshot,list(source=list(registration_record=rec)),evidence,list(),TRUE)$open)
stopifnot("registration" %in% open_with(NULL))                                                    # no record -> still required
stopifnot(!"registration" %in% open_with(list(status="Not registered",reason="Internal evaluation"))) # disclosed -> accepted
stopifnot("registration" %in% open_with(list(status="Not registered",reason="")))                 # no reason -> not accepted
stopifnot("registration" %in% open_with(list(status="Registered",identifier="CRD42")))            # registered -> needs proof
cat("qc_unregistered_disclosed: PASS\n")
