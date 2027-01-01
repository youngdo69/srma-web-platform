# Notes saved in the full-text review become follow-ups: found by fixed rules,
# enforced for shared patients, settled by the researcher, printed only when settled.
source("web/load.R");source("web/ui/study_notes.R")
blocked<-function(expr,says) {
  e<-tryCatch({force(expr);NULL},error=identity)
  stopifnot(inherits(e,"error"),grepl(says,conditionMessage(e),fixed=TRUE));invisible(e)
}
row<-function(id,study,note,decision="Include")list(.row_id=id,screening_id=id,study_id=study,author_final_decision=decision,author_notes=note)
packet<-list(tables=list(Author_Final_Review=list(
  row("S1","Alpha 2024","Include with protocol deviation: the 1-year imaging window was 6\u201324 months (protocol: 6\u201318). Authors report similar trends in a 6\u201318-month sensitivity analysis; obtain these data. Group labels in Fig. 1 appear to be swapped."),
  row("S2","Beta 2026","Include. Text states a 1-year landmark, but Fig. 1 plots time since treatment; clarify with authors."),
  row("S3","Gamma 2025","Include. HRs are unadjusted. Overlaps with Delta et al. (2024) (NCT00000001); do not pool both in the same analysis."),
  row("S4","Delta 2024","48/463 (10%) had another disease, not reported separately; protocol deviation to be reported, with a sensitivity analysis excluding this study. \nOverlaps with Gamma 2025 (NCT00000001); do not pool both in the same analysis."),
  row("S5","Epsilon 2026","High risk of bias concern; clarify with authors and perform sensitivity analysis."),
  row("S6","Zeta 2026","Reported HR 3.11 (95% CI 0.99\u20139.8) favors the other group; align direction before pooling."),
  row("S7","Eta 2023","Confidence intervals overlap with Zeta 2026. No overlap with Beta 2026. No protocol deviation. The study performed a sensitivity analysis without late events."),
  row("S8","Theta 2022","Excluded. Overlaps with Alpha 2024; contact the authors.","Exclude"))))
items<-web_study_note_items(packet)
found<-sort(vapply(items,function(i)paste(i$kind,paste(unlist(i$studies),collapse="+")),character(1)))
print(found)
stopifnot(identical(found,sort(c("DEVIATION Alpha 2024","AUTHOR_QUERY Alpha 2024","CHECK Alpha 2024","AUTHOR_QUERY Beta 2026",
  "OVERLAP Delta 2024+Gamma 2025","SENSITIVITY Delta 2024","DEVIATION Delta 2024","AUTHOR_QUERY Epsilon 2026",
  "SENSITIVITY Epsilon 2026","CHECK Zeta 2026"))))
pick<-function(kind,study,from=items)Filter(function(i)i$kind==kind && study %in% unlist(i$studies),from)[[1L]]
stopifnot(identical(pick("DEVIATION","Alpha 2024")$suggested,
    "Alpha 2024 was included as a protocol deviation: the 1-year imaging window was 6\u201324 months (protocol: 6\u201318)."),
  identical(pick("DEVIATION","Delta 2024")$suggested,
    "Delta 2024 was included as a protocol deviation: 48/463 (10%) had another disease, not reported separately."),
  identical(web_study_note_items(list(tables=list())),list()),
  identical(web_study_note_items(list(tables=list(Author_Final_Review=list(row("A","STUDY_1","Explicit synthetic full-text review"))))),list()))
# The same request keeps its identity when other parts of the note change.
again<-packet;again$tables$Author_Final_Review[[2L]]$author_notes<-paste(again$tables$Author_Final_Review[[2L]]$author_notes,"Aetiology not reported.")
stopifnot(identical(pick("AUTHOR_QUERY","Beta 2026",web_study_note_items(again))$key,pick("AUTHOR_QUERY","Beta 2026")$key))
cat("PASS: follow-ups found in notes, and nothing invented\n")

con<-DBI::dbConnect(RSQLite::SQLite(),":memory:")
DBI::dbExecute(con,"CREATE TABLE audit_events(id,project_id,workspace_id,actor_id,event_type,object_id,detail_json,created_at)")
for(t in c("analysis_versions","nma_versions","manuscript_versions"))DBI::dbExecute(con,paste0("CREATE TABLE ",t,"(version_id,project_id,evidence_version_id,stage)"))
original_authorize<-web_authorize
web_authorize<-function(con,actor,project_id){web_assert(identical(actor,"me"),"Not available.");list(id=project_id,workspace_id="w")}
web_b2_context<-function(con,settings,actor,project_id,version_id)list(packet=packet)
plans<-list()
web_c1_context<-function(con,settings,actor,project_id,version_id,current=FALSE)list(packet=list(plan=plans[[version_id]]))
s<-list(engine_root=getwd())
view<-function()web_study_followup_view(con,s,"me","p","e")
save<-function(kind,study,status,text="")web_study_followup_save(con,s,"me","p","e",pick(kind,study,view()$items)$key,status,text)
freeze<-function(ids=names(plans))web_study_followups_freeze(con,s,"me","p","e",packet,ids)
stopifnot(view()$open==9L,identical(pick("OVERLAP","Gamma 2025",view()$items)$status,"ENFORCED"))
blocked(web_study_followup_view(con,s,"other","p","e"),"Not available")
blocked(freeze(),"Settle the follow-ups")
# Shared patients: refused together, allowed apart.
blocked(web_study_overlap_assert(con,"p",packet,c("S1","S3","S4")),"share patients")
stopifnot(web_study_overlap_assert(con,"p",packet,c("S1","S2","S4")),web_study_overlap_assert(con,"p",packet,c("S1","S3")))
cat("PASS: studies that share patients cannot be combined\n")

# A sensitivity analysis is never marked done by hand.
blocked(save("SENSITIVITY","Delta 2024","DONE","It was fine."),"marked as done by itself")
blocked(save("SENSITIVITY","Delta 2024","NOT_DONE",""),"at least 10 characters")
blocked(save("SENSITIVITY","Delta 2024","NOT_DONE","The analysis was performed and agreed."),"cannot say that it was done")
blocked(save("SENSITIVITY","Delta 2024","NOT_DONE","\uc5f0\uad6c\uac00 \ub108\ubb34 \uc801\uc5b4\uc11c \ud558\uc9c0 \uc54a\uc558\uc2b5\ub2c8\ub2e4"),"in English")
blocked(save("DEVIATION","Alpha 2024","DONE","A sensitivity analysis confirmed the result."),"Leave sensitivity analyses out")
blocked(save("DEVIATION","Alpha 2024","DONE","See [AUTHOR REQUIRED] for the window."),"plain sentences")
# A Study ID may contain an underscore.
stopifnot(identical(web_study_clean_text("DEVIATION","DONE","STUDY_1 used a wider window"),"STUDY_1 used a wider window."))
save("DEVIATION","Alpha 2024","DONE",pick("DEVIATION","Alpha 2024")$suggested)
save("DEVIATION","Delta 2024","NOT_NEEDED","\uacc4\ud68d\uc11c \uae30\uc900\uc5d0 \ub9de\ub294 \uac83\uc73c\ub85c \ud655\uc778\ud568")
save("AUTHOR_QUERY","Alpha 2024","NOT_DONE","no reply was received by the analysis date")
save("AUTHOR_QUERY","Beta 2026","DONE","The authors of Beta 2026 confirmed that time was counted from treatment")
save("AUTHOR_QUERY","Epsilon 2026","NOT_NEEDED","Resolved from the supplement.")
save("CHECK","Alpha 2024","DONE","Labels checked against the text.");save("CHECK","Zeta 2026","DONE","Direction reversed before pooling.")
save("SENSITIVITY","Epsilon 2026","NOT_DONE","too few studies would remain")
stopifnot(view()$open==1L);blocked(freeze(),"Delta 2024")
add<-function(id,role,parent,reports) {
  plans[[id]]<<-list(role=role,parent_version=parent,report_ids=as.list(reports))
  DBI::dbExecute(con,"INSERT INTO analysis_versions VALUES(?,'p','e','APPROVED')",params=list(id))
}
add("main","PRIMARY",NULL,c("S1","S2","S4"));add("other","SENSITIVITY","main",c("S1","S4"))
stopifnot(view()$open==1L)
add("without","SENSITIVITY","main",c("S1","S2"))
stopifnot(view()$open==0L,identical(pick("SENSITIVITY","Delta 2024",view()$items)$status,"DONE"))
blocked(save("SENSITIVITY","Delta 2024","NOT_DONE","Too few studies would remain."),"already done")
# Not in this manuscript: it is not reported as done there.
blocked(freeze(c("main","other")),"Delta 2024")
f<-freeze();records<-web_study_methods_records(f);text<-paste(vapply(records,`[[`,character(1),"text"),collapse="\n");cat(text,"\n")
stopifnot(length(f)==6L,!any(vapply(f,`[[`,character(1),"kind")=="CHECK"),
  grepl("Delta 2024 and Gamma 2025 included overlapping patients and were not pooled in the same analysis.",text,fixed=TRUE),
  grepl("A sensitivity analysis was performed without Delta 2024.",text,fixed=TRUE),
  grepl("A sensitivity analysis without Epsilon 2026 was considered but was not performed. Too few studies would remain.",text,fixed=TRUE),
  grepl("Additional information on Alpha 2024 was not obtained from the study authors. No reply was received by the analysis date.",text,fixed=TRUE),
  !grepl("Direction reversed|supplement|Delta 2024 was included as",text))
limits<-web_study_limitations(f);cat(limits,"\n")
stopifnot(!grepl("[0-9]",limits),grepl("shared patients",limits),grepl("not every sensitivity analysis",limits),identical(web_study_limitations(NULL),""))
# A legacy approved analysis that pools both studies stops the manuscript.
add("pooled","SECONDARY",NULL,c("S3","S4"));blocked(freeze(),"share patients")
DBI::dbExecute(con,"DELETE FROM analysis_versions WHERE version_id='pooled'")
# The draft and the later check read the same frozen sentences; older manuscripts have none.
empty<-web_stat_report(list(evidence_version="e",source=list()),list(),"PAIRWISE_META",list())
with<-web_stat_report(list(evidence_version="e",source=list(study_followups=f)),list(),"PAIRWISE_META",list())
stopifnot(!length(empty$records),length(with$records)==6L,identical(empty$gaps,with$gaps),identical(with$status,empty$status))
x<-list(evidence_version="e",spec=list(analyses=as.list(names(plans)[1:3])),source=list(study_followups=f))
roundtrip<-x;roundtrip$source<-web_parse(as.character(web_json(x$source)))
changed<-function(x)web_study_followups_changed(con,s,"me","p",x,packet)
stopifnot(!changed(x),!changed(roundtrip))
save("AUTHOR_QUERY","Beta 2026","OPEN");stopifnot(view()$open==1L,changed(x))
save("AUTHOR_QUERY","Beta 2026","DONE","The authors of Beta 2026 confirmed that time was counted from treatment.")
# Clearing a wrong overlap, and adding a follow-up by hand.
save("OVERLAP","Gamma 2025","NOT_NEEDED","Different centres and years.")
stopifnot(web_study_overlap_assert(con,"p",packet,c("S3","S4")),!grepl("overlapping",paste(unlist(web_study_methods_records(freeze())),collapse=" ")))
more<-function(kind,studies,note)web_study_followup_add(con,s,"me","p","e",kind,as.list(studies),note)
blocked(more("OVERLAP","Beta 2026","Same registry."),"two studies");blocked(more("DEVIATION","Theta 2022","Other disease."),"Choose the study")
more("OVERLAP",c("Beta 2026","Zeta 2026"),"Same registry.");blocked(web_study_overlap_assert(con,"p",packet,c("S2","S6")),"share patients")
blocked(more("OVERLAP",c("Zeta 2026","Beta 2026"),"Same registry again."),"already in the list")
more("DEVIATION","Zeta 2026","13% had another disease");stopifnot(view()$open==1L)
cat("PASS: only settled follow-ups reach the manuscript, and undone work is never written as done\n")

# Screens.
html<-function(x)as.character(htmltools::renderTags(x)$html)
v<-view();h<-html(web_study_followup_panel(v,"manuscript"))
stopifnot(grepl("1 of 12 still to settle.",h,fixed=TRUE),
  grepl("Settle them before you generate",h,fixed=TRUE),is.null(web_study_followup_panel(NULL,"analysis")))
settled<-pick("SENSITIVITY","Delta 2024",v$items);card<-html(web_study_followup_card(settled,"analysis"))
todo<-html(web_study_followup_card(pick("DEVIATION","Zeta 2026",v$items),"analysis"));form<-html(web_study_followup_card(pick("DEVIATION","Zeta 2026",v$items),"analysis",TRUE))
stopifnot(!grepl("textarea",todo),grepl("Settle</button>",todo),grepl("Zeta 2026 was included as a protocol deviation: 13% had another disease.",form,fixed=TRUE),
  grepl("To settle before the manuscript: 1",html(web_study_followup_panel(v,"analysis")),fixed=TRUE))
stopifnot(!grepl("<button",card),grepl("approved result found",card))
box<-html(web_study_note_box(packet,"S4"));stopifnot(grepl("48/463",box),is.null(web_study_note_box(packet,"none")),
  is.null(web_study_note_box(list(tables=list()),"S1")),grepl("Protocol deviation",html(web_study_note_preview(packet,"S1"))),
  is.null(web_study_note_preview(packet,"S8")))
ko<-jsonlite::fromJSON("web/ui/i18n_ko.json",simplifyVector=FALSE)
said<-c("Follow-ups from your study notes","Your notes ask for nothing more.","Your note on this study","The toolkit will follow up on your saved note",
  vapply(web_study_kinds(),web_study_kind_label,character(1)),vapply(web_study_kinds(),web_study_kind_help,character(1)),
  unlist(lapply(web_study_kinds(),function(k)names(web_study_choice_labels(k)))),"Settle them before you generate the manuscript.",
  "You can run your analyses now. They must be settled before the manuscript.","What happened?","Reason or sentence (in English)",
  "Printed in the manuscript:","Your record:","Add a follow-up","Kind","Study (choose two for shared patients)",
  "What should be followed up? (in English)","Show all notes on the included studies","Applied automatically","Done: approved result found",
  "Sentence confirmed","Answered","Checked","Not done, reason recorded","To settle","Follow-up saved.","Follow-up added.",
  "Settle the follow-ups from your study notes first; they are listed on this page.")
stopifnot(all(unname(said) %in% names(ko$exact)))
source_text<-paste(readLines("web/ui/evidence.R",warn=FALSE,encoding="UTF-8"),collapse="\n")
stopifnot(grepl("web_study_note_box(x,a$screening_id)",source_text,fixed=TRUE))
DBI::dbDisconnect(con)
cat("PASS: study note follow-ups\n")
