# Full-text notes carried forward to analysis and manuscript.
# The notes a researcher saves with each included report are read by fixed rules
# (no AI, no cost). Each note that asks for something becomes one follow-up:
#   OVERLAP      two included studies share patients: never pooled together
#   SENSITIVITY  a sensitivity analysis without the study
#   DEVIATION    a departure from the protocol to be reported
#   AUTHOR_QUERY something to ask the study authors
#   CHECK        something to verify before pooling (never printed)
# Answers are append-only audit events, so nothing is overwritten and no
# database table is added. The manuscript prints only settled follow-ups, and a
# sensitivity analysis counts as done only when its approved result exists.
web_study_kinds <- function() c("OVERLAP","SENSITIVITY","DEVIATION","AUTHOR_QUERY","CHECK")
web_study_note_rows <- function(packet) {
  rows<-packet$tables$Author_Final_Review
  if(!is.list(rows))return(list())
  one<-function(v)if(length(v)==1L && is.character(v) && !is.na(v))trimws(enc2utf8(v)) else ""
  Filter(function(r)nzchar(r$screening_id),lapply(rows,function(r)list(screening_id=one(r$screening_id),
    study=one(r$study_id),decision=one(r$author_final_decision),note=one(r$author_notes))))
}
web_study_note_included <- function(packet)
  Filter(function(r)identical(r$decision,"Include") && nzchar(r$study),web_study_note_rows(packet))
web_study_note <- function(packet,screening_id) {
  hit<-Filter(function(r)identical(r$screening_id,as.character(screening_id %||b2% "")),web_study_note_rows(packet))
  if(length(hit)==1L && nzchar(hit[[1L]]$note))hit[[1L]] else NULL
}
# One note -> sentences, each a vector of clauses. Abbreviations and decimals
# do not end a sentence.
web_study_note_sentences <- function(note) {
  hold<-"\u0001"
  s<-gsub("(?i)\\b(al|vs|figs?|no|nos|e\\.g|i\\.e|approx|suppl|ca|dr|st)\\.(?=\\s)",paste0("\\1",hold),note,perl=TRUE)
  s<-gsub("(?i)\\b(e|i)\\.(g|e)(?=\\.|\u0001)",paste0("\\1",hold,"\\2"),s,perl=TRUE)
  out<-trimws(unlist(strsplit(s,"(?<=[.!?])\\s+|[\r\n]+",perl=TRUE)))
  out<-gsub(hold,".",out[nzchar(out)],fixed=TRUE)
  lapply(out,function(v){v<-trimws(strsplit(v,";\\s*",perl=TRUE)[[1L]]);v[nzchar(v)]})
}
web_study_name_pattern <- function(study) {
  words<-strsplit(trimws(study),"\\s+")[[1L]]
  words<-gsub("([][{}()+*^$|\\\\?.])","\\\\\\1",words,perl=TRUE)
  paste0("(?i)(?<![\\p{L}\\p{N}])",paste(words,collapse="[\\s,]+(?:et al\\.?[\\s,]*)?\\(?"),"(?![\\p{L}\\p{N}])")
}
web_study_has <- function(text,pattern)grepl(pattern,text,perl=TRUE)
web_study_clause_kinds <- function(clause) {
  has<-function(p)web_study_has(clause,paste0("(?i)",p))
  sens<-has("sensitivity analys|\ubbfc\uac10\ub3c4")
  c(if((has("\\boverlap")||has("\uacb9\uce58|\uacb9\uce68|\uacb9\uce69|\uc911\ubcf5")) &&
      !has("\\b(no|not|without|non)\\b[^,]{0,20}overlap|confidence|interval|\\bCIs?\\b|\uacb9\uce58\uc9c0 \uc54a|\uc911\ubcf5 ?(\uc5c6|\uc544\ub2c8)"))"OVERLAP",
    # "Authors report ... in a sensitivity analysis" describes the paper.
    if(sens && !has("\\b(authors?|study|paper|article|they)\\s+(\\w+\\s+)?(report(s|ed)?|performed|conducted|present(s|ed)?|did|ran|included)\\b") &&
      !has("\\b(no|not|without)\\b[^,]{0,20}sensitivity analys") &&
      has("perform|conduct|\\brun\\b|exclud|without|omit|\\bplan|needed|require|recommend|\\buse in|with an? sensitivity|\ubbfc\uac10\ub3c4"))"SENSITIVITY",
    if(has("protocol deviation|deviat\\w* from (the )?(review )?protocol|(\uacc4\ud68d\uc11c|\ud504\ub85c\ud1a0\ucf5c).{0,20}(\ub2e4\ub974|\ub2e4\ub984|\ubc97\uc5b4)") &&
      !has("\\b(no|not|without)\\b[^,]{0,12}(protocol )?deviat"))"DEVIATION",
    if(has("clarify with|\\b(contact|ask|e-?mail|write to|query)\\b[^,]{0,20}\\bauthors?\\b|(obtain|request) (these|this|the|those|missing|additional)\\b[^,]{0,25}\\b(data|information|results?)|\uc800\uc790.{0,12}(\ubb38\uc758|\uc5f0\ub77d|\uc694\uccad)"))"AUTHOR_QUERY",
    if(has("align (the )?(effect )?direction|(check|verify|confirm)[^,]{0,25}before pooling|(appear|seem)s? to be (swapped|mislabel|reversed)|\ubc29\ud5a5.{0,12}(\ub9de\ucd94|\ud655\uc778|\ud1b5\uc77c)"))"CHECK")
}
web_study_key <- function(kind,studies,clause="")substr(digest::digest(enc2utf8(paste(c(kind,sort(studies),
  tolower(gsub("\\s+"," ",trimws(clause)))),collapse="|")),algo="sha256",serialize=FALSE),1L,32L)
# First wording offered for a protocol deviation; the researcher confirms it.
web_study_deviation_text <- function(study,clauses,i) {
  clean<-function(v)sub("[.\\s]+$","",trimws(v),perl=TRUE)
  after<-if(grepl("deviation[^:]{0,20}:\\s*\\S",clauses[i],perl=TRUE,ignore.case=TRUE))
    sub("(?i)^.*?deviation[^:]{0,20}:\\s*","",clauses[i],perl=TRUE) else ""
  other<-clauses[-i]
  other<-other[!vapply(other,function(v)length(web_study_clause_kinds(v))>0L,logical(1))]
  what<-if(nzchar(after))after else paste(vapply(other,clean,character(1)),collapse="; ")
  paste0(study," was included as a protocol deviation",if(nzchar(what))paste0(": ",clean(what)),".")
}
# Follow-ups found in the notes of the included studies.
web_study_note_items <- function(packet) {
  rows<-web_study_note_included(packet)
  names_all<-unique(vapply(rows,`[[`,character(1),"study"))
  items<-list()
  add<-function(kind,studies,clause,text,suggested="",pair_only=FALSE) {
    key<-web_study_key(kind,studies,if(pair_only)"" else clause)
    if(is.null(items[[key]]))items[[key]]<<-list(key=key,kind=kind,studies=as.list(sort(studies)),
      note=text,suggested=suggested,origin="NOTE")
  }
  for(r in rows)for(clauses in web_study_note_sentences(r$note))for(i in seq_along(clauses)) {
    clause<-clauses[i]
    for(kind in web_study_clause_kinds(clause)) {
      if(identical(kind,"OVERLAP")) {
        # The partner may be named elsewhere in the same sentence.
        for(scope in list(clause,paste(clauses,collapse="; "))) {
          other<-Filter(function(s)!identical(s,r$study) && web_study_has(scope,web_study_name_pattern(s)),names_all)
          if(length(other))break
        }
        for(s in other)add(kind,c(r$study,s),clause,paste(clauses,collapse="; "),pair_only=TRUE)
      } else add(kind,r$study,clause,paste(clauses,collapse="; "),
        if(identical(kind,"DEVIATION"))web_study_deviation_text(r$study,clauses,i) else "")
    }
  }
  unname(items)
}
web_study_events <- function(con,project_id,event) {
  d<-web_query(con,paste("SELECT object_id,actor_id,detail_json,created_at FROM audit_events",
    "WHERE project_id=?p AND event_type=?e ORDER BY created_at",
    if(inherits(con,"SQLiteConnection"))",rowid"),p=project_id,e=event)
  lapply(seq_len(nrow(d)),function(i)c(web_parse(d$detail_json[i]),list(key=d$object_id[i],by=d$actor_id[i],at=d$created_at[i])))
}
web_study_items <- function(con,project_id,packet) {
  items<-web_study_note_items(packet)
  studies<-unique(vapply(web_study_note_included(packet),`[[`,character(1),"study"))
  if(!length(studies))return(list())
  have<-vapply(items,`[[`,character(1),"key")
  # A follow-up added by hand stays while its studies are still included.
  for(a in web_study_events(con,project_id,"STUDY_FOLLOWUP_ADDED"))
    if(!a$key %in% have && all(unlist(a$studies) %in% studies)) {
      items[[length(items)+1L]]<-list(key=a$key,kind=a$kind,studies=a$studies,note=a$note,
        suggested=a$suggested %||b2% "",origin="ADDED")
      have<-c(have,a$key)
    }
  items[order(match(vapply(items,`[[`,character(1),"kind"),web_study_kinds()))]
}
web_study_answers <- function(con,project_id) {
  out<-list()
  for(a in web_study_events(con,project_id,"STUDY_FOLLOWUP_SAVED"))out[[a$key]]<-a
  out
}
# Two included studies that share patients, minus pairs the researcher cleared.
web_study_overlap_pairs <- function(con,project_id,packet,items=web_study_items(con,project_id,packet)) {
  items<-Filter(function(i)identical(i$kind,"OVERLAP"),items)
  if(!length(items))return(list())
  answers<-web_study_answers(con,project_id)
  lapply(Filter(function(i)!identical(answers[[i$key]]$status,"NOT_NEEDED"),items),function(i)unlist(i$studies))
}
web_study_of_reports <- function(packet,report_ids) {
  rows<-web_study_note_rows(packet)
  ids<-vapply(rows,`[[`,character(1),"screening_id")
  hit<-match(unlist(report_ids,use.names=FALSE),ids)
  unique(vapply(rows[hit[!is.na(hit)]],`[[`,character(1),"study"))
}
web_study_overlap_assert <- function(con,project_id,packet,report_ids) {
  studies<-web_study_of_reports(packet,report_ids)
  for(p in web_study_overlap_pairs(con,project_id,packet))
    web_assert(!all(p %in% studies),paste0(p[1L]," and ",p[2L],
      " share patients, so they cannot be combined in one analysis. Leave one of them out."),"USER_ACTION_REQUIRED")
  invisible(TRUE)
}
# Approved analyses of this study data: role and reports of each.
web_study_analyses <- function(con,settings,actor,project_id,evidence_version,ids=NULL) {
  pair<-web_query(con,paste("SELECT version_id FROM analysis_versions WHERE project_id=?p",
    "AND evidence_version_id=?e AND stage='APPROVED'"),p=project_id,e=evidence_version)$version_id
  net<-web_query(con,paste("SELECT version_id FROM nma_versions WHERE project_id=?p",
    "AND evidence_version_id=?e AND stage='APPROVED'"),p=project_id,e=evidence_version)$version_id
  if(!is.null(ids)) {pair<-intersect(pair,ids);net<-intersect(net,ids)}
  one<-function(v,packet)list(id=v,role=packet$plan$role %||b2% "NETWORK",parent=packet$plan$parent_version %||b2% "",
    reports=as.character(unlist(packet$plan$report_ids)))
  out<-c(lapply(pair,function(v)one(v,web_c1_context(con,settings,actor,project_id,v)$packet)),
    lapply(net,function(v)one(v,web_nma_context(con,settings,actor,project_id,v)$packet)))
  stats::setNames(out,c(pair,net))
}
# Done only when an approved sensitivity analysis left the study out of a main
# analysis that contained it. Nobody can mark this by hand.
web_study_sensitivity_done <- function(packet,studies,analyses) {
  any(vapply(analyses,function(a) {
    parent<-analyses[[a$parent]]
    identical(a$role,"SENSITIVITY") && nzchar(a$parent) && !is.null(parent) &&
      all(unlist(studies) %in% web_study_of_reports(packet,parent$reports)) &&
      !any(unlist(studies) %in% web_study_of_reports(packet,a$reports))
  },logical(1)))
}
web_study_state <- function(con,project_id,packet,analyses=list()) {
  items<-web_study_items(con,project_id,packet);answers<-web_study_answers(con,project_id)
  lapply(items,function(i) {
    a<-answers[[i$key]]
    i$status<-a$status %||b2% "OPEN";i$text<-a$text %||b2% "";i$at<-a$at %||b2% ""
    if(identical(i$kind,"SENSITIVITY") && web_study_sensitivity_done(packet,i$studies,analyses)) {
      i$status<-"DONE";i$text<-"";i$at<-""
    }
    if(identical(i$kind,"OVERLAP") && identical(i$status,"OPEN"))i$status<-"ENFORCED"
    i$settled<-!identical(i$status,"OPEN")
    i
  })
}
web_study_statuses <- function(kind)switch(kind,OVERLAP="NOT_NEEDED",SENSITIVITY=c("NOT_DONE","NOT_NEEDED"),
  DEVIATION=c("DONE","NOT_NEEDED"),AUTHOR_QUERY=c("DONE","NOT_DONE","NOT_NEEDED"),CHECK=c("DONE","NOT_NEEDED"),character())
# Is the text of this answer printed in the manuscript?
web_study_printed <- function(kind,status)(kind %in% c("DEVIATION","AUTHOR_QUERY") && identical(status,"DONE")) ||
  (kind %in% c("SENSITIVITY","AUTHOR_QUERY") && identical(status,"NOT_DONE"))
web_study_clean_text <- function(kind,status,text) {
  web_assert(is.character(text) && length(text)==1L && !is.na(text) && nchar(text)<=600L,"Keep the text to 600 characters or fewer.")
  text<-trimws(gsub("\\s+"," ",enc2utf8(text)))
  web_assert(nchar(text)>=10L,"Write the reason or the sentence first (at least 10 characters).","USER_ACTION_REQUIRED")
  if(!web_study_printed(kind,status))return(text)
  web_assert(!grepl("[\u1100-\u11ff\u3130-\u318f\uac00-\ud7a3]",text,perl=TRUE),
    "Write this text in English, because it is printed in the manuscript.","USER_ACTION_REQUIRED")
  web_assert(!grepl("[][{}<>|#*`\\\\]|https?:|TODO|AUTHOR REQUIRED",text,perl=TRUE),
    "Use plain sentences without brackets, links or markup.","USER_ACTION_REQUIRED")
  # Analyses are described from their approved results only.
  if(!identical(kind,"SENSITIVITY") || !identical(status,"NOT_DONE"))
    web_assert(!grepl("sensitivity analys",text,ignore.case=TRUE),
      "Leave sensitivity analyses out of this text. They are reported from your approved analyses.","USER_ACTION_REQUIRED")
  if(identical(status,"NOT_DONE"))
    web_assert(!grepl("\\b(was|were|has been|have been) (also |then |subsequently |successfully )?(performed|conducted|done|carried out|obtained|completed)\\b",
      text,ignore.case=TRUE,perl=TRUE),"This was marked as not done, so the reason cannot say that it was done.","USER_ACTION_REQUIRED")
  text<-paste0(toupper(substr(text,1L,1L)),substring(text,2L))
  if(!grepl("[.!?]$",text))text<-paste0(text,".")
  text
}
web_study_evidence_version <- function(con,project_id,version_id) {
  for(t in c("analysis_versions","nma_versions","manuscript_versions")) {
    d<-web_query(con,paste0("SELECT evidence_version_id FROM ",t," WHERE project_id=?p AND version_id=?v"),p=project_id,v=version_id)
    if(nrow(d)==1L)return(d$evidence_version_id)
  }
  version_id
}
web_study_followup_view <- function(con,settings,actor,project_id,version_id) {
  web_authorize(con,actor,project_id)
  evidence<-web_study_evidence_version(con,project_id,version_id)
  packet<-web_b2_context(con,settings,actor,project_id,evidence)$packet
  analyses<-web_study_analyses(con,settings,actor,project_id,evidence)
  items<-web_study_state(con,project_id,packet,analyses)
  manuscript<-web_query(con,"SELECT version_id FROM manuscript_versions WHERE project_id=?p AND version_id=?v",p=project_id,v=version_id)
  changed<-nrow(manuscript)==1L && tryCatch(web_study_followups_changed(con,settings,actor,project_id,
    web_c2_context(con,settings,actor,project_id,version_id)$packet,packet),error=function(e)FALSE)
  list(evidence_version=evidence,items=items,open=sum(!vapply(items,`[[`,logical(1),"settled")),
    changed=changed,
    studies=as.list(unique(vapply(web_study_note_included(packet),`[[`,character(1),"study"))),
    notes=lapply(Filter(function(r)nzchar(r$note),web_study_note_included(packet)),`[`,c("study","note")))
}
web_study_followup_save <- function(con,settings,actor,project_id,version_id,key,status,text) {
  p<-web_authorize(con,actor,project_id)
  evidence<-web_study_evidence_version(con,project_id,version_id)
  packet<-web_b2_context(con,settings,actor,project_id,evidence)$packet
  items<-web_study_state(con,project_id,packet,web_study_analyses(con,settings,actor,project_id,evidence))
  hit<-Filter(function(i)identical(i$key,key),items)
  web_assert(length(hit)==1L,"This follow-up changed. Reload the page and try again.","STALE_UPSTREAM_VERSION")
  i<-hit[[1L]]
  web_assert(!(identical(i$kind,"SENSITIVITY") && identical(i$status,"DONE")),
    "This sensitivity analysis is already done and approved.")
  web_assert(is.character(status) && length(status)==1L && status %in% c("OPEN",web_study_statuses(i$kind)),
    if(identical(i$kind,"SENSITIVITY"))"A sensitivity analysis is marked as done by itself when you approve its result." else
      "Choose what happened with this follow-up.","USER_ACTION_REQUIRED")
  text<-if(identical(status,"OPEN"))"" else web_study_clean_text(i$kind,status,text)
  if(nzchar(text))web_no_secrets(text,settings$engine_root)
  web_audit(con,p,"STUDY_FOLLOWUP_SAVED",i$key,actor,list(status=status,text=text,kind=i$kind,studies=i$studies,
    note=i$note,evidence_version=evidence))
  list(key=i$key,status=status)
}
web_study_followup_add <- function(con,settings,actor,project_id,version_id,kind,studies,note) {
  p<-web_authorize(con,actor,project_id)
  evidence<-web_study_evidence_version(con,project_id,version_id)
  packet<-web_b2_context(con,settings,actor,project_id,evidence)$packet
  web_assert(is.character(kind) && length(kind)==1L && kind %in% web_study_kinds(),"Choose the kind of follow-up.","USER_ACTION_REQUIRED")
  studies<-unique(as.character(unlist(studies)))
  known<-vapply(web_study_note_included(packet),`[[`,character(1),"study")
  web_assert(length(studies)>0L && all(studies %in% known),"Choose the study this follow-up belongs to.","USER_ACTION_REQUIRED")
  web_assert(length(studies)==if(identical(kind,"OVERLAP"))2L else 1L,
    if(identical(kind,"OVERLAP"))"Choose the two studies that share patients." else "Choose one study.","USER_ACTION_REQUIRED")
  web_assert(is.character(note) && length(note)==1L && !is.na(note) && nchar(note)<=600L && nchar(trimws(note))>=5L,
    "Describe the follow-up in 5 to 600 characters.","USER_ACTION_REQUIRED")
  note<-trimws(gsub("\\s+"," ",enc2utf8(note)));web_no_secrets(note,settings$engine_root)
  key<-web_study_key(kind,studies,if(identical(kind,"OVERLAP"))"" else note)
  web_assert(!key %in% vapply(web_study_items(con,project_id,packet),`[[`,character(1),"key"),"This follow-up is already in the list.")
  web_audit(con,p,"STUDY_FOLLOWUP_ADDED",key,actor,list(kind=kind,studies=as.list(sort(studies)),note=note,
    suggested=if(identical(kind,"DEVIATION"))paste0(studies," was included as a protocol deviation: ",sub("[.]+$","",note),".") else "",
    evidence_version=evidence))
  list(key=key)
}
# The settled follow-ups a manuscript may print, frozen in its plan. NULL when
# the notes ask for nothing, so other manuscripts are unchanged.
web_study_followups_freeze <- function(con,settings,actor,project_id,evidence_version,packet,ids,require=TRUE) {
  items<-web_study_items(con,project_id,packet)
  if(!length(items))return(NULL)
  analyses<-web_study_analyses(con,settings,actor,project_id,evidence_version,as.character(unlist(ids,use.names=FALSE)))
  state<-web_study_state(con,project_id,packet,analyses)
  if(require) {
    open<-Filter(function(i)!i$settled,state)
    web_assert(!length(open),paste0("Settle the follow-ups from your study notes first: ",
      paste(unique(vapply(open,function(i)paste(unlist(i$studies),collapse=" and "),character(1))),collapse=", "),
      ". They are listed on this page."),"USER_ACTION_REQUIRED")
    for(a in analyses)web_study_overlap_assert(con,project_id,packet,a$reports)
  }
  unname(lapply(Filter(function(i)!i$status %in% c("OPEN","NOT_NEEDED") && !identical(i$kind,"CHECK"),state),
    function(i)i[c("key","kind","studies","status","text")]))
}
web_study_followups_changed <- function(con,settings,actor,project_id,x,packet) {
  now<-web_study_followups_freeze(con,settings,actor,project_id,x$evidence_version,packet,
    c(x$spec$analyses,x$spec$networks),require=FALSE)
  old<-x$source$study_followups
  if(!length(now) && !length(old))return(FALSE)
  !identical(web_c2_hash(now),web_c2_hash(old))
}
# Fixed sentences for Methods. Only the confirmed text is the researcher's.
web_study_methods_records <- function(followups) {
  out<-lapply(followups,function(i) {
    who<-paste(unlist(i$studies),collapse=" and ");text<-web_stat_text(i$text)
    switch(paste(i$kind,i$status),
      "OVERLAP ENFORCED"=paste0(who," included overlapping patients and were not pooled in the same analysis."),
      "DEVIATION DONE"=text,
      "SENSITIVITY DONE"=paste0("A sensitivity analysis was performed without ",who,"."),
      "SENSITIVITY NOT_DONE"=paste0("A sensitivity analysis without ",who," was considered but was not performed. ",text),
      "AUTHOR_QUERY DONE"=text,
      "AUTHOR_QUERY NOT_DONE"=paste0("Additional information on ",who," was not obtained from the study authors. ",text),
      "")
  })
  keep<-vapply(out,nzchar,logical(1))
  Map(function(i,text)list(key=i$key,text=text),followups[keep],out[keep])
}
# One closing sentence for the limitations; no numbers and no study names.
web_study_limitations <- function(followups) {
  has<-function(kind,status)any(vapply(followups,function(i)identical(i$kind,kind) && identical(i$status,status),logical(1)))
  parts<-c(if(has("OVERLAP","ENFORCED"))"some included studies shared patients and could not be pooled together",
    if(has("DEVIATION","DONE"))"some included studies departed from the criteria of the protocol",
    if(has("SENSITIVITY","NOT_DONE"))"not every sensitivity analysis that was considered could be performed",
    if(has("AUTHOR_QUERY","NOT_DONE"))"some information missing from the reports could not be obtained from the study authors")
  if(!length(parts))return("")
  n<-length(parts)
  paste0("In addition, ",if(n==1L)parts else paste0(paste(parts[-n],collapse=", "),", and ",parts[n]),".")
}
