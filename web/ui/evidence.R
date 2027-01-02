# Plain labels for the diagnostic accuracy (2x2) and Kaplan-Meier fields; other fields keep
# their field name with spaces.
web_b2_field_label <- function(k) {
  fulltext <- c(author_final_decision = "Your decision", author_final_exclusion_reason = "Reason for exclusion (only if you exclude)",
    author_notes = "Notes (optional)", study_id = "Study ID (for example: Rastogi 2024)", retrieval_status = "Full text")
  if (k %in% names(fulltext)) return(unname(fulltext[[k]]))
  plain<-c(threshold="Threshold (cut-off) of the index test",
    true_positive="People with the condition who tested positive (TP)",
    false_positive="People without the condition who tested positive (FP)",
    false_negative="People with the condition who tested negative (FN)",
    true_negative="People without the condition who tested negative (TN)",
    reported_sensitivity="Sensitivity as reported",
    reported_specificity="Specificity as reported",
    diseased_n="Number with the condition (reference standard)",
    non_diseased_n="Number without the condition (reference standard)",
    km_time_unit="Kaplan-Meier time unit",
    km_y_scale="Kaplan-Meier y-axis, as labelled",
    km_intervention_points="Kaplan-Meier points, intervention curve (time,value; ...)",
    km_comparator_points="Kaplan-Meier points, comparator curve (time,value; ...)",
    km_intervention_at_risk="Numbers at risk, intervention (time,number; ...)",
    km_comparator_at_risk="Numbers at risk, comparator (time,number; ...)",
    km_coordinate_source="Source of the Kaplan-Meier points",
    index_test="Index test", reference_standard="Reference standard",
    target_condition="Target condition")
  base<-sub("^human_verified_","",k)
  if(base %in% names(plain))
    return(if(startsWith(k,"human_verified_"))paste0("Verified: ",plain[[base]]) else plain[[base]])
  gsub("_"," ",k)
}
# Display rows for the search and deduplication counts (stage,count) saved by
# the combine step. Database rows show the database name; the final row (the
# records that go on to screening) is emphasised. NULL when nothing to show.
web_b2_dedup_summary_rows <- function(counts) {
 if(!is.list(counts) || is.null(counts$stage) || is.null(counts$count))return(NULL)
 stage<-as.character(unlist(counts$stage));n<-suppressWarnings(as.integer(unlist(counts$count)))
 if(!length(stage) || length(stage)!=length(n) || anyNA(n))return(NULL)
 db<-startsWith(stage,"Records identified from ")
 fixed<-c("Total records before deduplication"="Total found in all databases",
          "Duplicate records removed"="Duplicates removed",
          "Records after deduplication"="Records to screen (title/abstract)")
 step<-ifelse(db,sub("^Records identified from ","",stage),
              ifelse(stage %in% names(fixed),unname(fixed[stage]),stage))
 data.frame(step=step,records=formatC(n,format="d",big.mark=","),
            emphasis=stage=="Records after deduplication",stringsAsFactors=FALSE)
}
# Pure display summaries for the selected immutable evidence version.
# An AI proposal must never be counted as a human reviewer decision.
web_b2_screening_counts <- function(rows, human_only=FALSE, decision_field="decision") {
 total <- length(rows)
 if(!total)return(c(Total=0L, Human_entries=0L, Include=0L, Exclude=0L,
                    Uncertain=0L, Other=0L, Pending=0L))
 # Trimmed in one pass: a review has thousands of records.
 actor <- vapply(rows,function(a) {
  v <- a$.actor
  if(is.null(v) || length(v)!=1L || is.na(v))"" else as.character(v)
 },character(1))
 human <- nzchar(trimws(actor))
 decisions <- vapply(rows,function(a) {
  v <- a[[decision_field]]
  if(is.null(v) || !length(v) || is.na(v[[1L]]))return("")
  as.character(v[[1L]])
 },character(1))
 decisions <- tolower(trimws(decisions))
 # Do not infer decisions from proposal-review flags or model predictions.
 selected <- if(isTRUE(human_only))human else rep(TRUE,total)
 actual <- decisions[selected]
 inc <- sum(actual=="include")
 exc <- sum(actual=="exclude")
 unc <- sum(actual %in% c("unclear","uncertain","unsure","awaiting full-text clarification",
                           "needs clarification","pending","maybe"))
 other <- sum(nzchar(actual)) - inc - exc - unc
 pending <- if(isTRUE(human_only))sum(!human | !nzchar(decisions)) else sum(!nzchar(actual))
 c(Total=as.integer(total),Human_entries=as.integer(sum(human)),
   Include=as.integer(inc),Exclude=as.integer(exc),Uncertain=as.integer(unc),
   Other=as.integer(other),Pending=as.integer(pending))
}

web_b2_screening_summary_panel <- function(title,subtitle,values,show_human=FALSE) {
 fields <- if(isTRUE(show_human))
  c("Total","Human_entries","Include","Exclude","Uncertain","Pending","Other") else
  c("Total","Include","Exclude","Uncertain","Pending","Other")
 labels <- c(Total="Records",Human_entries="Human reviewed",Include="Include",
             Exclude="Exclude",Uncertain="Uncertain",Pending="Pending",
             Other="Other decisions")
 shiny::div(style="border:1px solid #d1d5db;border-radius:6px;padding:12px 14px;margin:10px 0 14px;",
  shiny::strong(title),
  shiny::p(style="font-size:0.9em;color:#4b5563;margin:4px 0 10px;",subtitle),
  shiny::div(style="display:flex;flex-wrap:wrap;gap:18px;",
   lapply(fields,function(k) shiny::div(
    shiny::div(style="font-size:0.82em;color:#4b5563;",labels[[k]]),
    shiny::strong(style="font-size:1.28em;",format(values[[k]],big.mark=","))
   ))
  )
 )
}


# Version-lineage resolver. The saved immutable evidence packet records each
# source job in history; a completed job belongs to its SOURCE version, not to
# the new evidence version created by accepting it. Do not query by current
# version alone or fabricate job provenance.
web_b2_ui_saved_job_history <- function(packet,jobs) {
  empty<-data.frame(id=character(),operation=character(),source_version=character(),
                    stringsAsFactors=FALSE)
  if(is.null(packet)||!is.list(packet$history)||!length(packet$history)||
     is.null(jobs)||!is.data.frame(jobs)||!nrow(jobs))return(empty)
  required<-c("id","operation","version_id","state")
  if(!all(required %in% names(jobs)))return(empty)
  result<-list()
  for(h in packet$history){
    if(!is.list(h))next
    id<-as.character(h$job_id %||b2% "")
    op<-as.character(h$operation %||b2% "")
    src<-as.character(h$source_version %||b2% "")
    if(length(id)!=1L||length(op)!=1L||length(src)!=1L||
       anyNA(c(id,op,src))||!nzchar(id)||!nzchar(op)||!nzchar(src))next
    hit<-jobs[!is.na(jobs$id)&jobs$id==id &
      !is.na(jobs$operation)&jobs$operation==op &
      !is.na(jobs$version_id)&jobs$version_id==src &
      !is.na(jobs$state)&jobs$state=="COMPLETE",,drop=FALSE]
    if(nrow(hit)!=1L)next
    result[[length(result)+1L]]<-data.frame(id=id,operation=op,
      source_version=src,stringsAsFactors=FALSE)
  }
  if(!length(result))return(empty)
  ans<-do.call(rbind,result)
  ans[!duplicated(ans$id),,drop=FALSE]
}

web_b2_ui_design_summary <- function(packet) {
  if(is.null(packet)||!identical(packet$stage,"SCREENING")||
     !length(packet$tables$AI_Screening))return(NULL)
  d<-tryCatch(web_b2_study_design_validate(packet,required=TRUE),error=function(e)NULL)
  if(is.null(d)||!length(d$classes))return(NULL)
  counts<-table(factor(d$classes,
    levels=c("COMPARATIVE","NON_COMPARATIVE","UNCLEAR")))
  list(total=length(d$classes),counts=counts)
}

# RC28.8 UX — count the actually persisted final Human decisions and explicit
# policy/AI-only exclusions. Never infer a Human Include from AI recommendations.
web_b2_ui_final_screening_counts <- function(packet) {
 if(is.null(packet)||is.null(packet$screening_excel_review)||
    is.null(packet$tables$Reviewer_2))return(NULL)
 rows<-packet$tables$Reviewer_2
 actor<-vapply(rows,function(r){
  a<-as.character(r$.actor %||b2% "")
  if(length(a)==1L && !is.na(a) && !identical(a,"AI_AGENT_REVIEWER_1"))a else ""
 },character(1))
 actor<-nzchar(trimws(actor))
 decision<-vapply(rows,function(r)as.character(r$decision %||b2% ""),character(1))
 source<-vapply(rows,function(r)as.character(r$.source %||b2% ""),character(1))
 human_include<-sum(actor & decision=="Include")
 human_exclude<-sum(actor & decision=="Exclude")
 policy_only<-sum(!actor & source=="POLICY-ONLY AUTO EXCLUSION" & decision=="Exclude")
 ai_only<-sum(!actor & source=="AI-ONLY AUTO EXCLUSION" & decision=="Exclude")
 pending<-length(rows)-human_include-human_exclude-policy_only-ai_only
 meta<-packet$screening_excel_review
 expected<-c(
  human_include=as.integer(meta$human_include %||b2% -1L),
  human_exclude=as.integer(meta$human_exclude %||b2% -1L),
  ai_only=as.integer(meta$ai_only_exclude_count %||b2% -1L),
  policy_only=as.integer(meta$policy_auto_exclude_count %||b2% -1L))
 actual<-c(human_include=human_include,human_exclude=human_exclude,
           ai_only=ai_only,policy_only=policy_only)
 list(total=length(rows),human_include=human_include,human_exclude=human_exclude,
      ai_only=ai_only,policy_only=policy_only,
      total_include=human_include,total_exclude=human_exclude+policy_only+ai_only,
      human_reviewed=human_include+human_exclude,pending=pending,
      policy=as.character(meta$comparative_option %||b2% "PASS"),
      consistent=isTRUE(all(actual==expected)) && pending==0L)
}

# Labels of the records in the review list. Several outcome rows of one report
# (for example extra comparisons of a multi-arm trial) used to share one
# label; the time point, the numbers and the review state now tell them
# apart, and any label that is still the same gets a running number.
web_b2_ui_row_labels <- function(rows) {
  f<-function(a,k){v<-as.character(a[[k]] %||b2% "");if(length(v)!=1L||is.na(v))"" else trimws(v)}
  pair<-function(a,e,n){x<-f(a,e);y<-f(a,n);if(nzchar(x)&&nzchar(y))paste0(x,"/",y) else ""}
  out<-vapply(rows,function(a){
    name<-f(a,"title");if(!nzchar(name))name<-f(a,"outcome_name")
    if(!nzchar(name))name<-f(a,"domain");if(!nzchar(name))name<-f(a,"question_id")
    if(nchar(name)>70L)name<-paste0(substr(name,1L,67L),"...")
    parts<-c(f(a,"screening_id"),if(nzchar(f(a,"study_id")))paste0("(",f(a,"study_id"),")"),name)
    if(!is.null(a$outcome_name)) {
      tp<-f(a,"human_verified_timepoint");if(!nzchar(tp))tp<-f(a,"timepoint")
      i<-pair(a,"intervention_events","intervention_total");c_<-pair(a,"comparator_events","comparator_total")
      parts<-c(parts,if(nzchar(tp))paste0("| ",tp),if(nzchar(i)&&nzchar(c_))paste0("| ",i," vs ",c_),
        if(!is.null(a$.verified_by))"| verified" else if(!is.null(a$.actor))"| entered" else "| needs entry")
    }
    lab<-paste(parts[nzchar(parts)],collapse=" ")
    if(nzchar(lab)) lab else "Record"
  },character(1))
  seen<-list()
  for(i in seq_along(out)){k<-out[[i]];seen[[k]]<-(seen[[k]] %||b2% 0L)+1L;if(seen[[k]]>1L)out[[i]]<-paste0(k," #",seen[[k]])}
  out
}
# Rows holding every word of the search, in any order and field or in the name
# shown in the list: "Rastogi 2024" finds the author and the year.
web_b2_ui_find_rows <- function(rows, query) {
  words <- strsplit(trimws(tolower(as.character(query %||b2% ""))), "[[:space:]]+")[[1L]]
  words <- words[nzchar(words)]
  if (!length(words) || !length(rows)) return(rows)
  # A first author and a year name one report. A short name such as "Li" is also
  # inside other words, so reports of that author and year come alone.
  year <- grepl("^(19|20)[0-9]{2}$", words)
  if (sum(year) == 1L && any(!year)) {
    name <- paste(words[!year], collapse = " ")
    field <- function(a, k) { v <- as.character(a[[k]] %||b2% ""); if (length(v) != 1L || is.na(v)) "" else trimws(tolower(v)) }
    named <- Filter(function(a) {
      first <- gsub("[,[:space:]]+", " ", sub(";.*$", "", field(a, "authors")))
      (identical(field(a, "year"), words[year]) && startsWith(paste0(first, " "), paste0(name, " "))) ||
        startsWith(field(a, "study_id"), paste(name, words[year]))
    }, rows)
    if (length(named)) return(named)
  }
  Filter(function(a) {
    text <- tolower(paste(unlist(a), collapse = " "))
    all(vapply(words, grepl, logical(1), x = text, fixed = TRUE))
  }, rows)
}
# The result an AI step leaves in a saved version. While it is there the step is
# done; replacing a PDF or changing its inputs removes it and the step reopens.
web_b2_ui_step_done <- function(x, operation) {
  table <- c(recommend_screening = "AI_Screening", recommend_study_design = "AI_Study_Design",
    recommend_eligibility = "AI_Eligibility", recommend_extraction = "AI_outcome_data",
    recommend_risk_of_bias = "AI_Risk_of_Bias")
  if (is.null(x) || length(operation) != 1L || !operation %in% names(table)) return(FALSE)
  # A later stage may still show an earlier stage's result.
  length(x$tables[[table[[operation]]]]) > 0L && identical(unname(web_b2_operations()[[operation]]), as.character(x$stage))
}
# The AI's full-text suggestion for one report, next to the human decision.
web_b2_ui_eligibility_hint <- function(x, a) {
  hit <- Filter(function(r) identical(as.character(r$screening_id), as.character(a$screening_id)), x$tables$AI_Eligibility)
  if (length(hit) != 1L) return(NULL)
  one <- function(k) { v <- trimws(as.character(hit[[1L]][[k]] %||b2% "")); if (is.na(v)) "" else v }
  say <- switch(one("agent_decision"), Include = "Include", Exclude = "Exclude", "The AI left this one to you")
  shiny::div(style = "margin:10px 0;padding:10px 14px;border:1px solid #a6c5e4;border-radius:8px;background:#f1f7fe;max-width:900px;",
    shiny::strong("AI suggestion (not a decision):"), " ", shiny::strong(say),
    if (nzchar(one("agent_exclusion_reason"))) shiny::div(shiny::span("Reason:"), " ", shiny::span(one("agent_exclusion_reason"))),
    shiny::p(style = "margin:6px 0 0;", one("agent_rationale")),
    if (nzchar(one("agent_eligibility_evidence"))) shiny::tags$details(shiny::tags$summary(style = "cursor:pointer;", "Where the AI found this in the PDF"),
      shiny::p(one("agent_eligibility_evidence"))))
}
# Heading of the record-by-record review section, named after what the current
# stage actually asks of the researcher (the section serves every stage).
web_b2_ui_review_heading <- function(stage,by_hand=TRUE) {
  stage<-as.character(stage %||b2% "")
  if(length(stage)!=1L || is.na(stage))stage<-""
  switch(stage,
    SCREENING=list(title="Review single records",
      hint="Screening decisions are made in the selective Human Review Excel above; this section only shows single records."),
    FULLTEXT=list(title="Full-text review: upload PDFs and record decisions",
      hint="Choose a report under Record / result. Its AI suggestion and PDF appear with the decision fields: record Include or Exclude and a Study ID, then save."),
    EXTRACTION=list(title=if(by_hand)"Step 5 — Human Numeric Verification (required for quantitative analysis)" else "Step 3 — Check the numbers against the papers",
      hint="Open this section only when verifying source numbers or correcting an extraction. Pooled analyses still require independent human verification of the numbers."),
    ROB=list(title="Risk of bias: check or change single judgements",
      hint="Use this section to change a single AI judgement or to enter one the AI did not give. The rest can be accepted together above."),
    list(title="Review single records",
      hint="Open this section to look at single records of this evidence version."))
}
# Display-only context control rules. Invalid/non-selected rows never expose actions.
# All actual writes remain guarded by the existing server-side version/stage/actor checks.
web_b2_ui_review_control_visibility <- function(stage,table,has_row=FALSE,
                                                  has_editable_fields=FALSE,
                                                  has_human_entry=FALSE) {
  valid<-isTRUE(has_row) && is.character(stage) && length(stage)==1L &&
    !is.na(stage) && is.character(table) && length(table)==1L && !is.na(table)
  proposal_stage<-if(valid && startsWith(table,"AI_")) {
    if(table %in% c("AI_Screening","AI_Study_Design"))"SCREENING"
    else if(identical(table,"AI_Eligibility"))"FULLTEXT"
    else if(identical(table,"AI_Risk_of_Bias"))"ROB"
    else "EXTRACTION"
  } else ""
  # Only the current canonical stage may expose a Human save button.
  save_stage<-switch(table,
    Author_Final_Review="FULLTEXT",
    Target_Study_Verification="EXTRACTION",
    Target_Outcome_Verification="EXTRACTION",
    Audit_Checks="EXTRACTION",
    Signalling_Questions="ROB",
    Domain_Review="ROB",
    Overall_Review="ROB",
    "")
  list(
    proposal=valid && nzchar(proposal_stage) && identical(stage,proposal_stage),
    add_outcome=valid && identical(stage,"EXTRACTION") &&
      identical(table,"Target_Outcome_Verification"),
    save=valid && isTRUE(has_editable_fields) && nzchar(save_stage) &&
      identical(stage,save_stage),
    verify=valid && identical(stage,"EXTRACTION") &&
      table %in% c("Target_Study_Verification","Target_Outcome_Verification") &&
      isTRUE(has_human_entry),
    pdf=valid && identical(stage,"FULLTEXT") &&
      identical(table,"Author_Final_Review")
  )
}

# After PDF intake, restore the Full-text section and the same report if it
# still exists in the newly saved immutable packet. Never infer a study ID.
web_b2_ui_pdf_restore_target <- function(stage,tables,row_id) {
 if(!identical(stage,"FULLTEXT") || is.null(tables) ||
    is.null(tables$Author_Final_Review))return(NULL)
 rows<-tables$Author_Final_Review
 ids<-vapply(rows,function(a)as.character(a$.row_id %||b2% ""),character(1))
 requested<-as.character(row_id %||b2% "")
 valid<-length(requested)==1L && !is.na(requested) &&
   nzchar(requested) && requested %in% ids
 list(table="Author_Final_Review",row_id=if(valid)requested else NULL)
}

# Return to the exact editable row after a human revision. Saved Human entries
# remain editable on FULLTEXT/EXTRACTION/ROB until their respective finalization.
# Never infer fields, permissions or a Study ID from an earlier Evidence Version.
web_b2_ui_human_edit_restore_target <- function(stage,tables,table,row_id) {
 stage_map<-c(Author_Final_Review="FULLTEXT",
  Target_Study_Verification="EXTRACTION",Target_Outcome_Verification="EXTRACTION",
  Audit_Checks="EXTRACTION",Signalling_Questions="ROB",Domain_Review="ROB",Overall_Review="ROB")
 t<-as.character(table %||b2% "")
 if(length(t)!=1L||is.na(t)||!nzchar(t)||!t %in% names(stage_map)||
    !identical(stage,unname(stage_map[[t]]))||is.null(tables[[t]]))return(NULL)
 ids<-vapply(tables[[t]],function(a)as.character(a$.row_id %||b2% ""),character(1))
 rid<-as.character(row_id %||b2% "")
 if(length(rid)!=1L||is.na(rid)||!nzchar(rid)||!rid %in% ids)return(NULL)
 list(table=t,row_id=rid)
}

# Restore the ONE newly created outcome row after immutable-version creation.
# Identity comes only from an exact set difference of saved row IDs. Never
# select an outcome by position or infer outcome equivalence from its label.
web_b2_ui_new_outcome_restore_target <- function(stage,tables,previous_ids,
                                                  source_row_id,source_screening_id) {
 if(!identical(stage,"EXTRACTION") || !is.list(tables) ||
    !is.list(tables$Target_Outcome_Verification))return(NULL)
 old<-as.character(previous_ids)
 old_source<-as.character(source_row_id %||b2% "")
 sid<-as.character(source_screening_id %||b2% "")
 if(!length(old)||anyNA(old)||any(!nzchar(old))||anyDuplicated(old) ||
    length(old_source)!=1L||is.na(old_source)||!old_source %in% old ||
    length(sid)!=1L||is.na(sid)||!nzchar(sid))return(NULL)
 rows<-tables$Target_Outcome_Verification
 ids<-vapply(rows,function(a)as.character(a$.row_id %||b2% ""),character(1))
 if(anyNA(ids)||any(!nzchar(ids))||anyDuplicated(ids) ||
    length(ids)!=length(old)+1L || !all(old %in% ids))return(NULL)
 added<-setdiff(ids,old)
 if(length(added)!=1L)return(NULL)
 row<-rows[[match(added,ids)]]
 if(!identical(row$screening_id,sid))return(NULL)
 list(table="Target_Outcome_Verification",row_id=added)
}

# RC28.10 — display-only bridge from existing canonical R/25 AI output to
# draft Human study-characteristics fields. This NEVER writes an Evidence
# Version, asserts Human approval, or substitutes for R/25B / R/26.
web_b2_ui_ai_study_draft <- function(packet, human_row, editable_fields) {
  if(is.null(packet) || !identical(packet$stage,"EXTRACTION") ||
     !is.list(human_row) || !is.list(packet$tables) ||
     identical(packet$targeted_verification_source,"CANONICAL_R25B"))return(NULL)
  source_rows<-packet$tables$AI_study_characteristics
  if(is.null(source_rows) || !length(source_rows))return(NULL)
  id<-human_row$screening_id
  if(!is.character(id) || length(id)!=1L || is.na(id) || !nzchar(id))return(NULL)
  matches<-Filter(function(a) {
    is.list(a) && identical(a$screening_id,id) &&
      identical(a$.source,"AI RECOMMENDATION")
  },source_rows)
  # A unique exact screening-ID match is mandatory. Never select first-by-order.
  if(length(matches)!=1L)return(NULL)
  ai<-matches[[1L]]
  a_sid<-as.character(ai$study_id %||b2% "")
  h_sid<-as.character(human_row$study_id %||b2% "")
  if(length(a_sid)!=1L || length(h_sid)!=1L || is.na(a_sid) || is.na(h_sid) ||
     (nzchar(a_sid) && nzchar(h_sid) && !identical(a_sid,h_sid)))return(NULL)
  permitted<-setdiff(unique(as.character(editable_fields)),
    c("source_location","source_evidence","verification_status","verifier",
      "verified_at","study_id","screening_id"))
  permitted<-permitted[!is.na(permitted) & nzchar(permitted)]
  fields<-intersect(permitted,names(ai))
  values<-list()
  for(k in fields){
    v<-ai[[k]]
    if(is.character(v) && length(v)==1L && !is.na(v) &&
       nzchar(trimws(v)) && nchar(v)<=20000L)values[[k]]<-v
  }
  if(!length(values))return(NULL)
  list(screening_id=id,values=values)
}

# RC28.16 — conservative display-only flag, never a clinical endpoint parser.
# A conjunction might describe a valid composite endpoint; only the researcher
# can determine whether a numerical result applies to that exact endpoint.
web_b2_ui_outcome_label_needs_disambiguation <- function(label) {
  if(!is.character(label)||length(label)!=1L||is.na(label)||!nzchar(trimws(label)))
    return(FALSE)
  segments<-strsplit(label,"\\s*;\\s*",perl=TRUE)[[1L]]
  numbered<-gregexpr("(?:^|;\\s*)[0-9]+\\s*[.)]",label,perl=TRUE)[[1L]]
  length(segments)>=2L || sum(numbered>=0L)>=2L ||
    grepl("\\b(and|or)\\b|[&]",label,perl=TRUE,ignore.case=TRUE)
}

# Topic-independent, read-only candidate selection from a SAVED R/25 result.
# No clinical synonym inference or row-order matching. A different/compound
# label requires human selection of EACH individual field after PDF inspection.
# In R/25B mode, original Agent values are read-only; proposals may populate
# matching human_verified_* draft fields, never the protected Agent columns.
web_b2_ui_ai_outcome_drafts <- function(packet,human_row,editable_fields) {
  if(is.null(packet)||!identical(packet$stage,"EXTRACTION")||
     !is.list(human_row)||!is.list(packet$tables))return(NULL)
  sid<-as.character(human_row$screening_id %||b2% "")
  outcome<-as.character(human_row$outcome_name %||b2% "")
  if(length(sid)!=1L||is.na(sid)||!nzchar(trimws(sid))||
     length(outcome)!=1L||is.na(outcome)||!nzchar(trimws(outcome)))return(NULL)
  source_rows<-packet$tables$AI_outcome_data
  if(!is.list(source_rows)||!length(source_rows))return(NULL)
  matches<-Filter(function(a) {
    is.list(a)&&identical(a$screening_id,sid)&&
      identical(a$.source,"AI RECOMMENDATION")
  },source_rows)
  hs<-as.character(human_row$study_id %||b2% "")
  matches<-Filter(function(a) {
    asid<-as.character(a$study_id %||b2% "")
    length(asid)==1L&&!is.na(asid)&&
      (length(hs)!=1L||is.na(hs)||!nzchar(hs)||!nzchar(asid)||identical(asid,hs))
  },matches)
  if(!length(matches))return(NULL)
  ids<-vapply(matches,function(a)as.character(a$.row_id %||b2% ""),character(1))
  if(anyNA(ids)||any(!nzchar(ids))||anyDuplicated(ids))return(NULL)

  protected<-c("screening_id","study_id","outcome_row_id","outcome_name",
    "verification_status","verifier","verified_at","value_status",
    "analysis_group","meta_analysis_role","parent_analysis_group",
    "human_include_in_planned_analysis","raw_value","transformation_rule",
    "corrected_value_notes")
  permitted<-setdiff(unique(as.character(editable_fields)),protected)
  permitted<-permitted[!is.na(permitted)&nzchar(permitted)&
    !startsWith(permitted,".")]
  # Never copy human judgments from the AI source, even when names happen to match.
  mapping<-function(source_key) {
    if(source_key %in% protected||startsWith(source_key,".")||
       startsWith(source_key,"human_")||startsWith(source_key,"final_"))return("")
    if(source_key %in% permitted)return(source_key)
    h<-paste0("human_verified_",source_key)
    if(h %in% permitted)return(h)
    ""
  }
  candidates<-lapply(seq_along(matches),function(i) {
    a<-matches[[i]];values<-list()
    for(k in names(a)) {
      target<-mapping(k)
      if(!nzchar(target))next
      v<-a[[k]]
      if(is.character(v)&&length(v)==1L&&!is.na(v)&&
         nzchar(trimws(v))&&nchar(v)<=20000L)values[[target]]<-v
    }
    label<-as.character(a$outcome_name %||b2% "")
    if(length(label)!=1L||is.na(label))label<-""
    exact<-identical(label,outcome)
    manual<-!exact||web_b2_ui_outcome_label_needs_disambiguation(label)||
      web_b2_ui_outcome_label_needs_disambiguation(outcome)
    short<-function(k) {
      v<-as.character(a[[k]] %||b2% "")
      if(length(v)!=1L||is.na(v)||!nzchar(trimws(v)))"not specified" else
        substr(gsub("[\r\n]+"," ",v),1L,70L)
    }
    display<-paste0(if(exact)"Exact label" else "Different label / manual mapping",
      " | ",if(nzchar(label))substr(label,1L,95L) else "(no AI outcome name)",
      " | ",short("timepoint")," | ",short("data_type"),
      " | source ",substr(ids[[i]],1L,10L),
      " | ",length(values)," proposal fields")
    list(id=ids[[i]],label=display,source_outcome_name=label,
      exact_label=exact,requires_manual=manual,values=values)
  })
  names(candidates)<-ids
  exact_first<-order(!vapply(candidates,function(z)isTRUE(z$exact_label),logical(1)))
  candidates<-candidates[exact_first]
  # Every candidate-specific field is explicitly cleared before each load;
  # values for unselected or empty fields cannot leak between outcomes.
  clear_fields<-unique(unlist(lapply(candidates,function(z)names(z$values)),use.names=FALSE))
  list(screening_id=sid,outcome_name=outcome,candidates=candidates,
       clear_fields=clear_fields)
}

# Researcher-facing read-only explanation when a draft-import selection is hidden.
# Never infer clinical outcome equivalence; mismatched labels cannot be silently
# treated as the same outcome. No version writes or remote calls.
web_b2_ui_outcome_visibility <- function(packet,human_row) {
 if(is.null(packet)||!identical(packet$stage,"EXTRACTION")||
    !is.list(human_row)||!is.list(packet$tables))return(NULL)
 sid<-as.character(human_row$screening_id %||b2% "")
 outcome<-as.character(human_row$outcome_name %||b2% "")
 if(length(sid)!=1L||is.na(sid)||!nzchar(sid))return(NULL)
 rows<-packet$tables$AI_outcome_data %||b2% list()
 if(!is.list(rows)||!length(rows))return(list(
   message="This saved version has no AI outcome rows. Check the AI-extracted outcomes section or the saved extraction files.",labels=character()))
 study_rows<-Filter(function(a)is.list(a)&&identical(a$screening_id,sid),rows)
 if(!length(study_rows))return(list(
   message="There are no saved AI outcome rows for this report. The study characteristics may have been extracted even if outcome values were not.",labels=character()))
 values<-unique(vapply(study_rows,function(a){
   v<-as.character(a$outcome_name %||b2% "")
   if(length(v)!=1L||is.na(v)||!nzchar(trimws(v)))"(no outcome label)" else v
 },character(1)))
 exact<-Filter(function(a)identical(a$outcome_name,outcome),study_rows)
 if(length(exact))return(list(
   message="Saved AI rows exist for this outcome, but they did not pass the import checks. Review the source extraction before importing.",labels=values))
 list(message="AI outcome rows exist for this report, but the outcome names differ from this Human review row. For safety, values were not copied into a different outcome. Compare the labels below in the AI-extracted outcomes review section.",labels=values)
}

# Human review UI; labels describe decisions, never engine script numbers.
# The stages of Screening & Evidence in workflow order, and where the selected
# version stands: the one thing to do now. Used by the step guide at the top
# of the page and the next step at its end.
web_b2_ui_stage_steps <- c("Start from the checked database files", "Combine records and remove duplicates",
  "Title/abstract screening", "Full-text eligibility", "Data extraction and verification",
  "Risk of bias", "Approved evidence package")
web_b2_ui_gate_labels <- c(b2_protocol = "Approve screening start", b2_screening = "Approve title/abstract screening",
  b2_inclusion = "Approve final included studies", b2_extraction = "Approve verified data extraction",
  b2_rob = "Approve risk-of-bias assessment")
# What full-text review still needs from the reviewer: "find" or "pdf" (a
# report has no PDF and no decision; before or after the free PDF search), "decision" (a report lacks Include/Exclude or its Study
# ID, the same rule as finalization), or "" when every report is settled.
web_b2_ui_fulltext_pending <- function(x) {
  rows <- x$tables$Author_Final_Review
  if (!identical(x$stage, "FULLTEXT") || !length(rows)) return("")
  if (length(web_b2_not_retrieved_candidates(x))) return(if (is.null(x$free_pdf_search)) "find" else "pdf")
  val <- function(a, k) trimws(as.character(a[[k]] %||b2% ""))
  open <- vapply(rows, function(a) !identical(val(a, "retrieval_status"), "Not retrieved") &&
    (is.null(a$.actor) || !nzchar(val(a, "author_final_decision")) || !nzchar(val(a, "study_id"))), logical(1))
  if (!any(open)) "" else if (length(x$tables$AI_Eligibility)) "decision_ai" else "decision"
}
# What data extraction or risk of bias still needs before its approval makes
# sense: the first open step, in page order; "" when it can be approved.
# The order is the engine's (run_universal_srma_workflow.R): R/25 extraction,
# R/25A proposal, R/25B checking table, human verification, R/26. A version where
# the researcher chose the results by hand keeps its own steps.
web_b2_ui_stage_todo <- c(
  extract = "Step B above: choose Extract study and outcome data from full-text PDFs (AI) and click Start (AI cost).",
  studies = "Step 1 below: check the studies and click Save study selection.",
  advice = "Step B above: choose Propose the main analysis and click Start (AI cost).",
  prepare = "Step 2 below: read the proposed main analysis, then click Start this step.",
  verify = "Step 3 below: check each listed study and number against its PDF and verify it.",
  common = "Step 3 below: match the chosen results to common outcomes and save them.",
  plan = "Step 4 below: choose how each outcome is combined and save the plan.",
  numbers = "Step 5 below: check every number against its PDF and verify it.",
  outputs = "Step 4 below: click Generate synthesis outputs again, because the numbers changed.",
  rob = "Judge every risk-of-bias domain and the overall risk of bias of each study below.")
web_b2_ui_stage_pending <- function(x) {
  if (is.null(x)) return("")
  if (identical(x$stage, "ROB")) {
    rows <- c(x$tables$Domain_Review, x$tables$Overall_Review)
    return(if (length(rows) && any(vapply(rows, function(a) is.null(a$.actor), logical(1)))) "rob" else "")
  }
  if (!identical(x$stage, "EXTRACTION")) return("")
  val <- function(a, k) as.character(a[[k]] %||b2% "")
  planned <- Filter(function(a) identical(val(a, "human_include_in_planned_analysis"), "Yes"), x$tables$Target_Outcome_Verification)
  checked <- function(a) nzchar(val(a, ".verified_by")) && val(a, "verification_status") %in% c("Verified", "Corrected")
  # The AI extraction comes first: the later steps offer its numbers for checking.
  if (is.null(x$result_inventory_selection) && !length(planned) && !length(x$tables$AI_outcome_data) &&
      !length(x$tables$AI_study_characteristics)) return("extract")
  if (is.null(x$final_study_selection)) return("studies")
  settled <- function(rows) length(rows) > 0L && all(vapply(rows, checked, logical(1)))
  if (is.null(x$result_inventory_selection)) {
    if (identical(x$targeted_verification_source, "CANONICAL_R25B")) {
      rows <- x$tables$Target_Outcome_Verification
      ids <- vapply(rows, val, character(1), "screening_id")
      use <- vapply(rows, val, character(1), "human_include_in_planned_analysis")
      answered <- vapply(unique(ids), function(i) any(use[ids == i] == "Yes") || all(use[ids == i] == "No"), logical(1))
      return(if (length(rows) && all(answered) && settled(planned) && settled(x$tables$Target_Study_Verification)) "" else "verify")
    }
    if (length(planned)) return(if (settled(planned)) "" else "verify")
    return(if (identical(x$advisory_source, "CANONICAL_R25A")) "prepare" else "advice")
  }
  if (!identical(x$human_outcome_harmonization$status, "HUMAN_CONFIRMED")) return("common")
  if (!identical(x$synthesis_plan$status, "HUMAN_CONFIRMED")) return("plan")
  pooled <- vapply(Filter(function(a) identical(a$mode, "QUANTITATIVE_CANDIDATE"), x$synthesis_plan$decisions), function(a) val(a, "analysis_group"), character(1))
  if (length(pooled) && !settled(Filter(function(a) isTRUE(a$.web_harmonized_result) && val(a, "analysis_group") %in% pooled, planned))) return("numbers")
  if (!isTRUE(x$.synthesis_execution_fresh)) return("outputs")
  ""
}
# Human decisions still missing before the open approval makes sense, as one
# sentence; "" when the approval can be given now. Every saved PDF, AI result or
# decision makes a new version with its own approval, so an earlier one is lost.
web_b2_ui_gate_waits <- function(x, gate_type) {
  if (is.null(x)) return("")
  if (identical(gate_type, "b2_screening") && web_b2_ui_screening_pending(x))
    return("It opens after the Excel file with your screening decisions is imported.")
  if (gate_type %in% c("b2_extraction", "b2_rob")) {
    todo <- web_b2_ui_stage_pending(x)
    return(if (nzchar(todo)) paste("It opens at the end of this stage. Now:", web_b2_ui_stage_todo[[todo]]) else "")
  }
  if (!identical(gate_type, "b2_inclusion") || !nzchar(web_b2_ui_fulltext_pending(x))) return("")
  rows <- x$tables$Author_Final_Review
  done <- vapply(rows, web_b2_ui_report_settled, logical(1))
  paste0("It opens after you record Include or Exclude and a Study ID for every report: ", sum(done), " of ", length(rows), " done.")
}
web_b2_ui_screening_pending <- function(x) !is.null(x) && identical(x$stage, "SCREENING") &&
  length(x$tables$AI_Screening) > 0L && is.null(x$screening_excel_review)
web_b2_ui_report_name <- function(a) {
  one <- function(k) trimws(as.character(a[[k]] %||b2% ""))
  first <- sub("[, ]+[^ ,]+$", "", trimws(sub(";.*$", "", one("authors"))))
  paste0(one("screening_id"), if (nzchar(first)) paste0(" · ", first), if (nzchar(one("year"))) paste0(" ", one("year")))
}
# A file name people recognise: "Rastogi 2024.pdf". Only a suggestion.
web_b2_ui_pdf_name <- function(a) {
  one <- function(k) trimws(as.character(a[[k]] %||b2% ""))
  n <- trimws(paste(sub("[, ]+[^ ,]+$", "", trimws(sub(";.*$", "", one("authors")))), one("year")))
  n <- trimws(gsub("[\\\\/:*?\"<>|[:cntrl:]]", "", n))
  paste0(if (nzchar(n)) n else one("screening_id"), ".pdf")
}
# A report is settled when it was not retrieved, or has a decision and a Study ID.
web_b2_ui_report_settled <- function(a) {
  val <- function(k) trimws(as.character(a[[k]] %||b2% ""))
  !is.null(a$.actor) && (identical(val("retrieval_status"), "Not retrieved") ||
    (nzchar(val("author_final_decision")) && nzchar(val("study_id"))))
}
# What the researcher has saved so far in full-text review, and what is left: a
# small box beside the Save button, newest first, so each save is seen at once.
# Shows only what this version holds; a button opens that report's fields.
web_b2_ui_decision_list <- function(x, current = NULL) {
  rows <- x$tables$Author_Final_Review
  if (is.null(x) || !identical(x$stage, "FULLTEXT") || !length(rows)) return(NULL)
  val <- function(a, k) { v <- trimws(as.character(a[[k]] %||b2% "")); if (is.na(v)) "" else v }
  done <- vapply(rows, web_b2_ui_report_settled, logical(1))
  at <- vapply(rows, function(a) if (is.null(a$.actor)) "" else val(a, ".timestamp"), "")
  newest <- if (any(done & nzchar(at))) max(at[done]) else ""
  saved_at <- function(a) {
    t <- as.POSIXct(val(a, ".timestamp"), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
    if (is.null(a$.actor) || is.na(t)) "" else format(t, "%m-%d %H:%M", tz = "")
  }
  badge <- function(text, color) shiny::strong(style = paste0("color:", color, ";"), text)
  small <- function(...) shiny::div(style = "font-size:.88em;color:#475569;", ...)
  state <- function(a) {
    decision <- val(a, "author_final_decision")
    shiny::tagList(
      if (identical(val(a, "retrieval_status"), "Not retrieved") && !is.null(a$.actor)) badge("Not retrieved", "#475569") else
      if (is.null(a$.actor) || !nzchar(decision)) badge("Not decided yet", "#9a3412") else
        badge(decision, if (identical(decision, "Include")) "#166534" else "#991b1b"),
      if (!is.null(a$.actor) && nzchar(val(a, "author_final_exclusion_reason"))) small(val(a, "author_final_exclusion_reason")),
      if (!is.null(a$.actor) && nzchar(decision) && !nzchar(val(a, "study_id"))) small(badge("The Study ID is missing.", "#9a3412")),
      if (!is.null(a$.actor) && nzchar(val(a, "author_notes"))) small(title = val(a, "author_notes"), "With a note"))
  }
  item <- function(a, settled) {
    last <- settled && nzchar(newest) && identical(val(a, ".timestamp"), newest)
    open <- identical(val(a, ".row_id"), as.character(current %||b2% ""))
    shiny::tags$tr(style = paste0("border-top:1px solid #e2e8f0;vertical-align:top;", if (last) "background:#ecfdf5;" else if (open) "background:#f1f7fe;"),
      shiny::tags$td(style = "padding:5px 8px 5px 6px;", title = val(a, "title"),
        shiny::strong(sub("^.* \u00b7 ", "", web_b2_ui_report_name(a))), small(val(a, "screening_id"))),
      shiny::tags$td(style = "padding:5px 8px;", state(a)),
      shiny::tags$td(style = "padding:5px 8px;white-space:nowrap;", small(saved_at(a)), if (last) small(badge("Last saved", "#166534"))),
      shiny::tags$td(style = "padding:5px 6px 5px 0;white-space:nowrap;text-align:right;", shiny::tags$button(type = "button",
        class = "btn btn-default btn-sm", onclick = sprintf("Shiny.setInputValue('evidence_decision_pick','%s',{priority:'event'})",
          gsub("[^A-Za-z0-9_-]", "", val(a, ".row_id"))), if (settled) "Check or change" else "Decide")))
  }
  table <- function(r, settled) shiny::tags$table(style = "width:100%;border-collapse:collapse;margin:3px 0 10px;",
    shiny::tags$tbody(lapply(r, item, settled = settled)))
  shiny::div(style = "max-width:640px;max-height:760px;overflow:auto;margin:0 0 15px;padding:12px 14px;border:1px solid #a6c5e4;border-radius:10px;background:#fff;",
    shiny::strong(style = "font-size:1.05em;", "Your saved decisions"),
    shiny::p(style = "margin:2px 0 8px;", paste0(sum(done), " of ", length(rows), " reports decided and saved.")),
    if (any(done)) shiny::tagList(shiny::strong(paste0("Saved: ", sum(done))), table(rows[done][order(at[done], decreasing = TRUE)], TRUE)),
    if (any(!done)) shiny::tagList(shiny::strong(paste0("Still to decide: ", sum(!done))), table(rows[!done], FALSE)))
}
# PDF list of the full-text stage: what was added by the free PDF search (to
# check) and what the researcher still has to upload, each with a link.
web_b2_ui_pdf_list <- function(x, running = FALSE) {
  rows <- x$tables$Author_Final_Review
  if (is.null(x) || !identical(x$stage, "FULLTEXT") || !length(rows)) return(NULL)
  has <- vapply(rows, function(a) !is.null(a$.pdf_sha256), logical(1))
  open <- vapply(rows, function(a) as.character(a$.row_id), "") %in% web_b2_not_retrieved_candidates(x)
  auto <- has & vapply(rows, function(a) is.list(a$.pdf_origin), logical(1))
  check <- function(a) as.character(a$.pdf_check %||b2% "")
  differs <- has & !auto & vapply(rows, function(a) identical(check(a), "DIFFERS"), logical(1))
  upload_note <- function(a) switch(check(a),
    MATCH = "PDF saved. Its title matches this report.",
    DIFFERS = shiny::strong(style = "color:#9a3412;", "This report's title was not found in the PDF. Open it and check that it is the right paper."),
    UNREADABLE = "PDF saved. Its title could not be checked automatically. Open it and check.",
    "PDF saved.")
  found <- x$free_pdf_search$results
  link <- function(url, text) if (grepl("^https://[^[:space:]\"<>]+$", url))
    shiny::tags$a(href = url, target = "_blank", rel = "noopener noreferrer", text)
  pick <- function(a, text) shiny::tags$button(type = "button", class = "btn btn-default btn-sm", disabled = if (running) NA,
    onclick = sprintf("Shiny.setInputValue('evidence_pdf_pick','%s',{priority:'event'})", gsub("[^A-Za-z0-9_-]", "", as.character(a$.row_id))), text)
  item <- function(a, note, links, button) shiny::tags$tr(style = "border-top:1px solid #e2e8f0;",
    shiny::tags$td(style = "padding:7px 10px 7px 0;", shiny::strong(web_b2_ui_report_name(a)),
      shiny::div(style = "color:#475569;font-size:.92em;", as.character(a$title %||b2% ""))),
    shiny::tags$td(style = "padding:7px 10px;", shiny::div(note), links),
    shiny::tags$td(style = "padding:7px 0;white-space:nowrap;", button))
  table <- function(items) shiny::tags$table(style = "width:100%;border-collapse:collapse;margin:4px 0 14px;", shiny::tags$tbody(items))
  why <- c(BLOCKED = "Free to read, but the site does not allow automatic download. Open the link, save the PDF and upload it.",
    MISMATCH = "A file was found, but its title did not match this report, so it was not added.",
    NONE = "No free copy was found. Try your library.",
    UNKNOWN = "The free PDF search could not check this report.",
    NOT_REACHED = "Not searched yet (time limit). Click Find free PDFs again.")
  missing_item <- function(a) {
    r <- found[[as.character(a$screening_id)]]; doi <- trimws(as.character(a$doi %||b2% ""))
    url <- as.character(r$url %||b2% ""); note <- unname(why[as.character(r$status %||b2% "")])
    free <- isTRUE(as.character(r$status %||b2% "") == "BLOCKED")
    if (!nzchar(url)) url <- if (grepl("^10[.][0-9]{4,9}/", doi)) paste0("https://doi.org/", doi) else as.character(a$url %||b2% "")
    item(a, if (length(note) != 1L || is.na(note)) "No PDF yet." else note,
      link(url, if (free) "Open the free copy" else "Open the article page"), pick(a, "Upload PDF"))
  }
  shiny::div(style = "margin:15px 0;padding:14px 16px;border:1px solid #c9dbee;border-radius:10px;background:#fff;",
    shiny::strong(style = "font-size:1.1em;", "PDFs of the reports to review"),
    shiny::p(style = "margin:4px 0 10px;", paste0(sum(has), " of ", length(rows), " reports have a PDF.")),
    if (running) shiny::p(shiny::strong("Searching for free PDFs… Please wait before uploading or saving.")) else
    if (any(open)) shiny::tagList(
      shiny::actionButton("evidence_find_free_pdfs", "Find free PDFs", class = if (is.null(x$free_pdf_search)) "btn-primary"),
      shiny::p(style = "margin:6px 0 12px;color:#475569;",
        "Looks for free legal copies and adds a PDF only when its title matches the report. No AI cost. Only the DOI or PubMed number is sent, to OpenAlex and Europe PMC.")),
    if (any(auto)) shiny::tagList(shiny::strong(paste0("Added automatically: ", sum(auto))),
      shiny::p(style = "margin:2px 0;", "Open each one and check that it is the right paper."),
      table(lapply(rows[auto], function(a) item(a, "Title checked automatically.",
        link(as.character(a$.pdf_origin$url %||b2% ""), "Where it came from"), pick(a, "Open and check"))))),
    if (any(open)) shiny::tagList(shiny::strong(paste0("Still to upload: ", sum(open))), table(lapply(rows[open], missing_item))),
    if (any(has & !auto)) shiny::tags$details(open = if (any(differs)) NA, shiny::tags$summary(style = "cursor:pointer;", paste0("Uploaded by you: ", sum(has & !auto))),
      table(lapply(rows[has & !auto], function(a) item(a, upload_note(a), NULL, pick(a, "Open and check"))))))
}
web_b2_ui_now <- function(view, version, saved_ops = character(), op_labels = character(),
                          human_screening_pending = FALSE, fulltext_pending = NULL, stage_pending = "") {
  vs <- view$versions
  if (!is.data.frame(vs) || !all(c("id", "version", "evidence_stage") %in% names(vs))) return(NULL)
  row <- vs[vs$id == version, , drop = FALSE]
  if (nrow(row) != 1L) return(NULL)
  has <- function(d, cols) is.data.frame(d) && all(cols %in% names(d))
  if (!has(view$jobs, c("version_id", "operation", "state", "created_at")))
    view$jobs <- data.frame(version_id = character(), operation = character(), state = character(), created_at = character())
  if (!has(view$gates, c("version_id", "status", "gate_type")))
    view$gates <- data.frame(version_id = character(), status = character(), gate_type = character())
  col <- function(r, name) if (name %in% names(r)) as.character(r[[name]][[1L]]) else ""
  stage <- col(row, "evidence_stage")
  label_of <- function(op) { l <- unname(op_labels[op]); if (length(l) != 1L || is.na(l)) op else l }
  # parts: plain sentences and, marked by name "label", a step or approval name.
  # ready: nothing is left to decide first, so the step can be started in one click.
  out <- function(step, kind, ..., target = NULL, operation = NULL, ready = FALSE) {
    parts <- c(...)
    list(step = step, kind = kind, parts = parts, text = paste(parts, collapse = " "), target = target, operation = operation, ready = ready)
  }
  jobs <- view$jobs[view$jobs$version_id == version, , drop = FALSE]
  if (!nzchar(stage)) {
    child <- if ("evidence_parent" %in% names(vs)) vs[vs$evidence_parent == version & vs$evidence_stage == "INPUT", , drop = FALSE] else vs[0, ]
    if (nrow(child)) return(out(1L, "open", paste0("Screening has already started in version ", child$version[[1L]], ". Open that version to continue."),
      target = as.character(child$id[[1L]])))
    pre <- jobs[jobs$operation == "validate_database_inputs", , drop = FALSE]
    pre <- pre[order(pre$created_at, decreasing = TRUE), , drop = FALSE]
    if (!nrow(pre) || !identical(as.character(pre$state[[1L]]), "COMPLETE"))
      return(out(1L, "blocked", "Finish Search & Import first: the database files must pass Check database inputs."))
    return(out(1L, "start", "Click Start screening from the checked database files."))
  }
  step <- switch(stage, INPUT = 2L, SCREENING = 3L, FULLTEXT = 4L, INCLUDED = 5L, EXTRACTION = 5L, VERIFIED = 6L, ROB = 6L, READY = 7L, 2L)
  if (identical(stage, "READY")) return(out(7L, "done", "The evidence package is approved. Continue to Analysis."))
  gates <- view$gates[view$gates$version_id == version & view$gates$status == "PENDING" & grepl("^b2_", view$gates$gate_type), , drop = FALSE]
  # The approval covers the human screening decisions, so it is asked for only
  # after they are imported (the import saves a new version with its own approval).
  human_pending <- identical(stage, "SCREENING") && isTRUE(human_screening_pending)
  # Full-text review likewise: each PDF or decision saves a new version with its
  # own approval, so approving earlier would have to be repeated.
  fulltext_open <- if (identical(stage, "FULLTEXT") && length(fulltext_pending) == 1L) fulltext_pending else ""
  stage_open <- if (stage %in% c("EXTRACTION", "ROB") && length(stage_pending) == 1L) stage_pending else ""
  if (nrow(gates) && !human_pending && !nzchar(fulltext_open) && !nzchar(stage_open)) {
    g <- unname(web_b2_ui_gate_labels[gates$gate_type[[1L]]]); if (is.na(g)) g <- gates$gate_type[[1L]]
    return(out(step, "approve", c(label = g), "Record your decision in the approval box (Step A)."))
  }
  ops <- names(web_b2_operations())[web_b2_operations() == stage]
  bj <- jobs[jobs$operation %in% ops, , drop = FALSE]
  bj <- bj[order(bj$created_at, decreasing = TRUE), , drop = FALSE]
  if (nrow(bj)) {
    st <- as.character(bj$state[[1L]]); op <- as.character(bj$operation[[1L]])
    # The PDF search is repeated: an earlier saved run does not settle this one.
    was_saved <- op %in% saved_ops && !identical(op, "discover_pdf_results")
    if (st %in% c("QUEUED", "RUNNING")) return(out(step, "running", "Running:", c(label = label_of(op)),
      "It continues if you leave this page; the result is saved automatically.", operation = op))
    if (identical(st, "COMPLETE") && !was_saved) return(out(step, "save", "Finished:", c(label = label_of(op)),
      if (identical(op, "discover_pdf_results")) "Click Save the results found in Step 2 below." else "Save the result as a new version (Step C).", operation = op))
    if (identical(st, "FAILED") && !was_saved) return(out(step, "retry", "This step did not finish:", c(label = label_of(op)),
      if (identical(op, "discover_pdf_results")) "Start it again in Step 2 below." else "Start it again in Step B.", operation = op))
  }
  if (human_pending) return(out(step, "human", "Record your decisions in the Excel file under Human Reviewer 2, then import it. Approval comes after that."))
  if (identical(fulltext_open, "find")) return(out(step, "human", "Click Find free PDFs in the PDF list, then upload the PDFs it could not add. Approval comes after the decisions."))
  if (identical(fulltext_open, "pdf")) return(out(step, "human", "Upload the PDFs still missing in the PDF list, or record the ones you could not get as Not retrieved right under it. Approval comes after the decisions."))
  if (identical(fulltext_open, "decision")) return(out(step, "human", "Record Include or Exclude and a Study ID for every report in the full-text review section. You can run the AI full-text eligibility review in Step B first for suggestions (AI cost). Approval comes after the decisions."))
  if (identical(fulltext_open, "decision_ai")) return(out(step, "human", "Compare the AI suggestions with the PDFs, then record Include or Exclude and a Study ID for every report in the full-text review section. Approval comes after the decisions."))
  if (identical(stage_open, "prepare")) return(out(step, "run", "Read the proposed main analysis in Step 2 below. Then start:",
    c(label = label_of("prepare_targeted_verification")), operation = "prepare_targeted_verification", ready = TRUE))
  if (nzchar(stage_open)) return(out(step, "human", web_b2_ui_stage_todo[[stage_open]], "Approval comes at the end."))
  decided <- view$gates[view$gates$version_id == version & view$gates$gate_type %in% web_b2_gates()[ops], , drop = FALSE]
  if (any(decided$status == "REJECTED")) return(out(step, "human",
    "You rejected this version, so it cannot continue. Correct the decisions below; each save makes a new version with its own approval."))
  # An approval opens exactly one step: that step is next.
  opened <- names(web_b2_gates())[web_b2_gates() %in% decided$gate_type[decided$status == "APPROVED"]]
  opened <- setdiff(intersect(opened, ops), c(saved_ops, as.character(jobs$operation[jobs$state == "COMPLETE"])))
  if (length(opened)) return(out(step, "run", "Choose the step", c(label = label_of(opened[[1L]])),
    "in Step B and click Start.", operation = opened[[1L]], ready = TRUE))
  # Every report is decided and approved: only finalization is left.
  if (identical(stage, "FULLTEXT") && identical(fulltext_pending, "")) return(out(step, "run", "Choose the step",
    c(label = label_of("finalize_included_studies")), "in Step B and click Start.", operation = "finalize_included_studies", ready = TRUE))
  done <- unique(c(saved_ops, as.character(jobs$operation[jobs$state == "COMPLETE"])))
  todo <- setdiff(ops, c(done, "find_free_pdfs", "recommend_study_design", "generate_scope_advisory", "prepare_targeted_verification", "discover_pdf_results"))
  if (!length(todo)) return(out(step, "review", "Review the results below and record the human decisions for this step."))
  op <- todo[[1L]]
  human_first <- grepl("^finalize_", op) && step %in% c(3L, 4L, 5L, 6L)
  out(step, "run", if (human_first) "Record the human decisions below, then choose" else "Choose the step",
    c(label = label_of(op)), "in Step B and click Start.", operation = op,
    ready = !human_first && !op %in% names(web_b2_ai_operations())) # a paid step is chosen in Step B
}
# The next step with its own Start button, where the approval was given and at
# the end of the page. No element id: it is shown in two places.
web_b2_ui_start_next <- function(now) {
  if (is.null(now) || !isTRUE(now$ready) || !identical(now$kind, "run")) return(NULL)
  shiny::div(style = "margin:8px 0 2px;",
    shiny::p(style = "margin:0 0 6px;", shiny::span("Next step:"), " ", shiny::strong(class = "srma-ev-label", unname(now$parts["label"]))),
    shiny::tags$button(type = "button", class = "btn btn-primary srma-start-next",
      onclick = sprintf("document.querySelectorAll('.srma-start-next').forEach(function(b){b.disabled=true});Shiny.setInputValue('evidence_run_next','%s',{priority:'event'})", now$operation),
      "Start this step"),
    shiny::p(style = "margin:6px 0 0;font-size:13px;color:#475569;", "When it finishes, the result is saved and the next step appears here."))
}
web_b2_ui_now_text <- function(now) shiny::tagList(lapply(seq_along(now$parts), function(i) {
  part <- now$parts[[i]]; is_label <- identical(names(now$parts)[i], "label")
  shiny::tagList(if (i > 1L) " ", if (is_label) shiny::strong(class = "srma-ev-label", part) else shiny::span(part))
}))
# The PDF search of Step 2 in this version: its newest run, unless saved.
web_b2_ui_discovery_job <- function(jobs, version, saved_ids = character()) {
  if (!is.data.frame(jobs) || !all(c("id", "version_id", "operation", "state", "created_at") %in% names(jobs))) return(NULL)
  j <- jobs[jobs$version_id %in% version & jobs$operation %in% "discover_pdf_results", , drop = FALSE]
  j <- j[order(as.character(j$created_at), decreasing = TRUE), , drop = FALSE]
  if (!nrow(j) || j$id[[1L]] %in% saved_ids) return(NULL)
  list(id = as.character(j$id[[1L]]), state = as.character(j$state[[1L]]))
}
# One button at a time: search, wait, or save what was found.
web_b2_ui_discovery_action <- function(job, done = 0L, total = 0L) {
  state <- if (is.null(job)) "" else job$state
  if (identical(state, "COMPLETE")) return(shiny::div(class = "srma-ev-now srma-ev-now-save",
    shiny::p(style = "margin:0 0 8px;", shiny::strong("The search is finished, but its results are not saved yet.")),
    shiny::actionButton("evidence_pdf_discover_save", "Save the results found", class = "btn-primary",
      onclick = "this.disabled=true;this.innerText='Saving\u2026';"),
    shiny::p(style = "margin:8px 0 0;", "After saving, the next thing to do appears here. Saving has no AI cost.")))
  busy <- state %in% c("QUEUED", "RUNNING")
  shiny::tagList(
    if (done > 0L) shiny::p(style = "margin:4px 0 8px;", shiny::strong(paste(done, "/", total)), " ", shiny::span("PDFs scanned and saved."), " ",
      if (!busy) shiny::strong("Click the button again to search the remaining papers.")),
    shiny::actionButton("evidence_pdf_discover_run", switch(state, QUEUED = "Waiting to start\u2026", RUNNING = "Processing PDFs\u2026",
      FAILED = , USER_ACTION_REQUIRED = "Retry PDF discovery", "Find results in PDFs"), class = "btn-primary", disabled = if (busy) NA,
      onclick = "this.disabled=true;this.innerText='Submitting\u2026';"))
}
# The main analysis the engine proposes (saved R/25A advice), in a few lines:
# which studies go together, which are shown separately and why. Display only.
web_b2_ui_proposal <- function(x, now = NULL) {
  sets <- x$tables$Advisory_Meta_Analysis_Sets
  if (!length(sets)) return(NULL)
  val <- function(a, k) { v <- as.character(a[[k]] %||b2% ""); if (length(v) == 1L && !is.na(v)) trimws(v) else "" }
  reports <- x$tables$Author_Final_Review
  ids <- vapply(reports, val, character(1), "screening_id")
  name <- function(id) { i <- match(id, ids); n <- if (is.na(i)) "" else val(reports[[i]], "study_id"); if (nzchar(n)) n else id }
  members <- function(s) { v <- trimws(strsplit(val(s, "eligible_study_ids"), "|", fixed = TRUE)[[1L]]); v[nzchar(v)] }
  # What the AI extraction holds for the primary outcome: an adjusted estimate or not.
  estimate <- function(id) {
    r <- Filter(function(a) identical(val(a, "screening_id"), id) && identical(tolower(val(a, "outcome_priority")), "primary") &&
      nzchar(val(a, "effect_estimate")), x$tables$AI_outcome_data)
    if (!length(r)) return("No effect estimate was extracted")
    if (any(tolower(vapply(r, val, character(1), "adjusted")) %in% c("yes", "true"))) "Adjusted estimate" else "Unadjusted estimate"
  }
  why <- function(id) { r <- Filter(function(a) identical(val(a, "screening_id"), id), x$tables$Advisory_Study_Roles); if (length(r)) val(r[[1L]], "reason") else "" }
  study <- function(id, reason = FALSE) shiny::tags$li(shiny::strong(translate = "no", name(id)), " \u00b7 ", shiny::span(estimate(id)),
    if (reason && nzchar(why(id))) shiny::div(style = "color:#475569;font-size:.93em;", why(id)))
  main <- Filter(function(s) identical(val(s, "role"), "Primary"), sets)
  used <- unique(unlist(lapply(main, members)))
  final <- tryCatch(web_b2_final_active_reports(x, TRUE), error = function(e) ids[vapply(reports, val, character(1), "author_final_decision") == "Include"])
  apart <- setdiff(final, used)
  other <- Filter(function(s) !identical(val(s, "role"), "Primary"), sets)
  shiny::div(class = "srma-proposal", style = "border:1px solid #bfdbfe;background:#f8fbff;border-radius:9px;padding:15px;margin:14px 0;",
    shiny::h4("Step 2 \u2014 Proposed main analysis"),
    shiny::p(style = "margin:0 0 8px;color:#475569;", "Proposed by AI from the extracted results. Nothing is analyzed until you have checked the numbers."),
    if (!length(main)) shiny::p("The AI found no set of studies that can be combined for the primary outcome."),
    lapply(main, function(s) shiny::tagList(
      shiny::p(style = "margin:10px 0 2px;", shiny::strong("Combine in the main analysis:"), " ", shiny::span(paste(length(members(s)), "studies"))),
      shiny::p(style = "margin:0 0 4px;", shiny::span(val(s, "endpoint")), if (nzchar(val(s, "effect_measure"))) paste0(" (", val(s, "effect_measure"), ")")),
      shiny::tags$ul(style = "margin-bottom:6px;", lapply(members(s), study)))),
    if (length(apart)) shiny::tagList(shiny::p(style = "margin:10px 0 2px;", shiny::strong("Show separately:"), " ", shiny::span(paste(length(apart), if (length(apart) == 1L) "study" else "studies"))),
      shiny::tags$ul(style = "margin-bottom:6px;", lapply(apart, study, reason = TRUE))),
    shiny::tags$details(style = "margin-top:8px;", shiny::tags$summary(style = "cursor:pointer;", "Reasons, cautions and other possible analyses"),
      lapply(main, function(s) shiny::tagList(shiny::p(val(s, "why_poolable")),
        shiny::tags$ul(lapply(trimws(strsplit(val(s, "important_caveats"), "|", fixed = TRUE)[[1L]]), shiny::tags$li)))),
      lapply(other, function(s) shiny::p(shiny::strong(val(s, "role")), ": ", val(s, "analysis_name"), " \u2014 ",
        shiny::span(translate = "no", paste(vapply(members(s), name, character(1)), collapse = ", "))))),
    web_b2_ui_start_next(if (identical(now$operation, "prepare_targeted_verification")) now))
}
# Whether the closed "choose yourself" part matters now; "" when it may be needed.
web_b2_ui_by_hand_note <- function(x) {
  sets <- x$tables$Advisory_Meta_Analysis_Sets
  if (!length(sets)) return(if (identical(x$advisory_source, "CANONICAL_R25A")) "" else "You do not need to open this now.")
  if (any(vapply(sets, function(s) identical(as.character(s$role %||b2% ""), "Primary"), logical(1)))) "You do not need to open this in this review." else ""
}
web_b2_ui_guide <- function(now) {
  if (is.null(now)) return(NULL)
  items <- lapply(seq_along(web_b2_ui_stage_steps), function(i) shiny::tags$li(
    class = if (i < now$step) "srma-ev-step-done" else if (i == now$step) "srma-ev-step-now" else "srma-ev-step-later",
    paste0(if (i < now$step) "\u2713 " else "", web_b2_ui_stage_steps[[i]])))
  shiny::div(class = "srma-ev-guide",
    shiny::strong("Screening & Evidence steps"),
    shiny::tags$ol(class = "srma-ev-steps", items),
    shiny::div(class = paste("srma-ev-now", paste0("srma-ev-now-", now$kind)),
      shiny::strong("Now: "), web_b2_ui_now_text(now)))
}

web_b2_ui <- function() shiny::tabPanel("Screening / Evidence",
 shiny::tags$style(shiny::HTML("
/* RC28.8: universal, accessible Human Reviewer 2 screening Include accordion */
.srma-includes-accordion { margin:14px 0 16px; border:1px solid #b6cde5; border-radius:12px; background:#fff; overflow:hidden; }
.srma-includes-accordion[open] { border-color:#2876bb; box-shadow:0 2px 12px rgba(31,86,137,.09); }
.srma-includes-accordion > summary { cursor:pointer; display:flex; flex-wrap:wrap; align-items:center; gap:10px; padding:15px 17px; min-height:58px; background:#eaf4ff; color:#15395c; list-style:none; font-weight:650; line-height:1.4; transition:background-color .15s ease; }
.srma-includes-accordion > summary::-webkit-details-marker { display:none; }
.srma-includes-accordion > summary::before { content:'▶'; color:#2167a3; font-size:.8em; }
.srma-includes-accordion[open] > summary::before { content:'▼'; }
.srma-includes-accordion > summary:hover { background:#d9ebfc; }
.srma-includes-accordion > summary:focus-visible { outline:3px solid #155fa9; outline-offset:-3px; border-radius:8px; }
.srma-includes-count { display:inline-block; padding:3px 10px; border-radius:999px; color:#fff; background:#205f96; white-space:nowrap; font-size:.84em; font-weight:700; }
.srma-includes-label { font-weight:700; }
.srma-includes-hint { flex-basis:100%; padding-left:20px; color:#42627d; font-size:.91em; font-weight:400; }
.srma-includes-list { padding:8px 20px 0 44px; margin:8px 0; max-height:380px; overflow-y:auto; overflow-wrap:anywhere; }
.srma-includes-list > li { padding:7px 4px; line-height:1.55; border-bottom:1px solid #e8eef5; }
.srma-includes-list > li:last-child { border-bottom:none; }
.srma-includes-id { font-family:ui-monospace,SFMono-Regular,Consolas,monospace; font-weight:700; white-space:nowrap; color:#15568c; }
.srma-includes-accordion > p { padding:0 17px; margin:8px 0 14px; color:#455d74; line-height:1.5; }
@media (max-width:640px) { .srma-includes-accordion > summary { padding:13px; } .srma-includes-list { padding-left:28px; } }
\n        .srma-action-clicked { outline:2px solid #93c5fd!important;outline-offset:2px; }\n        .srma-action-clicked::before { content:'◌ ';font-weight:800; }\n        .srma-action-ack { display:inline-block;margin-left:8px;font-size:.86em;\n          color:#315f7d;vertical-align:middle;line-height:1.3; }\n        @media (prefers-reduced-motion: no-preference) {\n          .srma-action-clicked::before { display:inline-block;animation:srma-turn 1.1s linear infinite; }\n          @keyframes srma-turn { from{transform:rotate(0)} to{transform:rotate(360deg)} }\n        }\n      ")),
 shiny::tags$script(shiny::HTML("        (function(){\n          if (window.__srmaUniversalClickFeedback) return;\n          window.__srmaUniversalClickFeedback = true;\n          document.addEventListener('click', function(event) {\n            var btn = event.target && event.target.closest &&\n              event.target.closest('button, input[type=submit], a.shiny-download-link');\n            if (!btn || btn.disabled || btn.getAttribute('aria-disabled') === 'true') return;\n            if (btn.closest('.srma-lang')) return;\n            var id = btn.id || '';\n            var text = (btn.innerText || btn.value || '').trim();\n            var kind = /save|approve|record|confirm|import|upload|verify|\\uC800\\uC7A5|\\uC2B9\\uC778|\\uAE30\\uB85D|\\uD655\\uC778|\\uAC00\\uC838\\uC624|\\uC62C\\uB9AC/i.test(text) ?\n              'Save clicked — checking…' :\n              (/download|\\uB0B4\\uB824\\uBC1B/i.test(text) ? 'Download clicked — preparing…' : 'Click received — processing…');\n            var parent = btn.parentNode;\n            if (!parent) return;\n            btn.classList.add('srma-action-clicked');\n            var feedback = document.getElementById(id ? 'srma-ack-' + id : '');\n            if (!feedback || !id) {\n              feedback = document.createElement('span');\n              feedback.className = 'srma-action-ack';\n              feedback.setAttribute('role','status');\n              feedback.setAttribute('aria-live','polite');\n              if(id) feedback.id='srma-ack-'+id;\n              btn.insertAdjacentElement('afterend',feedback);\n            }\n            feedback.textContent = kind;\n            var serial = String(Date.now())+'-'+Math.random();\n            feedback.setAttribute('data-serial',serial);\n            window.setTimeout(function(){\n              if(feedback && feedback.getAttribute('data-serial')===serial){\n                if(feedback.parentNode) feedback.parentNode.removeChild(feedback);\n                btn.classList.remove('srma-action-clicked');\n              }\n            },4000);\n          },true);\n        })();\n      \n
Shiny.addCustomMessageHandler('srmaEvidenceRunButton', function(x) {
  var el = document.getElementById('evidence_run');
  if (!el) return;
  el.disabled = !!x.disabled;
  el.innerText = x.label || 'Queue processing';
});
Shiny.addCustomMessageHandler('srmaEvidenceSaveButton', function(x) {
  var el = document.getElementById('evidence_accept');
  if (!el) return;
  el.disabled = !!x.disabled;
  el.innerText = x.label || 'Save result as new evidence version';
});
Shiny.addCustomMessageHandler('srmaFinalStudyButton', function(x) {
  var el = document.getElementById('evidence_final_study_save');
  if (!el) return;
  el.disabled = !!x.disabled;
  el.innerText = x.label || 'Save study selection';
});
Shiny.addCustomMessageHandler('srmaPdfDiscoveryButton', function(x) {
  var el = document.getElementById('evidence_pdf_discover_run');
  if (!el) return;
  el.disabled = !!x.disabled;
  el.innerText = x.label || 'Find results in PDFs';
});
Shiny.addCustomMessageHandler('srmaSynthesisPlanButton', function(x) {
  var el=document.getElementById('evidence_synthesis_save');
  if(!el) return;
  el.disabled=!!x.disabled;
  el.innerText=x.label||'Save synthesis plan';
});
Shiny.addCustomMessageHandler('srmaTargetOutcomeSaveButton', function(x) {
  var el = document.getElementById(x.id);
  if (!el) return;
  el.disabled = !!x.disabled;
  el.innerText = x.label || (x.id === 'evidence_inventory_save' ?
    'Save selected outcomes' : 'Save common outcomes');
});
")),
 shiny::tags$style(shiny::HTML(".srma-ev-guide{margin:6px 0 16px;padding:14px 16px;border:1px solid #c9dbee;border-radius:12px;background:#f7fbff}.srma-ev-steps{margin:8px 0 10px 4px;padding-left:22px}.srma-ev-steps li{padding:2px 0}.srma-ev-step-done{color:#245c34}.srma-ev-step-now{font-weight:700;color:#0b4f8a}.srma-ev-step-later{color:#7b8794}.srma-ev-now{padding:10px 12px;border-radius:8px;background:#eaf4ff;border-left:4px solid #2876bb}.srma-ev-now-approve,.srma-ev-now-save,.srma-ev-now-retry{background:#fff7ed;border-left-color:#d97706}.srma-ev-now-done{background:#f0fdf4;border-left-color:#15803d}.srma-ev-section{margin:18px 0 6px;font-size:1.08em;font-weight:700;color:#173f63}.srma-ev-section-hint{margin:0 0 6px;color:#52667a}.srma-ev-next{margin-top:18px}")),
 shiny::uiOutput("evidence_guide"),
 shiny::uiOutput("evidence_start_ui"),
 shiny::conditionalPanel("output.evidence_is_evidence_version",
 shiny::div(class="srma-ev-section","A. Approve (when asked)"),
 shiny::uiOutput("evidence_gate_ui"),
 shiny::div(class="srma-ev-section","B. Run the next processing step"),
 shiny::p(class="srma-ev-section-hint","Choose the step named under Now above, then click Start. Steps marked (AI cost) use the paid AI service."),
 shiny::selectInput("evidence_operation","Next processing step",character()),shiny::actionButton("evidence_run","Start",onclick="this.disabled=true;this.innerText='Submitting…';"),
 shiny::uiOutput("evidence_job_status"),
 shiny::div(class="srma-ev-section","C. Save the finished result"),
 shiny::p(class="srma-ev-section-hint","A step started on this page is saved automatically when it finishes. Use this only for a result that was not saved."),
 shiny::selectInput("evidence_job","Completed processing result",character()),shiny::actionButton("evidence_accept","Save result as new evidence version",onclick="this.disabled=true;this.innerText='Saving…';"),shiny::uiOutput("evidence_saved_job_note"),
 shiny::div(class="srma-ev-section","Results in this version"),
 shiny::textOutput("evidence_stage"),
 shiny::actionButton("evidence_refresh","Reload this version",class="btn-link"),
 shiny::uiOutput("evidence_dedup_summary"),
 shiny::tableOutput("evidence_progress"),
 shiny::uiOutput("evidence_screening_summary"),
 shiny::uiOutput("evidence_final_import_summary")),
 shiny::uiOutput("evidence_selective_excel_ui"),
 shiny::uiOutput("evidence_rob_bulk_ui"),
 shiny::uiOutput("evidence_pdf_list_ui"),
 shiny::uiOutput("evidence_not_retrieved_controls"),
 shiny::p("Approve each stage here before moving on. AI suggestions are not approvals."),
 shiny::uiOutput("evidence_final_studies_ui"),
 shiny::uiOutput("evidence_proposal_ui"),
 shiny::uiOutput("evidence_study_outcome_matrix_ui"),
 shiny::uiOutput("evidence_study_to_analysis_ui"),
 shiny::tags$details(style="margin:15px 0;border:1px solid #dbe3ec;border-radius:8px;padding:12px;",
   shiny::tags$summary(style="cursor:pointer;font-size:1.18em;font-weight:600;",
     shiny::textOutput("evidence_review_title",inline=TRUE)),
 shiny::p(shiny::textOutput("evidence_review_hint",inline=TRUE)),
 shiny::selectInput("evidence_table","Review section",character()),
 shiny::uiOutput("evidence_reviewer_summary"),shiny::textInput("evidence_filter","Find title, ID or review status"),
 shiny::selectInput("evidence_queue","Show records",c("All records"="all","AI Include / Unclear priority"="ai_priority","Needs Human entry"="pending","Unclear / needs attention"="uncertain")),
 shiny::selectInput("evidence_row","Record / result",character()),shiny::uiOutput("evidence_row_none"),shiny::uiOutput("evidence_context"),shiny::tableOutput("evidence_details"),shiny::uiOutput("evidence_ai_study_draft_ui"),shiny::uiOutput("evidence_ai_outcome_draft_ui"),shiny::uiOutput("evidence_fields_intro"),shiny::uiOutput("evidence_decision_list_ui"),shiny::uiOutput("evidence_fields"),
 shiny::uiOutput("evidence_proposal_controls"),
 shiny::uiOutput("evidence_add_outcome_control"),
 shiny::uiOutput("evidence_save_control"),
 shiny::uiOutput("evidence_verify_controls"),
 shiny::uiOutput("evidence_pdf_controls"),shiny::div(style="clear:both;")),
 shiny::uiOutput("evidence_next_step"))
web_b2_server <- function(input,output,session,request,safe,notice,refresh) {
 packet<-shiny::reactiveVal(NULL)
 output$evidence_study_to_analysis_ui <- shiny::renderUI({
   x <- packet()
   if(is.null(x) || !identical(x$synthesis_plan$status,"HUMAN_CONFIRMED"))return(NULL)
   st <- srma_ui_analysis_status(x)
   if(isTRUE(st$ready))
     shiny::tags$div(style="margin:15px 0;padding:16px;border:1px solid #bfdbfe;border-radius:9px;background:#f8fbff;",
       shiny::tags$strong("Studies complete — continue to Analysis"),
       shiny::tags$p(style="margin:7px 0;color:#475569;",st$message),
       shiny::actionButton("evidence_go_analysis","Go to Analysis",class="btn-primary"))
   else shiny::tags$div(style="margin:14px 0;color:#9a3412;",
     shiny::tags$strong("Analysis handoff not yet ready: "),st$message)
 })
 pending_import_load<-shiny::reactiveVal(NULL)
 # UI feedback is session-local and not an Evidence Version decision.
 final_study_feedback<-shiny::reactiveVal(NULL)
 pdf_discovery_feedback<-shiny::reactiveVal(NULL)
 inventory_feedback<-shiny::reactiveVal(NULL)
 harmonization_feedback<-shiny::reactiveVal(NULL)
 synthesis_feedback<-shiny::reactiveVal(NULL)
 synthesis_execution_feedback<-shiny::reactiveVal(NULL)
 # Inline status plus toast: never make a save failure invisible off-screen.
 target_save_feedback<-function(which,kind,message,version_id=NULL,project_id=NULL) {
   current_version<-as.character(version_id %||b2% input$version %||b2% "")
   current_project<-as.character(project_id %||b2% input$project %||b2% "")
   value<-list(kind=kind,text=message,version_id=current_version,project_id=current_project)
   if(identical(which,"inventory")) inventory_feedback(value) else harmonization_feedback(value)
   notice(message)
   shiny::showNotification(message,
     type=if(identical(kind,"error"))"error" else "message",duration=7)
 }
 target_save_button<-function(id,label,disabled=FALSE) {
   session$sendCustomMessage("srmaTargetOutcomeSaveButton",
     list(id=id,label=label,disabled=isTRUE(disabled)))
 }
 set_run_button<-function(disabled=FALSE,label="Start") {
  session$sendCustomMessage("srmaEvidenceRunButton",list(disabled=isTRUE(disabled),label=label))
 }
 set_save_button<-function(disabled=TRUE,label="Save result as new evidence version") {
  session$sendCustomMessage("srmaEvidenceSaveButton",list(disabled=isTRUE(disabled),label=label))
 }
 labels<-c(generate_scope_advisory="Propose the main analysis from the extracted results (AI cost)",prepare_targeted_verification="Prepare the checking table from the proposal (no AI cost)",recommend_screening="AI title/abstract screening (AI cost)",recommend_study_design="Classify included studies by design (AI)",recommend_eligibility="AI full-text eligibility review",recommend_extraction="Extract study and outcome data from full-text PDFs (AI)",discover_pdf_results="Find PDF-reported outcomes (AI)",recommend_risk_of_bias="AI risk-of-bias assessment proposals",prepare_screening="Combine records and remove duplicates (no AI cost)",finalize_screening="Finalize title/abstract screening",find_free_pdfs="Find free PDFs and add them (no AI cost)",register_fulltext="Register full-text PDFs",finalize_included_studies="Finalize eligible studies and Study IDs",prepare_extraction="Prepare human extraction forms",finalize_extraction="Finalize human-verified extraction data",prepare_risk_of_bias="Prepare risk-of-bias review",finalize_evidence="Finalize approved evidence package")
 # Resolve the same canonical data root used by the background Worker.
 # The Shiny server may not have SRMA_WEB_DATA set, and the authorized
 # project view need not expose internal diagnostic_locator paths.
 screening_data_root <- tryCatch(as.character(web_settings()$data_root),
                                  error=function(e) character())
 design_checkpoint_progress<-function(j) {
  if(is.null(j)||!nrow(j)||!"id" %in% names(j))return(NULL)
  job_id<-as.character(j$id[[1L]])
  if(length(job_id)!=1L||is.na(job_id)||!grepl("^[0-9a-fA-F]{32}$",job_id))return(NULL)
  root<-screening_data_root
  if(length(root)!=1L||is.na(root)||!nzchar(root)||!dir.exists(root))return(NULL)
  job_dir<-file.path(root,"jobs",job_id)
  if(!dir.exists(job_dir))return(NULL)
  attempts<-list.files(job_dir,full.names=TRUE,recursive=FALSE)
  attempts<-attempts[dir.exists(attempts)&grepl("^[0-9a-fA-F]{32}$",basename(attempts))]
  paths<-unlist(lapply(attempts,function(a) {
    dir<-file.path(a,"project","results","logs")
    if(!dir.exists(dir))return(character())
    list.files(dir,pattern="^rc286_design_checkpoint_[0-9]{5}[.]rds$",full.names=TRUE)
  }),use.names=FALSE)
  if(!length(paths))return(NULL)
  for(f in paths[order(file.info(paths)$mtime,decreasing=TRUE,na.last=TRUE)]){
    cp<-tryCatch(readRDS(f),error=function(e)NULL)
    if(!is.list(cp)||!is.list(cp$rows)||!is.character(cp$include_ids))next
    total<-length(cp$include_ids);done<-length(cp$rows)
    if(done>total||total<1L)next
    ids<-vapply(cp$rows,function(r)as.character(r$screening_id %||b2% ""),character(1))
    if(!identical(ids,head(cp$include_ids,done)))next
    return(list(completed=done,total=total,pct=round(100*done/total,1),
      mtime=file.info(f)$mtime[[1L]]))
  }
  NULL
 }
 screening_checkpoint_progress<-function(j){
  if(is.null(j)||!nrow(j)||!"id" %in% names(j))return(NULL)
  job_id<-as.character(j$id[[1L]])
  if(length(job_id)!=1L||is.na(job_id)||!grepl("^[0-9a-fA-F]{32}$",job_id))return(NULL)
  root<-screening_data_root
  if(length(root)!=1L||is.na(root)||!nzchar(root)||!dir.exists(root))return(NULL)
  # Only inspect attempts under this authorized Job ID; never trust a path from the browser.
  job_dir<-file.path(root,"jobs",job_id)
  if(!dir.exists(job_dir))return(NULL)
  attempts<-list.files(job_dir,full.names=TRUE,recursive=FALSE)
  attempts<-attempts[dir.exists(attempts)&grepl("^[0-9a-fA-F]{32}$",basename(attempts))]
  if(!length(attempts))return(NULL)
  files<-file.path(attempts,"project","results","logs","agent_screening_checkpoint.csv")
  files<-files[file.exists(files)]
  if(!length(files))return(NULL)
  files<-files[order(file.info(files)$mtime,decreasing=TRUE,na.last=TRUE)]
  for(f in files){
   d<-tryCatch(utils::read.csv(f,stringsAsFactors=FALSE,check.names=FALSE),
               error=function(e)NULL)
   if(is.null(d))next
   raw_rows<-nrow(d)
   has_validation<-all(c("screening_id","validation_status") %in% names(d))
   if(has_validation){
    # Match the Worker's resume-count contract exactly: valid unique screening IDs.
    ok<-!is.na(d$screening_id)&nzchar(trimws(as.character(d$screening_id)))&
        as.character(d$validation_status)=="valid"
    ok[is.na(ok)]<-FALSE
    valid_rows<-sum(ok)
    completed<-length(unique(as.character(d$screening_id[ok])))
    nonvalid_rows<-raw_rows-valid_rows
    duplicate_valid_rows<-valid_rows-completed
   }else{
    # Legacy CSV lacking validation metadata: rows are NOT verified decisions.
    completed<-raw_rows
    valid_rows<-NA_integer_
    nonvalid_rows<-NA_integer_
    duplicate_valid_rows<-NA_integer_
   }
   x<-packet()
   total<-if(!is.null(x)&&!is.null(x$tables$Reviewer_1))
     length(x$tables$Reviewer_1) else NA_integer_
   pct<-if(is.finite(total)&&total>0)round(100*completed/total,1) else NA_real_
   mtime<-tryCatch(file.info(f)$mtime[[1L]],error=function(e)NA)
   return(list(completed=completed,total=total,pct=pct,mtime=mtime,
               raw_rows=raw_rows,has_validation=has_validation,
               valid_rows=valid_rows,nonvalid_rows=nonvalid_rows,
               duplicate_valid_rows=duplicate_valid_rows))
  }
  NULL
 }
 # Keep raw saved rows separate from the valid-unique count used for resume.
 screening_checkpoint_note<-function(cp){
  if(is.null(cp))return(NULL)
  if(!isTRUE(cp$has_validation))return(shiny::p(
   style="font-size:0.9em;margin-top:4px;",
   paste0(cp$raw_rows," decisions saved so far (not yet checked).")))
  parts<-paste0(cp$completed," decisions saved")
  extra<-cp$nonvalid_rows+cp$duplicate_valid_rows
  if(extra>0L)parts<-paste0(parts,"; ",extra," repeated or unusable entries are not counted")
  shiny::p(style="font-size:0.9em;margin-top:4px;",paste0(parts,"."))
 }
 design_summary<-shiny::reactive({web_b2_ui_design_summary(packet())})
 # One cached authorized project view per refresh cycle; avoid multiple
 # SQLite read connections for every status/list/button reactive.
 job_view<-shiny::reactive({
  shiny::req(input$project)
  shiny::invalidateLater(2000,session)
  refresh() # an approval or a new version shows at once
  safe(request("view",list(project_id=input$project)))
 })
 saved_history<-shiny::reactive({
  x<-packet()
  if(is.null(x)||is.null(input$project))return(data.frame(id=character(),operation=character(),source_version=character()))
  view<-job_view()
  if(is.null(view))return(data.frame(id=character(),operation=character(),source_version=character()))
  web_b2_ui_saved_job_history(x,view$jobs)
 })
 # Where the selected version stands (step guide at the top, next step at the
 # end). It follows the polled view; it is drawn again only when it changes.
 evidence_now<-shiny::reactiveVal(NULL)
 stage_pending<-shiny::reactive(web_b2_ui_stage_pending(packet()))
 shiny::observe({
  view<-job_view();shiny::req(view,input$version)
  h<-saved_history()
  x<-packet()
  now<-web_b2_ui_now(view,input$version,as.character(h$operation),labels,
    human_screening_pending=web_b2_ui_screening_pending(x),
    fulltext_pending=if(!is.null(x)&&identical(x$stage,"FULLTEXT"))web_b2_ui_fulltext_pending(x),stage_pending=stage_pending())
  if(!identical(now,shiny::isolate(evidence_now())))evidence_now(now)
 })
 output$evidence_is_evidence_version<-shiny::reactive({
  now<-evidence_now();!is.null(now)&&now$step>=2L
 })
 shiny::outputOptions(output,"evidence_is_evidence_version",suspendWhenHidden=FALSE)
 output$evidence_guide<-shiny::renderUI(web_b2_ui_guide(evidence_now()))
 output$evidence_start_ui<-shiny::renderUI({
  now<-evidence_now();if(is.null(now)||now$step!=1L)return(NULL)
  shiny::div(class="srma-ev-start",
   shiny::div(class="srma-ev-section","1. Start"),
   if(identical(now$kind,"open"))shiny::actionButton("evidence_open_child","Open the screening version",class="btn-primary")
   else shiny::actionButton("evidence_start","Start screening from the checked database files",
     class=if(identical(now$kind,"start"))"btn-primary" else NULL,
     disabled=if(!identical(now$kind,"start"))NA else NULL,
     title=if(!identical(now$kind,"start"))"Finish Search & Import first." else NULL))
 })
 output$evidence_next_step<-shiny::renderUI({
  now<-evidence_now();if(is.null(now))return(NULL)
  shiny::div(class=paste("srma-ev-now srma-ev-next",paste0("srma-ev-now-",now$kind)),
   shiny::strong("Next: "),web_b2_ui_now_text(now),web_b2_ui_start_next(now))
 })
 # Step B follows the step named under Now, until the researcher chooses another.
 shiny::observeEvent(evidence_now(),{
  now<-evidence_now();x<-packet()
  if(is.null(x)||is.null(now)||!isTRUE(now$ready))return()
  if(!identical(unname(web_b2_operations()[now$operation]),x$stage))return()
  if(!identical(input$evidence_operation,now$operation))
   shiny::updateSelectInput(session,"evidence_operation",selected=now$operation)
 },priority=-20)
 shiny::observeEvent(input$evidence_open_child,{
  now<-evidence_now();shiny::req(now,identical(now$kind,"open"))
  saved(list(project_id=input$project,version_id=now$target),auto_load=TRUE,return_kind="OPEN")
 })
 # An evidence version opens by itself; Reload is only for a version that
 # changed elsewhere.
 shiny::observeEvent(list(input$project,input$version),{
  shiny::req(input$project,input$version)
  if(!is.null(pending_import_load()))return()
  view<-safe(request("view",list(project_id=input$project)))
  if(is.null(view))return()
  vs<-view$versions
  if(!is.data.frame(vs)||!"evidence_stage" %in% names(vs))return()
  row<-vs[vs$id==input$version,,drop=FALSE]
  if(nrow(row)==1L&&nzchar(as.character(row$evidence_stage[[1L]]))&&is.null(shiny::isolate(packet())))load()
 },priority=-10)
 # A step started on this page is saved automatically once it completes, so the
 # researcher does not have to press Save after every Start. Saving only keeps
 # the result as a new version; every approval is still asked for as before.
 # Results of steps started elsewhere, or after the researcher moved to another
 # version, are left for the Save button.
 auto_save_ids<-shiny::reactiveVal(character())
 shiny::observe({
  ids<-auto_save_ids();if(!length(ids))return()
  view<-job_view();if(is.null(view)||is.null(view$jobs)||!nrow(view$jobs))return()
  j<-view$jobs[view$jobs$id %in% ids,,drop=FALSE]
  finished<-j[j$state %in% c("COMPLETE","FAILED","USER_ACTION_REQUIRED","CANCELLED"),,drop=FALSE]
  if(!nrow(finished))return()
  auto_save_ids(setdiff(ids,as.character(finished$id)))
  ok<-finished[finished$state=="COMPLETE" & finished$operation %in% names(web_b2_operations()) &
    finished$version_id==shiny::isolate(input$version %||b2% ""),,drop=FALSE]
  if(nrow(ok)!=1L)return()
  if(ok$id[[1L]] %in% shiny::isolate(saved_history())$id)return()
  result<-safe(request("evidence_accept",list(project_id=shiny::isolate(input$project),
    version_id=as.character(ok$version_id[[1L]]),job_id=as.character(ok$id[[1L]]))))
  if(is.null(result)){
    session$sendCustomMessage("srmaTargetOutcomeSaveButton",list(id="evidence_pdf_discover_save",disabled=FALSE,label="Save the results found"))
    return()
  }
  op<-as.character(ok$operation[[1L]])
  saved(result,auto_load=TRUE,return_kind=if(identical(op,"discover_pdf_results"))"DISCOVERY" else "PROCESSING")
 })
 names_table<-c(Verification_Plan="Focused verification plan",Included_Not_Targeted="Included studies not selected for focused verification",Audit_Checks="Additional study and cohort audit checks",Advisory_Meta_Analysis_Sets="Recommended meta-analysis study sets",Advisory_Outcome_Harmonization="Suggested outcome definitions and time windows",Advisory_Study_Roles="Recommended study roles",AI_study_characteristics="AI-extracted study characteristics (read-only)",AI_group_characteristics="AI-extracted treatment group characteristics (read-only)",AI_outcome_data="AI-extracted outcomes and effect data (read-only)",Reviewer_1="AI Reviewer 1 (read-only)",AI_Study_Design="AI study-design triage (Include only)",Reviewer_2="Human Reviewer 2",Author_Final_Review="Full-text eligibility and Study IDs",Target_Study_Verification="Study characteristics — human review",Target_Outcome_Verification="Outcome values — human review",Signalling_Questions="Bias assessment questions",Domain_Review="Bias assessment by domain",Overall_Review="Overall bias assessment")
 output$evidence_gate_ui<-shiny::renderUI({
  refresh()
  shiny::req(input$project,input$version)
  x<-safe(request("view",list(project_id=input$project)))
  if(is.null(x)||is.null(x$gates)||!nrow(x$gates))return(NULL)
  g<-x$gates[
    x$gates$version_id==input$version &
    x$gates$status=="PENDING" &
    grepl("^b2_",x$gates$gate_type),
    ,drop=FALSE
  ]
  if(!nrow(g))return(
    shiny::div(
      style="border-left:4px solid #15803d;background:#f0fdf4;padding:10px 14px;margin:10px 0 14px;border-radius:6px;",
      shiny::strong("✓ Ready to continue"),
      shiny::span(" — No human approval is pending for this saved version."),
      web_b2_ui_start_next(evidence_now()),
      if(identical(evidence_now()$kind,"running"))shiny::p(style="margin:6px 0 0;",web_b2_ui_now_text(evidence_now()))
    )
  )
  gate_labels<-c(
    b2_protocol="Approve screening start",
    b2_screening="Approve title/abstract screening",
    b2_inclusion="Approve final included studies",
    b2_extraction="Approve verified data extraction",
    b2_rob="Approve risk-of-bias assessment"
  )
  labs<-unname(gate_labels[g$gate_type])
  miss<-is.na(labs)
  if(any(miss))labs[miss]<-gsub("_"," ",g$gate_type[miss])
  # Not its turn yet: no form, only when it opens.
  waits<-web_b2_ui_gate_waits(packet(),g$gate_type[[1L]])
  # A step that is running, unsaved or failed comes before the named work.
  if(nzchar(waits)&&isTRUE(evidence_now()$kind %in% c("running","save","retry")))
    waits<-shiny::tagList(shiny::span("It opens at the end of this stage. Now:")," ",web_b2_ui_now_text(evidence_now()))
  if(inherits(waits,"shiny.tag.list")||nzchar(waits))return(shiny::div(
    style="border-left:4px solid #cbd5e1;background:#f8fafc;color:#64748b;padding:10px 14px;margin:10px 0 14px;border-radius:6px;",
    shiny::strong("Nothing to approve yet"),
    shiny::p(style="margin:4px 0 0;",shiny::span("Later approval:")," ",shiny::span(labs[[1L]])),
    shiny::p(style="margin:2px 0 0;",waits)))
  shiny::div(
    style="border-left:4px solid #d97706;background:#fff7ed;padding:12px 14px;margin:10px 0 14px;border-radius:6px;",
    shiny::strong("! ACTION REQUIRED — Human approval needed"),
    shiny::p("This saved version requires your approval before the next scientific processing step."),
    shiny::selectInput(
      "evidence_gate","Pending human review",
      choices=stats::setNames(g$id,labs),
      selected=if(nrow(g))g$id[[1L]] else character()
    ),
    shiny::selectInput(
      "evidence_gate_decision","Your decision",
      c("Choose a decision"="","Approve"="APPROVED","Reject"="REJECTED")
    ),
    shiny::textAreaInput("evidence_gate_rationale","Reason / rationale",rows=2),
    shiny::actionButton("evidence_gate_record","Record Human decision",class="btn-primary")
  )
 })
 shiny::observeEvent(input$evidence_gate_record,{
  shiny::req(input$project,input$version,input$evidence_gate)
  decision<-input$evidence_gate_decision %||b2% ""
  rationale<-trimws(input$evidence_gate_rationale %||b2% "")
  if(!decision %in% c("APPROVED","REJECTED")||!nzchar(rationale)){
    notice("Choose Approve or Reject and provide a rationale.")
    return()
  }
  x<-safe(request("view",list(project_id=input$project)))
  if(is.null(x)||is.null(x$gates)||!nrow(x$gates))return()
  valid<-x$gates$id==input$evidence_gate &
    x$gates$version_id==input$version &
    x$gates$status=="PENDING" &
    grepl("^b2_",x$gates$gate_type)
  if(!any(valid)){
    notice("This approval is no longer open for this version. Reload the version.")
    return()
  }
  waits<-web_b2_ui_gate_waits(packet(),x$gates$gate_type[valid][[1L]])
  if(nzchar(waits)){notice(waits);return()}
  done<-safe({
    request("decide_gate",list(
      project_id=input$project,
      gate_id=input$evidence_gate,
      decision=decision,
      rationale=rationale
    ))
    TRUE
  })
  if(isTRUE(done)){
    refresh(refresh()+1L)
    shiny::updateSelectInput(session,"evidence_gate_decision",selected="")
    shiny::updateTextAreaInput(session,"evidence_gate_rationale",value="")
    notice(if(identical(decision,"APPROVED"))"Approved and saved. The next step is shown in the approval box." else
      "Human decision recorded for this exact evidence version.")
  }
 })

 load<-function(){x<-safe(request("evidence_view",list(project_id=input$project,version_id=input$version)));packet(x);x}
 selected<-shiny::reactive({x<-packet();shiny::req(x,input$evidence_table,input$evidence_row);rows<-x$tables[[input$evidence_table]];hits<-Filter(function(a)identical(a$.row_id,input$evidence_row),rows);shiny::req(length(hits)==1);hits[[1]]})
 saved<-function(v,auto_load=FALSE,return_table=NULL,return_row=NULL,return_kind=NULL,
                 previous_ids=NULL,source_screening_id=NULL){if(!is.null(v)){
  packet(NULL)
  refresh(refresh()+1L)
  all<-safe(request("view",list(project_id=v$project_id)))
  if(isTRUE(auto_load)){
   pending_import_load(list(project_id=as.character(v$project_id),
                            version_id=as.character(v$version_id),
                            return_table=return_table,return_row=return_row,
                            return_kind=return_kind,previous_ids=previous_ids,
                            source_screening_id=source_screening_id))
  }
  if(!is.null(all)&&nrow(all$versions)){
   choices<-stats::setNames(all$versions$id,all$versions$label)
   session$onFlushed(function(){
    shiny::updateSelectInput(session,"version",choices=choices,selected=v$version_id)
   },once=TRUE)
  }
  if(!isTRUE(auto_load))
   notice("Saved a new evidence version. The new version is selected automatically; load it to continue. Pending approvals must be decided explicitly.")
 }}
 shiny::observeEvent(list(input$project,input$version),packet(NULL))
 # Auto-load the exact immutable version produced by Human Excel or PDF intake.
 # Run AFTER the generic version-change reset; never race packet(NULL).
 shiny::observeEvent(input$version,{
  target<-pending_import_load()
  if(is.null(target)||!identical(as.character(input$project),target$project_id)||
     !identical(as.character(input$version),target$version_id))return()
  pending_import_load(NULL)
  x<-safe(request("evidence_view",list(project_id=target$project_id,
                                       version_id=target$version_id)))
  if(is.null(x)){
   if(identical(target$return_kind,"OPEN"))
    notice("The screening version is selected but did not open. Click Reload this version.")
   else if(identical(target$return_kind,"PDF"))
    notice("PDF saved in a new Evidence Version, but automatic loading failed. Load selected evidence version; do not upload the same PDF again.")
   else if(identical(target$return_kind,"HUMAN_EDIT"))
    notice("Human edit saved in a new Evidence Version, but automatic loading failed. Load selected evidence version; do not re-enter the decision.")
   else if(identical(target$return_kind,"OUTCOME_ADD"))
    notice("The new outcome row was saved, but this Evidence Version could not be loaded automatically. Load selected evidence version; do not add the row twice.")
   else if(identical(target$return_kind,"DISCOVERY"))
    notice("PDF Discovery was saved, but the Evidence Version did not load automatically. Click Load selected evidence version; do not rerun AI.")
   else if(identical(target$return_kind,"INVENTORY"))
    target_save_feedback("inventory","error","Selected outcomes were saved, but the new Evidence Version did not load. Click Load selected evidence version; do not save again.",target$version_id,target$project_id)
   else if(identical(target$return_kind,"HARMONIZATION"))
    target_save_feedback("harmonization","error","Common outcomes were saved, but the new Evidence Version did not load. Click Load selected evidence version; do not save again.",target$version_id,target$project_id)
   else if(identical(target$return_kind,"SYNTHESIS_PLAN"))
    notice("Synthesis decisions were saved, but the new Evidence Version did not load. Click Load selected evidence version; do not save again.")
   else if(identical(target$return_kind,"FINAL_STUDY_SELECTION"))
    notice("The study selection was saved, but the new Evidence Version did not load. Click Load selected evidence version; do not save again.")
   else if(identical(target$return_kind,"PROCESSING"))
    notice("The finished step was saved in a new version, but it did not load automatically. Click Load selected evidence version; do not start the step again.")
   else if(identical(target$return_kind,"SYNTHESIS_EXECUTION"))
    notice("Automatic synthesis was saved, but the Evidence Version did not load. Load the latest version; do not regenerate.")
   else
    notice("Human Excel was saved, but this Evidence Version could not be loaded automatically. Use Load selected evidence version; do NOT import again.")
   return()
  }
  packet(x)
  if(identical(target$return_kind,"OPEN"))return()
  if(identical(target$return_kind,"PROCESSING")) {
    notice("The finished step was saved as a new version and loaded. Approve it below if asked, then choose the next step.")
    return()
  }
  # A final study selection is not a screening import: report its own result
  # and never fall through to the title/abstract Excel summary below.
  if(identical(target$return_kind,"FINAL_STUDY_SELECTION")) {
    n<-length(x$final_study_selection$study_ids %||b2% list())
    ok<-identical(x$final_study_selection$status,"HUMAN_CONFIRMED") && n>0L
    msg<-if(ok)paste0("Final study selection saved and loaded: ",n," stud",if(n==1L)"y" else "ies",". Continue to Step 2.") else
      "A new Evidence Version was created, but the study selection requires review. Do not save twice."
    final_study_feedback(list(version_id=target$version_id,kind=if(ok)"ok" else "error",text=msg))
    notice(msg)
    return()
  }
  if(identical(target$return_kind,"DISCOVERY")) {
    ready<-tryCatch(isTRUE(web_b2_discovery_ready(x)),error=function(e)FALSE)
    if(ready) {
      n<-length(x$pdf_result_discovery$results %||b2% list())
      notice(paste0("PDF Discovery saved and loaded: ",n,
        " paper-reported results. Review Step 2; AI results are not Human approvals."))
    } else if(identical(x$pdf_result_discovery$status,"PARTIAL")) {
      # Discovery runs in fixed-size batches; a PARTIAL result is expected
      # progress, not a failure. Tell the user to continue, not to stop.
      done<-length(x$pdf_result_discovery$report_checksums %||b2% list())
      total<-length(web_b2_final_active_reports(x,TRUE))
      notice(paste0("PDF results saved for ",done," of ",total,
        " PDFs (processed in batches). Click 'Find results in PDFs' again to scan the remaining ",
        max(total-done,0L)," PDF(s)."))
    } else {
      notice("PDFs saved and version loaded, but some PDFs need checking. Do not run the AI again.")
    }
    return()
  }
  if(identical(target$return_kind,"INVENTORY")) {
    ok<-identical(x$result_inventory_selection$status,"HUMAN_SELECTED")
    n<-length(x$result_inventory_selection$group_ids %||b2% list())
    msg<-if(ok)paste0("Selected outcomes saved and loaded: ",n,
      ". Continue to Step 3 — Common outcomes.") else
      "A new Evidence Version was created, but the selected outcome state requires review. Do not save twice."
    target_save_feedback("inventory",if(ok)"ok" else "error",msg,
      target$version_id,target$project_id)
    return()
  }
  if(identical(target$return_kind,"HARMONIZATION")) {
    ok<-identical(x$human_outcome_harmonization$status,"HUMAN_CONFIRMED")
    n<-length(x$human_outcome_harmonization$mappings %||b2% list())
    msg<-if(ok)paste0("Common outcomes saved and loaded: ",n,
      ". All numerical values still require separate Human Verification.") else
      "A new Evidence Version was created, but the common outcome state requires review. Do not save twice."
    target_save_feedback("harmonization",if(ok)"ok" else "error",msg,
      target$version_id,target$project_id)
    return()
  }
  if(identical(target$return_kind,"SYNTHESIS_PLAN")) {
    ok<-identical(x$synthesis_plan$status,"HUMAN_CONFIRMED")
    n<-length(x$synthesis_plan$decisions %||b2% list())
    synthesis_feedback(list(version_id=target$version_id,project_id=target$project_id,
      kind=if(ok)"ok" else "error",text=if(ok)
      paste0("Synthesis plan and automated source-indexed outputs saved and loaded for ",n,
        " timepoint-specific sets. Quantitative candidates still need Human Numeric Verification.")
      else "The new version loaded, but synthesis plan integrity must be reviewed."))
    return()
  }
  if(identical(target$return_kind,"SYNTHESIS_EXECUTION")) {
    done<-is.list(x$synthesis_execution) &&
      identical(x$synthesis_execution$status,"AUTO_PREPARED")
    synthesis_execution_feedback(list(kind=if(done)"ok" else "error",
      text=if(done)"Synthesis matrix and structured narrative draft saved and loaded; unverified numbers remain flagged."
        else "Synthesis output could not be confirmed. Do not repeat the operation; inspect the saved version.",
      project_id=target$project_id,version_id=target$version_id))
    return()
  }
  if(isTRUE(target$return_kind %in% c("PDF","HUMAN_EDIT","OUTCOME_ADD"))){
   restore<-if(identical(target$return_kind,"PDF"))
    web_b2_ui_pdf_restore_target(x$stage,x$tables,target$return_row)
   else if(identical(target$return_kind,"OUTCOME_ADD"))
    web_b2_ui_new_outcome_restore_target(x$stage,x$tables,target$previous_ids,
      target$return_row,target$source_screening_id)
   else web_b2_ui_human_edit_restore_target(x$stage,x$tables,target$return_table,target$return_row)
   if(is.null(restore)){
    if(identical(target$return_kind,"OUTCOME_ADD"))
     notice("The new Evidence Version is loaded, but the exact new outcome row could not be identified safely. Select the new row from All records; do not add it again.")
    else
     notice("New Evidence Version was loaded, but the previously selected review row is not available. Choose the appropriate Review section and record again.")
    return()
   }
   # Restore both the section and row after the version-reset observer.
   # Human decisions already saved in this immutable version remain editable.
   session$onFlushed(function(){
    shiny::updateSelectInput(session,"evidence_table",selected=restore$table)
    shiny::updateSelectInput(session,"evidence_row",selected=restore$row_id)
   },once=TRUE)
   if(identical(target$return_kind,"PDF")){
    hit<-Filter(function(a)identical(a$.row_id,restore$row_id),x$tables$Author_Final_Review %||b2% list())
    sid<-if(length(hit))as.character(hit[[1]]$screening_id %||b2% "") else ""
    study<-if(length(hit))as.character(hit[[1]]$study_id %||b2% "") else ""
    if(nzchar(sid)&&nzchar(study))sid<-paste0(sid," (",study,")")
    notice(if(nzchar(sid))paste0("Full-text PDF saved for ",sid,". The new Evidence Version is loaded; select the next report to upload another PDF.")
      else "Full-text PDF saved. The new Evidence Version is loaded; select the next report to upload another PDF.")
   }
   else if(identical(target$return_kind,"OUTCOME_ADD"))
    notice("Blank outcome/timepoint row added and selected. Only report identity was retained; no AI numbers, outcome name, or Human approval was inherited. Enter a single outcome name, then select an AI source explicitly.")
   else
    notice("Human entry saved in a new Evidence Version. The saved record is loaded and remains editable; select another record to continue.")
   return()
  }
  shiny::updateSelectInput(session,"evidence_table",selected="Reviewer_2")
  result<-web_b2_ui_final_screening_counts(x)
  if(is.null(result))notice("Human Excel saved; load this version to verify the screening summary.")
  else if(!isTRUE(result$consistent))notice("Human Excel saved, but final screening counts need verification before finalization.")
  else notice(paste0("Human decisions imported and saved — Include ",result$human_include,
                      ", Exclude ",result$human_exclude,
                      ", policy Exclude ",result$policy_only,
                      ", AI-only Exclude ",result$ai_only,
                      ", pending ",result$pending,". New Evidence Version is loaded."))
 },priority=-100,ignoreInit=TRUE)
 shiny::observeEvent(input$evidence_refresh,{load()})
 shiny::observeEvent(input$evidence_start,{v<-safe(request("evidence_start",list(project_id=input$project,version_id=input$version)));if(!is.null(v)){saved(v,auto_load=TRUE,return_kind="OPEN");notice("Screening started in a new version, which is now open. Next: approve the screening start in Step A.")}})
 output$evidence_stage<-shiny::renderText({x<-packet();if(is.null(x))return("This version has not opened yet. Click Reload this version.");stages<-c(INPUT="Research setup",SCREENING="Title and abstract screening",FULLTEXT="Full-text eligibility",INCLUDED="Included studies",EXTRACTION="Data extraction and human verification",VERIFIED="Verified research data",ROB="Risk-of-bias review",READY="Approved evidence package");stage<-as.character(x$stage %||b2% "");friendly<-unname(stages[stage]);if(length(friendly)!=1L||is.na(friendly))friendly<-"Current research step";paste("Current step:",friendly,"— review evidence, save decisions, then continue.")})
 output$evidence_progress<-shiny::renderTable({x<-packet();shiny::req(x);do.call(rbind,lapply(names(x$tables),function(t){rows<-x$tables[[t]];data.frame(Section=unname(names_table[t]) %||b2% t,Rows=length(rows),Human_entries=sum(vapply(rows,function(a)!is.null(a$.actor) && !identical(a$.actor,"AI_AGENT_REVIEWER_1"),logical(1))),Verified=sum(vapply(rows,function(a)identical(a$verification_status,"Verified"),logical(1))))}))})
 output$evidence_dedup_summary<-shiny::renderUI({
  x<-packet()
  d<-web_b2_dedup_summary_rows(x$search_dedup_counts)
  if(is.null(d))return(NULL)
  shiny::div(style="margin:8px 0 14px;",
   shiny::tags$strong("Records found and duplicates removed"),
   shiny::tags$table(class="table table-condensed",style="width:auto;margin-top:4px;",
    shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Step"),shiny::tags$th(style="text-align:right;","Records"))),
    shiny::tags$tbody(lapply(seq_len(nrow(d)),function(i)shiny::tags$tr(
     style=if(d$emphasis[i])"font-weight:700;" else NULL,
     shiny::tags$td(d$step[i]),shiny::tags$td(style="text-align:right;",d$records[i]))))))
 })
 output$evidence_screening_summary<-shiny::renderUI({
  x<-packet()
  if(is.null(x) || is.null(x$tables$AI_Screening))return(NULL)
  rows<-x$tables$AI_Screening
  s<-if(!is.null(x$ai_screening_aggregate))unlist(x$ai_screening_aggregate,use.names=TRUE) else web_b2_screening_counts(rows)
  web_b2_screening_summary_panel(
   "AI title/abstract screening — saved version",
   "AI Reviewer 1 recommendations; Human Reviewer 2 decisions are recorded separately.",s)
 })
 output$evidence_final_import_summary<-shiny::renderUI({
  x<-packet()
  c<-web_b2_ui_final_screening_counts(x)
  if(is.null(c))return(NULL)
  # These are Human-selected *screening* includes. Full-text eligibility and
  # analysis-ready endpoint checks still determine quantitative meta-analysis.
  included<-Filter(function(r) {
    actor<-as.character(r$.actor %||b2% "")
    identical(as.character(r$decision %||b2% ""),"Include") &&
      length(actor)==1L && !is.na(actor) && nzchar(trimws(actor)) &&
      !identical(actor,"AI_AGENT_REVIEWER_1")
  },x$tables$Reviewer_2)
  included_lines<-lapply(seq_len(min(length(included),15L)),function(i) {
    r<-included[[i]]
    id<-as.character(r$screening_id %||b2% "")
    title<-as.character(r$title %||b2% "")
    shiny::tags$li(
      shiny::tags$span(class="srma-includes-id",id),
      if(nzchar(title))paste0(" — ",title) else "")
  })
  entries<-c(
   "Human Reviewer 2 — Include"=c$human_include,
   "Human Reviewer 2 — Exclude"=c$human_exclude,
   "Policy-only Exclude"=c$policy_only,
   "AI-only Exclude"=c$ai_only,
   "Final Include"=c$total_include,
   "Final Exclude"=c$total_exclude,
   "Pending"=c$pending,
   "Total screened"=c$total)
  shiny::div(style="border:1px solid #cbd5e1;border-radius:12px;padding:15px 17px;margin:12px 0;background:#fff;box-shadow:0 1px 4px rgba(24,52,82,.05);",
   shiny::strong("Final title/abstract screening — imported Human decisions"),
   shiny::p(paste0("Evidence Version ",substr(input$version %||b2% "",1,10),
                   " | Researcher exclusion policy: ",c$policy,
                   " | Human-reviewed ",c$human_reviewed," records")),
   shiny::tags$table(class="table table-sm",shiny::tags$tbody(
    lapply(names(entries),function(label)shiny::tags$tr(
     shiny::tags$td(label),shiny::tags$td(format(entries[[label]],big.mark=",")))))),
   if(isTRUE(c$consistent) && length(included))
    shiny::tags$details(class="srma-includes-accordion",open=if(length(included)<=5L)"open" else NULL,
      shiny::tags$summary(
       shiny::tags$span(class="srma-includes-count",paste0(length(included)," included")),
       shiny::tags$span(class="srma-includes-label","Human Reviewer 2 screening Includes"),
       shiny::tags$span(class="srma-includes-hint","Click to expand or collapse study IDs and titles")
      ),
      shiny::tags$ol(class="srma-includes-list",included_lines),
      if(length(included)>15L)shiny::p(paste0("Showing the first 15 of ",length(included)," records.")),
      shiny::p("These records proceed to full-text eligibility; only full-text-eligible studies with analysis-ready data can enter meta-analysis.")),
   if(isTRUE(c$consistent))
    shiny::p("Saved decision rows and import audit counts agree. A separate Human approval is required before finalization.")
   else shiny::p(style="color:#b91c1c;",
                 "Saved rows and import audit totals do not agree, or some decisions remain pending. Review before finalization.")
  )
 })
 output$evidence_selective_excel_ui<-shiny::renderUI({
  x<-packet()
  if(is.null(x)||!identical(x$stage,"SCREENING")||!length(x$tables$AI_Screening))return(NULL)
  # An imported, immutable Human Reviewer 2 decision set is already final for
  # title/abstract screening. Do not show another upload/Import workflow.
  # Keep the pending Human Gate separate, and do not bypass full-text eligibility.
  if(!is.null(x$screening_excel_review)) {
    c<-web_b2_ui_final_screening_counts(x)
    return(shiny::div(
      style="border:1px solid #cbd5e1;border-radius:8px;padding:14px;margin:12px 0;background:#f8fafc;",
      shiny::strong("Human Reviewer 2 — final decisions saved"),
      if(!is.null(c) && isTRUE(c$consistent))
        shiny::p(paste0("Screening decisions COMPLETE: ",c$human_include,
          " Human Include, ",c$human_exclude," Human Exclude, ",
          c$policy_only," policy-only Exclude, ",c$ai_only,
          " AI-only Exclude. Pending: ",c$pending,"."))
      else shiny::p(style="color:#b91c1c;",
        "Import counts require verification; do not finalize screening."),
      shiny::p("The Excel was already imported into this Evidence Version. Do not upload or import it again."),
      shiny::p("Next: approve title/abstract screening, then finalize it to start full-text review. Screening Include does not automatically mean inclusion in quantitative meta-analysis.")
    ))
  }
  z<-web_b2_selective_review_targets(x)
  # Human Review remains optional for non-comparator projects. Do not expose
  # SINGLE_ARM/BOTH before a validated saved design result exists.
  design_ready<-tryCatch({
    d<-web_b2_study_design_validate(x,required=TRUE)
    length(d$ids)==z$count$include && z$count$include>0L
  },error=function(e)FALSE)
  # Every choice is described in words; one that is not offered yet is
  # explained below the list instead of being referred to by a number.
  policy_choices<-c("No extra exclusion (default)"="PASS",
    "Exclude studies without a comparison group"="SINGLE_ARM",
    "Exclude records the AI marked Unclear"="AI_UNCLEAR",
    "Exclude both of these groups"="BOTH")
  if(!design_ready)policy_choices<-policy_choices[policy_choices %in% c("PASS","AI_UNCLEAR")]
  n<-function(v)format(v,big.mark=",",trim=TRUE)
  design_note<-if(design_ready){
    d<-design_summary()
    shiny::p(paste0("Study designs of the AI Include records (AI suggestion): ",
      n(d$counts[["COMPARATIVE"]])," with a comparison group, ",
      n(d$counts[["NON_COMPARATIVE"]])," without, ",n(d$counts[["UNCLEAR"]])," unclear."))
  } else if(z$count$include>0L)shiny::tagList(
    shiny::p("\"Exclude studies without a comparison group\" is not in the list yet, because the AI has not sorted the included studies by design."),
    shiny::p("Only if your protocol requires a comparison group: run \"Classify included studies by design (AI)\" in Step B above (AI cost). The choice then appears here."))
  shiny::div(style="border:1px solid #cbd5e1;border-radius:8px;padding:14px;margin:12px 0;background:#f8fafc;",
    shiny::strong("Human Reviewer 2 — your final decisions in Excel"),
    shiny::p(paste0("The AI screened ",n(z$count$total)," records. You decide on ",n(length(z$review_ids)),
      ": ",n(z$count$include)," the AI marked Include and ",n(z$count$uncertain)," it marked Unclear.")),
    shiny::tags$details(open=if(design_ready)"open" else NULL,
      style="margin:10px 0 14px;border:1px solid #dbe3ec;border-radius:8px;padding:10px 12px;background:#fff;",
      shiny::tags$summary(style="cursor:pointer;","Optional: exclude more records in bulk before your review (leave closed unless your protocol needs it)"),
      shiny::p(style="margin-top:8px;","Nothing extra is excluded unless you choose it here. Choose before you download the Excel file."),
      shiny::selectInput("evidence_comparative_option","Extra bulk exclusion",
        choices=policy_choices,selected="PASS",width="100%"),
      design_note,
      shiny::conditionalPanel("input.evidence_comparative_option && input.evidence_comparative_option != 'PASS'",
        shiny::p("These records are excluded by your rule, without reading each one. Unclear does not mean ineligible: excluding Unclear records needs its own reason in the protocol."),
        shiny::textAreaInput("evidence_comparative_rationale","Why does your protocol allow this? (15+ characters)",
          rows=2,placeholder="Why these exclusions comply with this review's protocol"),
        shiny::checkboxInput("evidence_comparative_confirm",
          "I approve the selected bulk exclusions and accept the risk of omitting eligible studies",FALSE),
        shiny::uiOutput("evidence_comparative_preview"))),
    shiny::p(shiny::strong("1. Download the Excel file.")),
    shiny::downloadButton("evidence_selective_excel_download","Download Human Review Excel"),
    shiny::p(style="margin-top:14px;",shiny::strong("2. Fill in the yellow cells for every record.")),
    shiny::tags$ul(
      shiny::tags$li("Column G: Include or Exclude."),
      shiny::tags$li("Column H: the reason, only when you wrote Exclude."),
      shiny::tags$li("Keep the Screening IDs and the columns as they are. Titles and abstracts may be corrected."),
      shiny::tags$li(paste0("Optional: the AI_Excluded sheet lists the ",n(z$count$exclude),
        " records the AI excluded. Write Include next to any that was excluded by mistake."))),
    shiny::p(shiny::strong("3. Upload the completed file and import it (one time only).")),
    shiny::fileInput("evidence_selective_excel_file","Upload completed Human Review XLSX",accept=".xlsx"),
    shiny::actionButton("evidence_selective_excel_import","Import final Human decisions",class="btn-primary"),
    shiny::p(style="margin-top:8px;color:#52667a;","An earlier Toolkit template is accepted when its study IDs match this review and the current required rows are complete.")
  )
 })
 output$evidence_comparative_preview<-shiny::renderUI({
  x<-packet();if(is.null(x)||!identical(x$stage,"SCREENING")||!length(x$tables$AI_Screening))return(NULL)
  policy<-input$evidence_comparative_option %||b2% "PASS"
  # Preview does not save an exclusion; rationale is required at download/import.
  p<-tryCatch(web_b2_comparative_policy_targets(x,policy,
    if(identical(policy,"PASS"))"" else "Preview only; researcher approval pending"),
    error=function(e)e)
  if(inherits(p,"error"))return(shiny::p(conditionMessage(p),style="color:#b91c1c;"))
  shiny::div(style="padding:9px;background:#f1f5f9;border-radius:6px;",
    shiny::strong(paste0("With this choice: ",p$counts[["human_review"]]," records to review in Excel; ",
      p$counts[["policy_auto_exclude"]]," extra records excluded in bulk.")),
    shiny::p(paste0("Without a comparison group: ",p$counts[["policy_single_arm"]],
      "; marked Unclear by the AI: ",p$counts[["policy_ai_unclear"]],".")),
    shiny::p("Every record stays in the final audit, and the Excel file lists the bulk exclusions in its Design_Triage sheet."))
 })
 output$evidence_selective_excel_download<-shiny::downloadHandler(
  filename=function()paste0("SRMA_Human_Review_",input$version,".xlsx"),
  content=function(file){x<-packet();shiny::req(x,input$version)
    policy<-input$evidence_comparative_option %||b2% "PASS"
    reason<-if(identical(policy,"PASS"))"" else as.character(input$evidence_comparative_rationale %||b2% "")
    if(!identical(policy,"PASS"))shiny::req(isTRUE(input$evidence_comparative_confirm))
    web_b2_export_selective_excel(x,input$version,file,policy,reason)
  },contentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet")
 shiny::observeEvent(input$evidence_selective_excel_import,{
   shiny::req(input$project,input$version,input$evidence_selective_excel_file)
   policy<-as.character(input$evidence_comparative_option %||b2% "PASS")
   rationale<-if(identical(policy,"PASS"))"" else
     as.character(input$evidence_comparative_rationale %||b2% "")
   approved<-isTRUE(input$evidence_comparative_confirm)
   if(!identical(policy,"PASS") && !approved) {
     shiny::showNotification("Approve the selected comparative exclusions before importing.",type="error")
   } else {
     saved(safe(request("evidence_upload",list(project_id=input$project,
       version_id=input$version,row_id="__SELECTIVE_SCREENING_XLSX_RC28__",
       upload=input$evidence_selective_excel_file,
       comparative_option=policy,comparative_rationale=rationale,
       comparative_approved=approved))),auto_load=TRUE)
   }
 })
 shiny::observeEvent(input$evidence_table,{
  if(identical(input$evidence_table,"Reviewer_2"))
    shiny::updateSelectInput(session,"evidence_queue",selected="ai_priority")
 },ignoreInit=FALSE)
 # Final Study Selection is distinct from historical full-text eligibility.
 # A simple checkbox decision controls all analysis-facing views in this version.
 output$evidence_final_studies_ui<-shiny::renderUI({
  x<-packet();if(is.null(x)||!identical(x$stage,"EXTRACTION")||
    !length(x$included_reports %||b2% list()))return(NULL)
  catalog<-tryCatch(web_b2_final_study_catalog(x),error=function(e)NULL)
  if(is.null(catalog))return(shiny::p("Final Study Selection: unique Study IDs and full-text included reports must be registered first."))
  all_ids<-vapply(catalog,`[[`,character(1),"study_id")
  chosen<-if(is.null(x$final_study_selection))all_ids else
    tryCatch(web_b2_final_active_study_ids(x,TRUE),error=function(e)character())
  labs<-vapply(catalog,function(a)paste0(a$study_id,"  |  ",
    if(length(a$titles))substr(a$titles[[1L]],1L,100L) else "(title unavailable)",
    "  [",paste(a$screening_ids,collapse=", "),"]"),character(1))
  shiny::div(style="border:1px solid #c8d6e7;border-radius:13px;padding:20px;margin:17px 0;background:#f8fbfe;",
   shiny::h3("Step 1 — Final Study Selection (Human confirmation)"),
   shiny::p("Uncheck any study that must NOT enter the Study–Outcome Matrix, Human Outcome Verification or meta-analysis. No exclusion reason is required. The original screening and extraction records remain unchanged."),
   shiny::checkboxGroupInput("evidence_final_study_ids","Final analysis studies",
     choices=stats::setNames(all_ids,labs),selected=chosen),
   shiny::p(if(is.null(x$final_study_selection))
     "Not yet confirmed. Save an explicit final study set before finalizing extraction."
    else paste0("Saved Human selection: ",length(chosen)," of ",length(all_ids),
      " studies in this Evidence Version.")),
   shiny::actionButton("evidence_final_study_save","Save study selection",
     class="btn-primary",onclick="this.disabled=true;this.innerText='Saving…';"),
   shiny::uiOutput("evidence_final_study_feedback")
  )
 })
 output$evidence_final_study_feedback<-shiny::renderUI({
  f<-final_study_feedback()
  if(is.null(f)||!identical(f$version_id,as.character(input$version)))return(NULL)
  col<-if(identical(f$kind,"error"))"#b91c1c" else "#166534"
  shiny::tags$small(style=paste0("display:block;margin-top:8px;color:",col,";"),f$text)
 })
 shiny::observeEvent(input$evidence_final_study_save,{
  x<-packet();shiny::req(x,input$project,input$version,identical(x$stage,"EXTRACTION"))
  current_version<-as.character(input$version)
  restore<-function()session$sendCustomMessage("srmaFinalStudyButton",
    list(disabled=FALSE,label="Save study selection"))
  catalog<-web_b2_final_study_catalog(x)
  valid<-vapply(catalog,`[[`,character(1),"study_id")
  selected_ids<-as.character(input$evidence_final_study_ids %||b2% character())
  if(!length(selected_ids)||anyDuplicated(selected_ids)||!all(selected_ids %in% valid)) {
    final_study_feedback(list(version_id=current_version,kind="error",
      text="Select at least one eligible study."))
    restore()
    return()
  }
  if(!is.null(x$final_study_selection) && identical(sort(selected_ids),
       sort(web_b2_final_active_study_ids(x,TRUE)))) {
    final_study_feedback(list(version_id=current_version,kind="ok",
      text="Already saved — selection unchanged."))
    restore()
    return()
  }
  final_study_feedback(list(version_id=current_version,kind="ok",text="Saving selection…"))
  v<-safe(request("evidence_edit",list(project_id=input$project,version_id=input$version,
    table="__FINAL_STUDY_SELECTION__",row_id="__FINAL_STUDIES__",
    values=list(study_ids_json=as.character(jsonlite::toJSON(selected_ids,auto_unbox=FALSE))))))
  if(is.null(v)) {
    problem<-as.character(notice() %||b2% "")
    if(!nzchar(problem))problem<-"Save failed. Try again; if it happens again, ask your administrator."
    final_study_feedback(list(version_id=current_version,kind="error",text=problem))
    restore()
    return()
  }
  final_study_feedback(list(version_id=current_version,kind="ok",
    text="Selection saved. Opening new Evidence Version…"))
  saved(v,auto_load=TRUE,return_kind="FINAL_STUDY_SELECTION")
  restore()
 })
 # RC28.19: paper-specific PDF results, simple checkboxes. Optional source details
 # stay collapsed, and unextracted protocol-template rows are never repeated.
 output$evidence_proposal_ui<-shiny::renderUI({
  x<-packet();if(is.null(x)||!identical(x$stage,"EXTRACTION")||!is.null(x$result_inventory_selection))return(NULL)
  web_b2_ui_proposal(x,evidence_now())
 })
 # Choosing the results by hand is not part of the engine's order. It stays
 # available, closed, for what the proposal does not cover.
 by_hand<-function(x,ui)if(!is.null(x$result_inventory_selection))ui else
  if(identical(x$targeted_verification_source,"CANONICAL_R25B"))NULL else
  shiny::tags$details(open=if(!is.null(discovery_job()))NA,style="margin:14px 0;",
   shiny::tags$summary(style="cursor:pointer;color:#475569;",
    shiny::span("Choose the results yourself instead (network meta-analysis, narrative synthesis or another question)")," ",
    shiny::strong(web_b2_ui_by_hand_note(x))),ui)
 output$evidence_study_outcome_matrix_ui<-shiny::renderUI({
  x<-packet();if(is.null(x)||!identical(x$stage,"EXTRACTION"))return(NULL)
  if(is.null(x$final_study_selection))return(NULL)
  catalog<-web_b2_final_study_catalog(x)
  chosen<-web_b2_final_active_study_ids(x,TRUE)
  catalog<-Filter(function(r)r$study_id %in% chosen,catalog)
  brief<-function(v,n=170L){v<-as.character(v %||b2% "");
    if(length(v)!=1L||is.na(v))return("")
    substr(gsub("[\r\n\t]+"," ",trimws(v)),1L,n)}
  if(!web_b2_discovery_ready(x)){
    return(by_hand(x,shiny::div(
      style="border:1px solid #dbe3ec;border-radius:9px;padding:15px;margin:14px 0;",
      shiny::h4("Step 2 — Results in each paper"),
      shiny::uiOutput("evidence_pdf_discover_ui"),
      shiny::uiOutput("evidence_pdf_discovery_feedback"),
      shiny::tags$small(style="display:block;margin-top:7px;color:#64748b;",
        "AI processing costs apply. Papers are searched a few at a time. The result is saved automatically when it finishes; if you left this page meanwhile, a Save button appears here."))))
  }
  groups<-web_b2_result_inventory(x)
  old<-as.character(unlist(x$result_inventory_selection$group_ids %||b2% list(),use.names=FALSE))
  blocks<-lapply(catalog,function(study){
    subset<-Filter(function(g)g$screening_id %in% study$screening_ids,groups)
    keys<-vapply(subset,`[[`,character(1),"id")
    labels<-vapply(subset,function(g)paste0(brief(g$reported_name,140L),
      if(nzchar(g$reported_timepoint))paste0(" · ",brief(g$reported_timepoint,45L)) else ""),character(1))
    details<-if(length(subset))shiny::tags$details(style="margin:3px 0 8px 20px;",
      shiny::tags$summary(style="cursor:pointer;color:#64748b;font-size:.88em;","Definitions and PDF sources"),
      shiny::tags$table(class="table table-sm",shiny::tags$tbody(lapply(subset,function(g)
        shiny::tags$tr(shiny::tags$td(brief(g$reported_name,85L)),
          shiny::tags$td(brief(g$reported_definition,150L)),
          shiny::tags$td(brief(g$source_location,80L))))))) else NULL
    shiny::tags$div(style="padding:10px 0;border-bottom:1px solid #edf2f7;",
      shiny::tags$div(style="font-weight:600;margin-bottom:6px;",
        paste0(brief(study$study_id,65L), "  |  ",
          if(length(study$titles))brief(study$titles[[1L]],125L) else "(title unavailable)")),
      if(length(subset))shiny::checkboxGroupInput(
        paste0("evidence_inventory_study_",substr(digest::digest(study$study_id,algo="sha256"),1L,12L)),
        label=NULL,choices=stats::setNames(keys,labels),selected=intersect(keys,old)) else
        shiny::tags$span("No reportable results were identified."),
      details)
  })
  by_hand(x,shiny::div(style="border:1px solid #dbe3ec;border-radius:9px;padding:15px;margin:14px 0;",
    shiny::h4("Step 2 — Results in each paper"),
    shiny::tags$p(style="margin:4px 0 4px;color:#334155;",
      "Select the outcomes you want to analyze in this review (meta-analysis or structured synthesis). If multiple papers report the same target outcome, check it in each paper."),
    shiny::tags$p(style="margin:0 0 12px;color:#64748b;font-size:.92em;",
      "These are analysis targets only. Outcome definitions, timepoints and source numbers require harmonization and human verification before pooling."),
    blocks,
    if(length(groups))shiny::actionButton("evidence_inventory_save", "Save selected outcomes",
      class="btn-primary",onclick="this.disabled=true;this.innerText='Saving…';"),
    shiny::uiOutput("evidence_inventory_feedback"),
    if(!is.null(x$result_inventory_selection))shiny::tags$small(
      style="display:block;margin-top:8px;color:#166534;",
      paste(length(old),"outcomes selected")),
    shiny::uiOutput("evidence_harmonization_ui")))
 })
 # The Step 2 button follows the state of the search, also after a reload.
 discovery_job<-shiny::reactiveVal(NULL)
 shiny::observe({
  view<-job_view()
  j<-web_b2_ui_discovery_job(view$jobs,input$version,as.character(saved_history()$id))
  if(!identical(j,shiny::isolate(discovery_job())))discovery_job(j)
 })
 output$evidence_pdf_discover_ui<-shiny::renderUI({
  x<-packet();if(is.null(x))return(NULL)
  web_b2_ui_discovery_action(discovery_job(),length(x$pdf_result_discovery$report_checksums),length(web_b2_final_active_reports(x,TRUE)))
 })
 # Saved the same way as a step that finished while this page was open.
 shiny::observeEvent(input$evidence_pdf_discover_save,{
  j<-discovery_job()
  if(is.null(j)||!identical(j$state,"COMPLETE"))return()
  auto_save_ids(unique(c(auto_save_ids(),j$id)))
 })
 # The dedicated Step 2 status is independent of the unrelated processing
 # dropdown above Step 1. Poll the *actual* jobs table every two seconds.
 output$evidence_pdf_discovery_feedback<-shiny::renderUI({
  version<-as.character(input$version %||b2% "")
  project<-as.character(input$project %||b2% "")
  f<-pdf_discovery_feedback()
  if(!is.null(f) && (!identical(f$version_id,version) ||
                     !identical(f$project_id,project)))f<-NULL
  j<-NULL
  view<-job_view()
  if(!is.null(view) && is.data.frame(view$jobs) && nrow(view$jobs)) {
    all<-view$jobs
    hit<-all[!is.na(all$version_id)&all$version_id==version &
      !is.na(all$operation)&all$operation=="discover_pdf_results",,drop=FALSE]
    if(nrow(hit)) {
      if(!is.null(f) && nzchar(as.character(f$job_id %||b2% ""))) {
        exact<-hit[!is.na(hit$id)&hit$id==f$job_id,,drop=FALSE]
        if(nrow(exact))hit<-exact else hit<-hit[0L,,drop=FALSE]
      }
      if(nrow(hit)>1L && "created_at" %in% names(hit))
        hit<-hit[order(as.character(hit$created_at),decreasing=TRUE),,drop=FALSE]
      if(nrow(hit))j<-hit[1L,,drop=FALSE]
    }
  }
  if(!is.null(f) && identical(f$state,"SUBMITTING"))return(shiny::tags$small(
    style="display:block;margin-top:8px;","Submitting request…"))
  if(!is.null(f) && identical(f$state,"ERROR"))return(shiny::tags$small(
    style="display:block;margin-top:8px;color:#b91c1c;",f$text))
  if(!is.null(j)) {
    state<-as.character(j$state[[1L]] %||b2% "")
    if(identical(state,"COMPLETE"))return(NULL) # the Save button says it
    detail<-as.character(j$message[[1L]] %||b2% "")
    message<-switch(state,
      QUEUED="Waiting to start.",
      RUNNING="Running — analyzing the selected PDFs.",
      USER_ACTION_REQUIRED=paste0("Action required: ",srma_plain_text(detail)),
      FAILED=paste0("Failed: ",srma_plain_text(detail)),
      srma_plain_text(state))
    color<-if(state %in% c("USER_ACTION_REQUIRED","FAILED"))"#b91c1c" else "#334155"
    return(shiny::tags$small(style=paste0("display:block;margin-top:8px;color:",color,";"),
      message))
  }
  if(is.null(f)||!nzchar(as.character(f$text %||b2% "")))return(NULL)
  col<-if(identical(f$state,"ERROR"))"#b91c1c" else "#334155"
  shiny::tags$small(style=paste0("display:block;margin-top:8px;color:",col,";"),f$text)
 })
 shiny::observeEvent(input$evidence_pdf_discover_run,{
  x<-packet();shiny::req(x,input$project,input$version,
    identical(x$stage,"EXTRACTION"),!is.null(x$final_study_selection))
  p<-as.character(input$project)
  v<-as.character(input$version)
  pdf_discovery_feedback(list(project_id=p,version_id=v,state="SUBMITTING",
    text="Submitting PDF Discovery…",job_id=""))
  id<-safe(request("submit",list(project_id=p,version_id=v,
    operation="discover_pdf_results")))
  if(is.null(id)) {
    problem<-as.character(notice() %||b2% "")
    if(!nzchar(problem))problem<-"Processing could not be started. Try again; if it happens again, ask your administrator."
    pdf_discovery_feedback(list(project_id=p,version_id=v,state="ERROR",
      text=paste0("Not started: ",srma_plain_text(problem)),job_id=""))
    session$sendCustomMessage("srmaPdfDiscoveryButton",
      list(disabled=FALSE,label="Find results in PDFs"))
    return()
  }
  job_id<-as.character(id[[1L]])
  auto_save_ids(unique(c(auto_save_ids(),job_id)))
  pdf_discovery_feedback(list(project_id=p,version_id=v,state="QUEUED",
    text="Waiting to start.",job_id=job_id))
  session$sendCustomMessage("srmaPdfDiscoveryButton",
    list(disabled=TRUE,label="Waiting to start…"))
  shiny::updateSelectInput(session,"evidence_operation",selected="discover_pdf_results")
  notice("Finding results in the PDFs has started. Step 2 shows its progress, and the result is saved automatically when it finishes.")
 })
 # Status is scoped to the exact project and evidence version so stale errors
 # from a previous version never appear as if they apply to another version.
 target_feedback_ui<-function(f) {
   if(is.null(f)||!identical(f$version_id,as.character(input$version %||b2% ""))||
       !identical(f$project_id,as.character(input$project %||b2% "")))return(NULL)
   col<-if(identical(f$kind,"error"))"#b91c1c" else "#166534"
   shiny::tags$small(role="status",style=paste0("display:block;margin:8px 0;color:",col,";"),f$text)
 }
 output$evidence_inventory_feedback<-shiny::renderUI(target_feedback_ui(inventory_feedback()))
 output$evidence_harm_feedback<-shiny::renderUI(target_feedback_ui(harmonization_feedback()))
 shiny::observeEvent(input$evidence_inventory_save,{
  version<-as.character(input$version %||b2% "")
  project<-as.character(input$project %||b2% "")
  done<-function(kind,msg) {
    target_save_feedback("inventory",kind,msg,version,project)
    target_save_button("evidence_inventory_save","Save selected outcomes")
  }
  x<-packet()
  if(is.null(x)||!nzchar(project)||!nzchar(version)||
      !identical(x$stage,"EXTRACTION")||is.null(x$final_study_selection)) {
    done("error","Load the current extraction Evidence Version and confirm Final Study Selection first.")
    return()
  }
  catalog<-tryCatch(web_b2_final_study_catalog(x),error=function(e)NULL)
  if(is.null(catalog)){
    done("error","Study catalog is unavailable in this Evidence Version. Reload the current version.")
    return()
  }
  chosen<-web_b2_final_active_study_ids(x,TRUE)
  selected<-unlist(lapply(Filter(function(r)r$study_id %in% chosen,catalog),function(study)
    as.character(input[[paste0("evidence_inventory_study_",substr(digest::digest(study$study_id,algo="sha256"),1L,12L))]] %||b2% character())),
    use.names=FALSE)
  allowed<-names(web_b2_result_group_lookup(x))
  if(!length(selected)||anyDuplicated(selected)||!all(selected %in% allowed)){
    done("error","Select at least one valid PDF-reported outcome in Step 2 before saving.")
    return()
  }
  previous<-as.character(unlist(x$result_inventory_selection$group_ids %||b2% list(),use.names=FALSE))
  if(identical(sort(selected),sort(previous))){
    done("ok","Already saved — selected outcomes have not changed. No new Evidence Version was created.")
    return()
  }
  target_save_feedback("inventory","ok","Saving selected outcomes…",version,project)
  v<-safe(request("evidence_edit",list(project_id=project,version_id=version,
    table="__RESULT_INVENTORY_SELECTION__",row_id="__RESULT_GROUPS__",
    values=list(result_group_ids_json=as.character(jsonlite::toJSON(selected,auto_unbox=FALSE))))))
  if(is.null(v)){
    problem<-as.character(notice() %||b2% "")
    if(!nzchar(problem))problem<-"The save was rejected. Review the App log for the exact reason."
    done("error",paste0("Selected outcomes not saved: ",problem))
    return()
  }
  target_save_feedback("inventory","ok","Selected outcomes saved. Opening the new Evidence Version…",version,project)
  saved(v,auto_load=TRUE,return_kind="INVENTORY")
  target_save_button("evidence_inventory_save","Save selected outcomes")
 })
 output$evidence_harmonization_ui<-shiny::renderUI({
  x<-packet();if(is.null(x)||!identical(x$stage,"EXTRACTION")||
    !identical(x$result_inventory_selection$status,"HUMAN_SELECTED"))return(NULL)
  selected<-web_b2_result_selected_groups(x)
  old<-x$human_outcome_harmonization$mappings %||b2% list()
  prior<-stats::setNames(old,vapply(old,function(a)as.character(a$group_id),character(1)))
  brief<-function(v,n=200L) {
    v<-as.character(v %||b2% "")
    if(length(v)!=1L||is.na(v))return("")
    substr(trimws(v),1L,n)
  }
  advisory<-x$tables$Advisory_Outcome_Harmonization %||b2% list()
  advisory_panel<-if(length(advisory))shiny::tags$details(
    style="margin:10px 0;padding:10px;border:1px solid #e2e8f0;",
    shiny::tags$summary("Optional AI suggestions for matching outcomes — advice only, not verified from the PDF"),
    shiny::tags$table(class="table table-sm",
      shiny::tags$thead(shiny::tags$tr(
        shiny::tags$th("Standard outcome"),
        shiny::tags$th("AI-proposed common endpoint"),
        shiny::tags$th("AI-proposed time window"))),
      shiny::tags$tbody(lapply(advisory,function(r){
        shiny::tags$tr(
          shiny::tags$td(as.character(r$canonical_outcome %||b2% "")),
          shiny::tags$td(as.character(r$recommended_harmonized_endpoint %||b2% "")),
          shiny::tags$td(as.character(r$recommended_time_window %||b2% "")))
      })))
  ) else NULL
  cards<-lapply(selected,function(g){
    key<-g$id;p<-prior[[key]] %||b2% list()
    source_ids<-vapply(g$sources,function(r)as.character(r$.row_id %||b2% ""),character(1))
    source_labels<-vapply(seq_along(g$sources),function(i){r<-g$sources[[i]]
      paste0(brief(r$outcome_name,60L)," | ",brief(r$outcome_definition,60L),
        " | ",brief(r$timepoint,24L)," | ",brief(r$source_location,45L))
    },character(1))
    source_choice<-as.character(p$source_row_id %||b2% "")
    if(!source_choice %in% source_ids)source_choice<-""
    guess<-as.character(p$final_name %||b2% g$reported_name)
    reported_window<-as.character(g$reported_timepoint %||b2% "")
    window_guess<-if(nzchar(reported_window))reported_window else "Not reported"
    def_guess<-as.character(p$final_definition %||b2% if(nzchar(g$reported_definition))g$reported_definition else g$reported_name)
    measure_info<-web_b2_resolve_effect_measure(g,source_choice)
    measure_guess<-as.character(p$effect_measure %||b2% measure_info$measure)
    # A single-group result has exactly one possible measure.
    if(!nzchar(measure_guess)&&identical(as.character(g$result_kind %||b2% ""),"proportion"))measure_guess<-"PROP"
    if(!nzchar(measure_guess)&&identical(as.character(g$result_kind %||b2% ""),"single_mean"))measure_guess<-"MEAN"
    if(!nzchar(measure_guess)&&identical(as.character(g$result_kind %||b2% ""),"incidence_rate"))measure_guess<-"IR"
    if(!nzchar(measure_guess)&&identical(as.character(g$result_kind %||b2% ""),"correlation"))measure_guess<-"COR"
    if(!nzchar(measure_guess)&&identical(as.character(g$result_kind %||b2% ""),"diagnostic_accuracy"))measure_guess<-"DTA"
    measure_label<-if(nzchar(measure_guess))measure_guess else "Pending numeric verification"
    measure_detail<-if(nzchar(as.character(p$effect_measure %||b2% "")))
      "Previously saved mapping; source and numerical verification remain required." else measure_info$detail
    shiny::div(style="border:1px solid #e2e8f0;border-radius:7px;padding:11px;margin:8px 0;",
      shiny::tags$small(style="display:block;color:#64748b;margin-bottom:5px;",
        brief(g$reported_name,150L)," · ",brief(g$screening_id,28L)),
      shiny::textInput(paste0("evidence_harm_name_",key),"Common outcome name",value=guess),
      shiny::textInput(paste0("evidence_harm_window_",key),"Analysis timepoint",value=as.character(p$analysis_window %||b2% window_guess)),
      shiny::tags$p(style="color:#334155;font-size:.9em;margin:3px 0 7px 0;",
        shiny::tags$strong("Effect measure: "),measure_label,
        if(identical(measure_info$status,"ANALYSIS_CANDIDATE"))" (analysis candidate, not PDF-reported)" else NULL),
      shiny::tags$details(style="margin:5px 0;",
        shiny::tags$summary(style="cursor:pointer;color:#64748b;font-size:.9em;","Definition and analysis settings"),
        shiny::textAreaInput(paste0("evidence_harm_def_",key),"Operational definition",value=def_guess,rows=2),
        shiny::selectInput(paste0("evidence_harm_src_",key),"AI-extracted numbers (optional)",
          choices=c("No matched numbers — verify manually"="",stats::setNames(source_ids,source_labels)),
          selected=source_choice),
        shiny::tags$div(style="padding:7px 9px;background:#f8fafc;border:1px solid #e2e8f0;border-radius:5px;",
          shiny::tags$strong("Automatically identified effect measure: "),
          shiny::tags$span(measure_label),
          shiny::tags$div(style="color:#64748b;font-size:.87em;margin-top:3px;",measure_detail)),
        # The analysis effect measure is a Human analysis decision. A binary
        # result reported only as counts/percentages has no PDF measure; without
        # this choice it stays pending and can never be pooled, and results of
        # one outcome split into separate sets by whatever each paper reported.
        shiny::selectInput(paste0("evidence_harm_measure_",key),
          "Analysis effect measure (results pooled together must share one measure)",
          choices=c("Pending — decide at numeric verification"="",
            "Risk ratio (RR)"="RR","Odds ratio (OR)"="OR","Risk difference (RD)"="RD",
            "Hazard ratio (HR)"="HR","Mean difference (MD)"="MD",
            "Standardized mean difference (SMD)"="SMD",
            "Proportion, one group (e.g. prevalence)"="PROP",
            "Mean, one group"="MEAN",
            "Incidence rate, one group (events per person-time)"="IR",
            "Correlation coefficient (r) between two measurements"="COR",
            "Diagnostic accuracy (sensitivity and specificity)"="DTA"),
          selected=measure_guess),
        shiny::selectInput(paste0("evidence_harm_role_",key),"Analysis role",
          choices=c(Primary="Primary",Secondary="Secondary",Sensitivity="Sensitivity",
            Exploratory="Exploratory","Narrative only"="Narrative only"),
          selected=as.character(p$meta_analysis_role %||b2%
            if(g$result_kind %in% c("binary","continuous","proportion","single_mean","incidence_rate","correlation","diagnostic_accuracy","time_to_event"))"Exploratory" else "Narrative only")),
        shiny::textInput(paste0("evidence_harm_parent_",key),"Sensitivity parent (optional)",
          value=as.character(p$parent_analysis_group %||b2% "")),
        shiny::tags$small(style="color:#64748b;","Numerical data remain unverified until Human review.")))
  })
  shiny::div(style="border-top:2px solid #e2e8f0;margin-top:16px;padding-top:15px;",
    shiny::h4("Step 3 — Common outcomes"),
    shiny::tags$p(style="color:#475569;",
      "Effect measures are suggested automatically from PDF-reported statistics or labelled analysis candidates. ",
      "Choose the analysis effect measure under Definition and analysis settings when results should be pooled ",
      "(for example RR from event counts); results with a different measure or timepoint stay in separate sets."),
    shiny::tags$p(style="color:#92400e;",
      "Results you want to pool need the same common outcome name, timepoint, effect measure and operational definition. Set these before you verify the numbers in Step 5."),
    advisory_panel,
    cards,
    shiny::checkboxInput("evidence_harm_confirm",
      "I checked the outcome definitions and timepoints.",FALSE),
    shiny::actionButton("evidence_harm_save","Save common outcomes",
      class="btn-primary",onclick="this.disabled=true;this.innerText='Saving…';"),
    shiny::uiOutput("evidence_harm_feedback"),
    if(identical(x$human_outcome_harmonization$status,"HUMAN_CONFIRMED")) {
      idx<-web_b2_synthesis_catalog(x)
      prior_plan<-x$synthesis_plan$decisions %||b2% list()
      past<-if(length(prior_plan))stats::setNames(
        vapply(prior_plan,function(a)as.character(a$mode),character(1)),
        vapply(prior_plan,function(a)as.character(a$analysis_group),character(1))) else character()
      study_count<-length(unique(unlist(lapply(idx,function(z)z$studies),use.names=FALSE)))
      strata_count<-sum(vapply(idx,function(z)length(z$strata),integer(1)))
      cards<-lapply(idx,function(v){
        rows<-lapply(v$strata,function(s){
          n<-length(s$study_ids)
          possible<-isTRUE(s$quantitative_candidate)
          input_id<-paste0("evidence_synthesis_mode_",substr(digest::digest(s$id,algo="sha256"),1L,14L))
          choices<-c("Narrative / single-study synthesis"="NARRATIVE",
            "Needs harmonization or further evidence"="RECONCILE")
          if(possible)choices<-c("Quantitative meta-analysis candidate"="QUANTITATIVE_CANDIDATE",choices)
          # An unsaved Step 4 has NO prior synthesis plan.  On an atomic
          # character() lookup, [[missing_name]] raises a Shiny render error.
          # Fall back to Toolkit's auto-first route; never require re-saving
          # Step 2 or rerunning PDF Discovery just to render the plan.
          prior_mode<-if(length(past)>0L && s$id %in% names(past))
            as.character(past[[s$id]]) else ""
          initial<-if(nzchar(prior_mode)) prior_mode else
            if(possible) "QUANTITATIVE_CANDIDATE" else "NARRATIVE"
          if(!initial %in% unname(choices))initial<-"RECONCILE"
          names_text<-lapply(s$sources,function(a)shiny::tags$li(
            shiny::tags$strong(as.character(a$study_id))," — ",
            as.character(a$pdf_outcome)," (PDF: ",as.character(a$pdf_timepoint),")",
            shiny::tags$small(style="color:#64748b;display:block;",
              as.character(a$screening_id)," | ",substr(as.character(a$title),1L,105L),
              " | ",as.character(a$source_location))))
          shiny::tags$div(style="margin:8px 0;padding:10px;border:1px solid #e2e8f0;border-radius:7px;",
            shiny::tags$div(style="font-weight:600;",as.character(s$timepoint),
              " | ",if(nzchar(s$effect_measure))as.character(s$effect_measure) else "Effect measure pending"),
            shiny::tags$small(style="color:#64748b;",paste0(n,
              if(n==1L)" contributing study; no pooling." else " contributing studies; quantitative eligibility pending verification.")),
            shiny::tags$ul(style="padding-left:20px;margin:6px 0;",names_text),
            if(!possible)shiny::tags$small(style="display:block;color:#92400e;margin-bottom:5px;",
              web_b2_synthesis_pool_reason(s)),
            shiny::tags$div(style="color:#475569;font-size:.9em;margin:5px 0;",
              shiny::tags$strong("Toolkit suggested route: "),
              if(identical(initial,"QUANTITATIVE_CANDIDATE"))
                "Quantitative meta-analysis candidate (numeric verification required)" else
              if(identical(initial,"NARRATIVE"))
                "Narrative / single-study synthesis" else
                "Reconcile before analysis"),
            shiny::tags$details(style="margin:6px 0;",
              shiny::tags$summary(style="cursor:pointer;color:#64748b;",
                "Change suggested route (optional; exceptions only)"),
              shiny::selectInput(input_id,"Synthesis route override",
                choices=choices,selected=initial,width="360px")))
        })
        shiny::tags$div(style="border:1px solid #dbe3ec;border-radius:8px;padding:12px;margin:10px 0;",
          shiny::tags$strong(style="font-size:1.05em;",as.character(v$name)),
          shiny::tags$small(style="display:block;color:#64748b;",
            paste(length(v$studies),"distinct studies;",length(v$strata),"timepoint-specific sets")),
          rows)
      })
      shiny::tagList(
        shiny::h4("Step 4 — Common outcome variables and synthesis plan"),
        shiny::p(paste(length(idx),"unique common outcome variables;",strata_count,
          "analysis sets across",study_count,"selected studies.")),
        shiny::p(style="color:#64748b;",
          "Toolkit suggests each synthesis route automatically. Review the listed studies once and save the whole plan; open Change suggested route only for exceptions. Different timepoints remain separate, and quantitative candidates still require Human Numeric Verification."),
        if(!any(vapply(do.call(base::c,lapply(idx,function(a)unname(a$strata))),
             function(s)isTRUE(s$quantitative_candidate),logical(1))))
          shiny::tags$p(style="color:#92400e;",
            "No compatible multi-study pool is currently identified. Keep distinct timepoints separate; a narrative synthesis can be planned. Pooled analysis needs verified numbers from at least two compatible studies."),
        cards,
        shiny::actionButton("evidence_synthesis_save","Save synthesis plan",
          class="btn-primary",onclick="this.disabled=true;this.innerText='Saving…';"),
        shiny::uiOutput("evidence_synthesis_feedback"),
        if(identical(x$synthesis_plan$status,"HUMAN_CONFIRMED")) {
          run<-x$synthesis_execution
          fresh<-is.list(run)&&identical(run$status,"AUTO_PREPARED") &&
            isTRUE(x$.synthesis_execution_fresh)
          shiny::tagList(
            shiny::tags$p(style="color:#166534;",
              "Human synthesis routes are saved. Evidence matrix and narrative draft are generated automatically with the plan; older saved plans may need one generation run."),
            if(!fresh)shiny::actionButton("evidence_synthesis_execute","Generate synthesis outputs",
              class="btn-primary",onclick="this.disabled=true;this.innerText='Generating…';"),
            shiny::uiOutput("evidence_synthesis_execution_feedback"),
            if(fresh)shiny::tags$div(style="margin:12px 0;padding:11px;border:1px solid #cbd5e1;border-radius:8px;",
              shiny::tags$strong("Automatic synthesis prepared — source-indexed draft"),
              shiny::tags$p(paste(run$counts$variables,"common variables,",
                run$counts$analysis_sets,"timepoint-specific sets,",
                run$counts$evidence_rows,"source results.")),
              shiny::tags$p(style="color:#92400e;",run$disclosure),
              shiny::downloadButton("evidence_synthesis_matrix_csv","Download evidence matrix (CSV)"),
              shiny::downloadButton("evidence_synthesis_narrative_md","Download narrative draft (MD)"),
              shiny::tableOutput("evidence_synthesis_execution_table"))
            else if(is.list(run))shiny::tags$p(style="color:#92400e;",
              "Existing synthesis output is stale after a source edit; regenerate from this Evidence Version."))
        } else NULL)
    } else NULL)
 })
 output$evidence_synthesis_execution_feedback<-shiny::renderUI({
   f<-synthesis_execution_feedback()
   if(is.null(f)||!identical(as.character(f$version_id),as.character(input$version))||
      !identical(as.character(f$project_id),as.character(input$project)))return(NULL)
   shiny::tags$small(style=paste0("display:block;margin:8px 0;color:",
     if(identical(f$kind,"error"))"#b91c1c" else "#166534",";"),as.character(f$text))
 })
 output$evidence_synthesis_execution_table<-shiny::renderTable({
   x<-packet();shiny::req(x,identical(x$synthesis_execution$status,"AUTO_PREPARED"))
   web_b2_synthesis_execution_table(x$synthesis_execution)[,
     c("common_variable","analysis_timepoint","study_id","route","numeric_status","issues"),drop=FALSE]
 },striped=TRUE,bordered=TRUE,spacing="xs")
 output$evidence_synthesis_matrix_csv<-shiny::downloadHandler(
   filename=function(){paste0("srma-synthesis-evidence-matrix-",Sys.Date(),".csv")},
   content=function(file){
     x<-packet();shiny::req(x,identical(x$synthesis_execution$status,"AUTO_PREPARED"))
     web_assert(isTRUE(x$.synthesis_execution_fresh),
       "Synthesis is stale; regenerate before export.")
     utils::write.csv(web_b2_synthesis_execution_table(x$synthesis_execution),
       file,row.names=FALSE,fileEncoding="UTF-8",na="")
   })
 output$evidence_synthesis_narrative_md<-shiny::downloadHandler(
   filename=function(){paste0("srma-synthesis-draft-",Sys.Date(),".md")},
   content=function(file){
     x<-packet();shiny::req(x,identical(x$synthesis_execution$status,"AUTO_PREPARED"))
     web_assert(isTRUE(x$.synthesis_execution_fresh),
       "Synthesis is stale; regenerate before export.")
     writeLines(web_b2_synthesis_execution_markdown(x$synthesis_execution),file,useBytes=TRUE)
   })
 shiny::observeEvent(input$evidence_synthesis_execute,{
   p<-as.character(input$project %||b2% "")
   v<-as.character(input$version %||b2% "")
   reset<-function(kind,msg){
     synthesis_execution_feedback(list(kind=kind,text=msg,project_id=p,version_id=v))
     session$sendCustomMessage("srmaTargetOutcomeSaveButton",
       list(id="evidence_synthesis_execute",label="Generate synthesis outputs",disabled=FALSE))
     if(identical(kind,"error"))notice(msg)
   }
   x<-packet()
   if(is.null(x)||!identical(x$synthesis_plan$status,"HUMAN_CONFIRMED")){
     reset("error","Save the Step 4 synthesis plan before generating outputs.")
     return()
   }
   if(is.list(x$synthesis_execution)&&identical(x$synthesis_execution$status,"AUTO_PREPARED")&&
      isTRUE(x$.synthesis_execution_fresh)){
     reset("ok","Already generated for this Evidence Version. Download the outputs below; no additional run is needed.")
     return()
   }
   synthesis_execution_feedback(list(kind="ok",text="Generating source-indexed synthesis outputs…",
     project_id=p,version_id=v))
   result<-safe(request("evidence_edit",list(project_id=p,version_id=v,
     table="__SYNTHESIS_EXECUTION__",row_id="__EXECUTE__",values=list())))
   if(is.null(result)){
     msg<-as.character(notice() %||b2% "")
     reset("error",paste0("Synthesis execution failed: ",if(nzchar(msg))msg else
       "See the App log for diagnostics."))
     return()
   }
   if(identical(as.character(result$version_id),v)){
     reset("ok","Synthesis outputs already exist in this Evidence Version.")
     return()
   }
   synthesis_execution_feedback(list(kind="ok",text="Synthesis outputs saved; loading the new Evidence Version…",
     project_id=p,version_id=v))
   saved(result,auto_load=TRUE,return_kind="SYNTHESIS_EXECUTION")
   session$sendCustomMessage("srmaTargetOutcomeSaveButton",
     list(id="evidence_synthesis_execute",label="Generate synthesis outputs",disabled=FALSE))
 })
 output$evidence_synthesis_feedback<-shiny::renderUI({
   f<-synthesis_feedback()
   if(is.null(f)||!identical(as.character(f$version_id),as.character(input$version))||
      !identical(as.character(f$project_id),as.character(input$project)))return(NULL)
   shiny::tags$small(style=paste0("display:block;margin:8px 0;color:",
     if(identical(f$kind,"error"))"#b91c1c" else "#166534",";"),as.character(f$text))
 })
 shiny::observeEvent(input$evidence_synthesis_save,{
   p<-as.character(input$project %||b2% "")
   v<-as.character(input$version %||b2% "")
   done<-function(kind,msg){
     synthesis_feedback(list(kind=kind,text=msg,version_id=v,project_id=p))
     session$sendCustomMessage("srmaSynthesisPlanButton",list(disabled=FALSE,label="Save synthesis plan"))
     notice(msg)
   }
   x<-packet()
   if(is.null(x)||!nzchar(p)||!nzchar(v)||
      !identical(x$human_outcome_harmonization$status,"HUMAN_CONFIRMED")){
     done("error","Save and load the Step 3 common outcomes before planning synthesis.")
     return()
   }
   idx<-tryCatch(web_b2_synthesis_catalog(x),error=function(e)NULL)
   if(is.null(idx)||!length(idx)){
     done("error","The saved common outcome variables could not be loaded.")
     return()
   }
   strata<-do.call(base::c,lapply(idx,function(a)unname(a$strata)))
   names(strata)<-vapply(strata,function(s)as.character(s$id),character(1))
   decisions<-lapply(strata,function(s){
     id<-paste0("evidence_synthesis_mode_",substr(digest::digest(s$id,algo="sha256"),1L,14L))
     list(analysis_group=as.character(s$id),mode=as.character(input[[id]] %||b2% ""))
   })
   if(any(!vapply(decisions,function(a)a$mode %in% c("NARRATIVE","RECONCILE","QUANTITATIVE_CANDIDATE"),logical(1)))){
     done("error","Choose a synthesis route for every timepoint-specific set.")
     return()
   }
   if(any(vapply(seq_along(decisions),function(i)
      identical(decisions[[i]]$mode,"QUANTITATIVE_CANDIDATE")&&
      !isTRUE(strata[[i]]$quantitative_candidate),logical(1)))){
     done("error","A quantitative candidate must contain at least two compatible study results.")
     return()
   }
   synthesis_feedback(list(kind="ok",text="Saving Human synthesis plan…",version_id=v,project_id=p))
   saved_version<-safe(request("evidence_edit",list(project_id=p,version_id=v,
     table="__SYNTHESIS_PLAN__",row_id="__SYNTHESIS__",
     values=list(decisions_json=as.character(jsonlite::toJSON(decisions,auto_unbox=TRUE))))))
   if(is.null(saved_version)){
     problem<-as.character(notice() %||b2% "")
     done("error",paste0("Synthesis plan not saved: ",if(nzchar(problem))srma_plain_text(problem) else "Try again; if it happens again, ask your administrator."))
     return()
   }
   synthesis_feedback(list(kind="ok",text="Synthesis plan saved. Loading Evidence Version…",version_id=v,project_id=p))
   saved(saved_version,auto_load=TRUE,return_kind="SYNTHESIS_PLAN")
   session$sendCustomMessage("srmaSynthesisPlanButton",list(disabled=FALSE,label="Save synthesis plan"))
 })

 shiny::observeEvent(input$evidence_harm_save,{
  version<-as.character(input$version %||b2% "")
  project<-as.character(input$project %||b2% "")
  done<-function(kind,msg) {
    target_save_feedback("harmonization",kind,msg,version,project)
    target_save_button("evidence_harm_save","Save common outcomes")
  }
  x<-packet()
  if(is.null(x)||!nzchar(project)||!nzchar(version)||
      !identical(x$stage,"EXTRACTION")||
      !identical(x$result_inventory_selection$status,"HUMAN_SELECTED")){
    done("error","Save the Step 2 selected outcomes and load that Evidence Version before saving common outcomes.")
    return()
  }
  if(!isTRUE(input$evidence_harm_confirm)){
    done("error","Check 'I checked the outcome definitions and timepoints' before saving common outcomes.")
    return()
  }
  groups<-tryCatch(web_b2_result_selected_groups(x),error=function(e)NULL)
  if(is.null(groups)||!length(groups)){
    done("error","No valid selected outcomes were found in this Evidence Version. Reload Step 2.")
    return()
  }
  previous<-x$human_outcome_harmonization$mappings %||b2% list()
  prior<-stats::setNames(previous,vapply(previous,function(a)as.character(a$group_id),character(1)))
  mappings<-lapply(groups,function(g){
    key<-g$id
    list(group_id=key,
      source_row_id=as.character(input[[paste0("evidence_harm_src_",key)]] %||b2% ""),
      final_name=as.character(input[[paste0("evidence_harm_name_",key)]] %||b2% ""),
      final_definition=as.character(input[[paste0("evidence_harm_def_",key)]] %||b2% ""),
      analysis_window=as.character(input[[paste0("evidence_harm_window_",key)]] %||b2% ""),
      effect_measure=as.character(
        if(!is.null(input[[paste0("evidence_harm_measure_",key)]]))
          input[[paste0("evidence_harm_measure_",key)]]
        else if(nzchar(as.character((prior[[key]] %||b2% list())$effect_measure %||b2% "")))
          prior[[key]]$effect_measure
        else web_b2_resolve_effect_measure(g,as.character(input[[paste0("evidence_harm_src_",key)]] %||b2% ""))$measure),
      meta_analysis_role=as.character(input[[paste0("evidence_harm_role_",key)]] %||b2% ""),
      parent_analysis_group=as.character(input[[paste0("evidence_harm_parent_",key)]] %||b2% ""))
  })
  # Validate locally before the backend so each error is attached to Step 3,
  # not just the distant shared notification. The backend remains authoritative.
  for(i in seq_along(mappings)){
    a<-mappings[[i]]
    name<-trimws(a$final_name)
    definition<-trimws(a$final_definition)
    window<-trimws(a$analysis_window)
    role<-a$meta_analysis_role
    measure<-a$effect_measure
    label<-as.character(groups[[i]]$reported_name %||b2% paste("Outcome",i))
    if(!nzchar(name)||!nzchar(definition)||!nzchar(window)){
      done("error",paste0("Complete common name, operational definition and timepoint for: ",label))
      return()
    }
    # Missing reported measures stay pending until Human Numeric Verification.
    # Never force the reviewer to invent an effect measure or choose Narrative only.
    if(nzchar(measure)&&!measure %in% c("RR","OR","HR","RD","MD","SMD","PROP","MEAN","IR","COR","DTA")){
      done("error",paste0("Unsupported source effect measure for: ",label))
      return()
    }
    # Unreported timepoints remain pending in Human Numeric Verification.
    # No forced Narrative-only selection or invented follow-up timepoint.
  }
  target_save_feedback("harmonization","ok","Validating and saving common outcomes…",version,project)
  v<-safe(request("evidence_edit",list(project_id=project,version_id=version,
    table="__HUMAN_OUTCOME_HARMONIZATION__",row_id="__HARMONIZATION__",
    values=list(mappings_json=as.character(jsonlite::toJSON(mappings,auto_unbox=TRUE))))))
  if(is.null(v)){
    problem<-as.character(notice() %||b2% "")
    if(!nzchar(problem))problem<-"The save was rejected. Try again; if it happens again, ask your administrator."
    done("error",paste0("Common outcomes not saved: ",problem))
    return()
  }
  target_save_feedback("harmonization","ok","Common outcomes saved. Opening the new Evidence Version…",version,project)
  saved(v,auto_load=TRUE,return_kind="HARMONIZATION")
  target_save_button("evidence_harm_save","Save common outcomes")
 })
 output$evidence_reviewer_summary<-shiny::renderUI({
  x<-packet();table<-input$evidence_table
  if(is.null(x) || is.null(table) || !table %in% c("Reviewer_1","Reviewer_2","Conflict_Resolution") ||
     is.null(x$tables[[table]]))return(NULL)
  field<-if(identical(table,"Conflict_Resolution"))"final_decision" else "decision"
  is_ai<-identical(table,"Reviewer_1")
  s<-if(is_ai && !is.null(x$ai_screening_aggregate))
    unlist(x$ai_screening_aggregate,use.names=TRUE)
   else web_b2_screening_counts(x$tables[[table]],human_only=TRUE,decision_field=field)
  z<-if(identical(table,"Reviewer_2")) web_b2_selective_review_targets_if_ready(x) else NULL
  if(!is.null(z)) {
    # Count ONLY the AI Include/Unclear selective review set, not AI-only exclusions.
    policy_ids<-as.character(unlist(x$screening_excel_review$policy_excluded_ids %||b2% list(),use.names=FALSE))
    human_ids<-setdiff(z$review_ids,policy_ids)
    human_rows<-Filter(function(r)!is.null(r$.actor) &&
       as.character(r$screening_id %||b2% "")%in%human_ids,x$tables$Reviewer_2)
    s<-c(Total=as.integer(length(human_ids)),
         Human_entries=as.integer(length(human_rows)),
         Include=sum(vapply(human_rows,function(r)identical(r$decision,"Include"),logical(1))),
         Exclude=sum(vapply(human_rows,function(r)identical(r$decision,"Exclude"),logical(1))),
         Uncertain=0L,Pending=as.integer(length(human_ids)-length(human_rows)),Other=0L)
  }
  lab<-c(Reviewer_1="AI Reviewer 1",Reviewer_2="Human Reviewer 2",Conflict_Resolution="Human adjudication")
  web_b2_screening_summary_panel(
   paste0(lab[[table]],if(is_ai)" — AI decision summary" else " — Human decision summary"),
   if(is_ai) "AI Reviewer 1 screening recommendations; these are not Human decisions."
   else "Only explicitly recorded Human decisions are counted; AI-only exclusions have no Human actor.",
   s,show_human=!is_ai)
 })
 shiny::observe({x<-packet();shiny::req(x)
  tables<-setdiff(names(x$tables),"Conflict_Resolution")
  if(is.null(tables))tables<-character()
  labs<-unname(names_table[tables])
  if(length(labs)){miss<-is.na(labs);labs[miss]<-tables[miss]}
  # Full-text review opens on its decisions instead of an empty choice.
  table_now<-as.character(shiny::isolate(input$evidence_table) %||b2% "")
  if(!table_now %in% tables&&identical(x$stage,"FULLTEXT")&&"Author_Final_Review" %in% tables)
    table_now<-"Author_Final_Review"
  shiny::updateSelectInput(session,"evidence_table",
    choices=if(length(tables))stats::setNames(tables,labs) else character(),
    selected=table_now)
  ops<-names(web_b2_operations())[web_b2_operations()==x$stage]
  if(is.null(ops))ops<-character()
  if(!length(web_b2_not_retrieved_candidates(x)))ops<-setdiff(ops,"find_free_pdfs")
  # Focused verification is built from the saved AI scope advice and can be
  # prepared once. Offer it only when that is possible, so the list never
  # leads to a step that will be refused; Step 5 direct entry stays open.
  if(!identical(x$advisory_source,"CANONICAL_R25A") || !is.null(x$targeted_verification_source))
    ops<-setdiff(ops,"prepare_targeted_verification")
  op_labs<-unname(labels[ops])
  # When the saved Evidence Version already contains the completed AI Include
  # classification, default to that completed operation. A generic first
  # choice such as recommend_screening would show a misleading Not started
  # status and an enabled Queue button even though Step 2 is complete.
  # Preserve the other available operations for later Human-approved steps.
  next_now<-shiny::isolate(evidence_now())
  selected_op<-if(isTRUE(next_now$ready) && next_now$operation %in% ops) {
    next_now$operation
  } else if(identical(x$stage,"EXTRACTION") &&
      identical(x$targeted_verification_source,"CANONICAL_R25B")) {
    "finalize_extraction"
  } else if(identical(x$stage,"EXTRACTION") &&
      identical(x$advisory_source,"CANONICAL_R25A")) {
    "prepare_targeted_verification"
  } else if(identical(x$stage,"EXTRACTION") &&
      length(x$tables$AI_study_characteristics %||b2% list())>0L) {
    "generate_scope_advisory"
  } else if(!is.null(design_summary()) &&
      "recommend_study_design" %in% ops) {
    "recommend_study_design"
  } else {
    shiny::isolate(input$evidence_operation)
  }
  if(!length(selected_op) || is.na(selected_op[[1L]]) ||
     !(selected_op[[1L]] %in% ops))
    selected_op<-if(length(ops))ops[[1L]] else character()
  shiny::updateSelectInput(session,"evidence_operation",
    choices=if(length(ops))stats::setNames(ops,op_labs) else character(),
    selected=selected_op)
 })
 # Include COMPLETE results from this version AND lineage-verified source jobs
 # embedded in the selected saved Evidence Version's immutable history.
 # The cached project view still polls every 2 seconds for job state updates.
 # Do NOT re-send an unchanged selectInput choice list: Shiny will close an
 # open native dropdown whenever updateSelectInput() is called.
 last_job_choices<-shiny::reactiveVal(NULL)
 shiny::observe({
  x<-packet();shiny::req(x,input$project,input$version)
  view<-job_view()
  shiny::req(view,!is.null(view$jobs))
  all_jobs<-view$jobs
  ops<-names(web_b2_operations())
  now<-all_jobs[all_jobs$version_id==input$version &
    all_jobs$operation %in% ops & all_jobs$state=="COMPLETE",,drop=FALSE]
  prior<-web_b2_ui_saved_job_history(x,all_jobs)
  candidates<-unique(c(as.character(now$id),as.character(prior$id)))
  found<-all_jobs[all_jobs$id %in% candidates & all_jobs$state=="COMPLETE",,drop=FALSE]
  labels_for_job<-function(j) {
    id<-as.character(j$id)
    op<-as.character(j$operation)
    name<-unname(labels[op]);if(is.na(name))name<-op
    stamp<-as.character(j$created_at %||b2% "")
    if(id %in% prior$id)
      paste0("SAVED — ",name," — ",stamp," [",substr(id,1,10),"]")
    else paste0("READY TO SAVE — ",name," — ",stamp," [",substr(id,1,10),"]")
  }
  choices<-if(nrow(found))stats::setNames(as.character(found$id),
    vapply(seq_len(nrow(found)),function(i)labels_for_job(found[i,,drop=FALSE]),character(1))) else character()
  chosen<-shiny::isolate(input$evidence_job)
  # Prefer the latest unsaved complete job rather than older saved history.
  ready_ids<-as.character(found$id[found$version_id==input$version &
    !found$id %in% prior$id])
  if(length(ready_ids) && (!length(chosen) ||
    chosen %in% prior$id || !chosen %in% candidates)) {
    chosen<-ready_ids[[1L]]
  } else if(!length(chosen)||!chosen %in% candidates) {
    preferred<-found$id[found$operation==(input$evidence_operation %||b2% "")]
    chosen<-if(length(preferred))as.character(preferred[[1L]]) else if(nrow(found))as.character(found$id[[1L]]) else character()
  }
  # Only refresh this dropdown when its option labels/IDs or selected version
  # actually change. Ordinary two-second status polling must not interrupt
  # user interaction or reset a manually chosen completed Job.
  signature<-list(project=as.character(input$project),
    version=as.character(input$version),choices=choices)
  if(!identical(signature,shiny::isolate(last_job_choices()))) {
    last_job_choices(signature)
    shiny::updateSelectInput(session,"evidence_job",choices=choices,selected=chosen)
  }
 })
 output$evidence_saved_job_note<-shiny::renderUI({
  x<-packet();shiny::req(x)
  history<-saved_history()
  if(nrow(history)&&length(input$evidence_job)==1L&&
     input$evidence_job %in% history$id)
    return(shiny::p(style="color:#15803d;",
      "This result is already saved in this version's history. Do not save it again."))
  NULL
 })
 latest_evidence_job<-shiny::reactive({
  shiny::req(input$project,input$version,input$evidence_operation)
  if(!nzchar(input$evidence_operation))return(NULL)
  x<-job_view()
  if(is.null(x)||is.null(x$jobs)||!nrow(x$jobs))return(NULL)
  j<-x$jobs[x$jobs$version_id==input$version&x$jobs$operation==input$evidence_operation,,drop=FALSE]
  if(!nrow(j))return(NULL)
  j[1,,drop=FALSE]
 })
 output$evidence_job_status<-shiny::renderUI({
  # A completed result is attached to the preceding source version. On its
  # saved descendant, show the persisted classification rather than Not started.
  d<-design_summary()
  if(identical(input$evidence_operation,"recommend_study_design")&&!is.null(d)) {
    hist<-saved_history()
    hit<-hist[hist$operation=="recommend_study_design",,drop=FALSE]
    label<-if(nrow(hit))paste0(" | Job ",substr(hit$id[[nrow(hit)]],1,10)) else ""
    return(shiny::div(style="border-left:4px solid #15803d;background:#f0fdf4;padding:9px 12px;margin:8px 0 12px;border-radius:6px;",
      shiny::strong("Completed & Saved — ",d$total," / ",d$total," classified"),
      shiny::p(paste0("Evidence Version ",substr(input$version %||b2% "",1,10),label,
        ". No further AI call is needed. The extra bulk exclusion is now available under Human Reviewer 2 below."))))
  }
  j<-latest_evidence_job()
  if(is.null(j)&&web_b2_ui_step_done(packet(),input$evidence_operation))return(shiny::div(
    style="border-left:4px solid #15803d;background:#f0fdf4;padding:9px 12px;margin:8px 0 12px;border-radius:6px;",
    shiny::strong("✓ Done"),shiny::span(" — The result is saved in this version. No need to start it again.")
  ))
  if(is.null(j))return(shiny::div(
    style="border-left:4px solid #6b7280;background:#f9fafb;padding:9px 12px;margin:8px 0 12px;border-radius:6px;",
    shiny::strong("Not started"),shiny::span(" — Start the selected step when ready.")
  ))
  state<-as.character(j$state[[1L]])
  msg<-as.character(j$message[[1L]] %||b2% "")
  if(isTRUE(as.character(j$state[[1L]]) %in% c("FAILED","USER_ACTION_REQUIRED")))
    msg<-srma_plain_job_failure(if("error_code" %in% names(j))j$error_code[[1L]] else "",msg)
  progress<-as.integer(j$progress[[1L]] %||b2% 0L)
  is_screening<-identical(as.character(j$operation[[1L]]),"recommend_screening")
  is_design<-identical(as.character(j$operation[[1L]]),"recommend_study_design")
  cp<-if(is_screening)screening_checkpoint_progress(j) else if(is_design)design_checkpoint_progress(j) else NULL
  long_note<-if(is_screening)shiny::p(style="margin-top:8px;","AI title/abstract screening is usually the longest processing step. Large reviews may take several hours. You may leave this page; decisions made so far are saved.") else if(is_design)shiny::p(style="margin-top:8px;","Only the AI Reviewer 1 Include set is classified. Each successful eight-record batch is preserved. The original AI decisions remain unchanged.") else NULL
  if(state=="QUEUED")return(shiny::div(style="border-left:4px solid #2563eb;background:#eff6ff;padding:9px 12px;margin:8px 0 12px;border-radius:6px;",shiny::strong("Waiting to start"),shiny::p(msg),long_note))
  if(state=="RUNNING") {
   headline<-"Processing…"
   detail<-msg
   progress_bar<-NULL
   checkpoint_note<-NULL
   if(is_design){
     if(is.null(cp)) {
       headline<-"AI study-design classification — waiting for the first batch"
       detail<-"Progress is not available yet."
     } else {
       headline<-paste0("AI study-design classification — ",cp$completed," / ",cp$total,
         " records (",format(cp$pct,nsmall=1),"%)")
       detail<-paste0("Last completed batch: ",format(cp$mtime,"%Y-%m-%d %H:%M:%S"))
       progress_bar<-shiny::tags$div(style="height:9px;background:#dbeafe;border-radius:5px;overflow:hidden;margin:7px 0;",
         shiny::tags$div(style=sprintf("height:100%%;width:%.1f%%;background:#2563eb;",cp$pct)))
     }
   }
   if(is_screening){
    if(is.null(cp)){
     headline<-"AI screening in progress — waiting for the first results"
     detail<-"Progress is not available yet."
    } else {
     headline<-if(is.finite(cp$total)&&cp$total>0)
       paste0("AI screening in progress — ",cp$completed," / ",cp$total,
              " records (",format(cp$pct,nsmall=1),"%)") else
       paste0("AI screening in progress — ",cp$completed," decisions saved")
     if(!is.na(cp$mtime))detail<-paste0("Last saved: ",format(cp$mtime,"%Y-%m-%d %H:%M"))
     checkpoint_note<-screening_checkpoint_note(cp)
     if(is.finite(cp$pct)){
      width<-max(0,min(100,cp$pct))
      progress_bar<-shiny::tags$div(
       style="height:9px;background:#dbeafe;border-radius:5px;overflow:hidden;margin:7px 0;",
       shiny::tags$div(style=sprintf("height:100%%;width:%.1f%%;background:#2563eb;",width))
      )
     }
    }
   }
   return(shiny::div(style="border-left:4px solid #2563eb;background:#eff6ff;padding:9px 12px;margin:8px 0 12px;border-radius:6px;",
                     shiny::strong(headline),progress_bar,shiny::p(detail),checkpoint_note,long_note))
  }
  if(state=="COMPLETE")return(shiny::div(style="border-left:4px solid #15803d;background:#f0fdf4;padding:9px 12px;margin:8px 0 12px;border-radius:6px;",shiny::strong("✓ Processing completed"),shiny::p("Select the completed result below and save it as a new evidence version to continue.")))
  if(state=="USER_ACTION_REQUIRED")return(shiny::div(style="border-left:4px solid #d97706;background:#fff7ed;padding:9px 12px;margin:8px 0 12px;border-radius:6px;",shiny::strong("! Action required"),shiny::p(srma_plain_text(msg))))
  if(state=="FAILED") {
   preserved<-if(!is.null(cp)&&cp$completed>0)shiny::p(paste0(
     "This run saved ",cp$completed," ",
     if(is_design)"design classifications" else "decisions",
     if(is.finite(cp$total))paste0(" out of ",cp$total) else "",
     ". Starting the step again reuses them when possible.")) else NULL
   return(shiny::div(style="border-left:4px solid #b91c1c;background:#fef2f2;padding:9px 12px;margin:8px 0 12px;border-radius:6px;",shiny::strong("✕ Processing failed"),shiny::p(srma_plain_text(msg)),preserved,if(is_screening)screening_checkpoint_note(cp) else NULL,shiny::p("Correct the reported problem, then start this step again.")))
  }
  shiny::div(style="border-left:4px solid #6b7280;background:#f9fafb;padding:9px 12px;margin:8px 0 12px;border-radius:6px;",shiny::strong(state),shiny::p(msg))
 })
 shiny::observe({
  j<-latest_evidence_job()
  d<-design_summary()
  h<-saved_history()
  op<-input$evidence_operation %||b2% ""
  if(identical(op,"recommend_study_design")&&!is.null(d))
    set_run_button(TRUE,"Completed & Saved")
  else if(is.null(j)&&web_b2_ui_step_done(packet(),op))set_run_button(TRUE,"Done")
  else if(is.null(j))set_run_button(FALSE,"Start")
  else {
    state<-as.character(j$state[[1L]])
    if(state=="QUEUED")set_run_button(TRUE,"Waiting to start…")
    else if(state=="RUNNING")set_run_button(TRUE,"Processing…")
    else if(state=="COMPLETE")set_run_button(TRUE,"Completed — save result")
    else if(state=="FAILED")set_run_button(FALSE,"Retry processing")
    else set_run_button(FALSE,"Start")
  }
  selected_id<-input$evidence_job %||b2% ""
  is_prior<-length(selected_id)==1L&&nzchar(selected_id)&&selected_id %in% h$id
  ready<-!is.null(j)&&identical(as.character(j$state[[1L]]),"COMPLETE")&&
    identical(as.character(j$id[[1L]]),selected_id)&&!is_prior
  # A completed job selected from the original version is eligible for save
  # only on its own source version, never on an already-saved descendant.
  if(!ready&&length(selected_id)==1L&&nzchar(selected_id)&&!is_prior) {
    # Another complete job may be selected in the dropdown; check it exactly.
    view<-job_view()
    if(!is.null(view)&&!is.null(view$jobs)) {
      k<-view$jobs
      hit<-k[k$id==selected_id & k$version_id==input$version &
        k$state=="COMPLETE" & k$operation %in% names(web_b2_operations()),,drop=FALSE]
      ready<-nrow(hit)==1L
    }
  }
  if(is_prior)set_save_button(TRUE,"Already saved — no action needed")
  else if(ready)set_save_button(FALSE,"Save result as new evidence version")
  else set_save_button(TRUE,"No unsaved completed result")
 })
 shiny::observe({x<-packet();shiny::req(x,input$evidence_table);rows<-x$tables[[input$evidence_table]];queue<-input$evidence_queue %||b2% "all"
  if(queue=="ai_priority" && identical(input$evidence_table,"Reviewer_2")) {
    z<-web_b2_selective_review_targets_if_ready(x)
    if(!is.null(z))rows<-Filter(function(a)as.character(a$screening_id %||b2% "")%in%z$review_ids,rows)
  }
  if(queue=="pending")rows<-Filter(function(a)is.null(a$.actor),rows)
  if(queue=="uncertain")rows<-Filter(function(a){i<-which(vapply(x$tables$Reviewer_1,function(r)identical(r$screening_id,a$screening_id),logical(1)));disagree<-FALSE
   if(length(i)==1L){aa<-x$tables$Reviewer_1[[i]];bb<-x$tables$Reviewer_2[[i]];disagree<-!is.null(aa$.actor)&&!is.null(bb$.actor)&&(!identical(aa$decision,bb$decision)||!identical(aa$exclusion_reason,bb$exclusion_reason))}
   disagree||grepl("uncertain|unclear|awaiting|clarification",paste(unlist(a),collapse=" "),ignore.case=TRUE)
  },rows)
  q<-tolower(input$evidence_filter %||b2% "");rows<-web_b2_ui_find_rows(rows,q);shiny::updateSelectInput(session,"evidence_row",choices=if(length(rows)){all<-x$tables[[input$evidence_table]];labs<-stats::setNames(web_b2_ui_row_labels(all),vapply(all,function(a)as.character(a$.row_id %||b2% ""),character(1)));ids<-vapply(rows,`[[`,character(1),".row_id");stats::setNames(ids,unname(labs[ids]))} else character(),
   # A search that leaves one record opens it.
   selected=if(nzchar(trimws(q))&&length(rows)==1L)rows[[1L]]$.row_id else shiny::isolate(input$evidence_row))})
 output$evidence_row_none<-shiny::renderUI({
  x<-packet();q<-trimws(input$evidence_filter %||b2% "");shiny::req(x,input$evidence_table,nzchar(q))
  if(length(web_b2_ui_find_rows(x$tables[[input$evidence_table]],q)))return(NULL)
  shiny::p(style="color:#9a3412;","No record matches the search. Clear the search box to see all records.")
 })
 output$evidence_details<-shiny::renderTable({a<-selected();keys<-names(a)[!startsWith(names(a),".")];data.frame(Field=gsub("_"," ",keys),Value=vapply(a[keys],function(v)paste(unlist(v),collapse="; "),character(1)))})
 output$evidence_context<-shiny::renderUI({a<-selected();shiny::tagList(shiny::strong(if(identical(a$.source,"AI RECOMMENDATION"))"AI RECOMMENDATION — HUMAN REVIEW REQUIRED / UNVERIFIED" else a$.source %||b2% "SYSTEM OUTPUT"),shiny::p(paste("Report:",a$screening_id %||b2% ""," | Source location:",a$source_location %||b2% "")),shiny::p(a$title %||b2% ""),shiny::p(a$abstract %||b2% ""),shiny::p(a$agent_rationale %||b2% a$source_evidence %||b2% a$evidence_summary %||b2% ""),shiny::p(paste("Bias instrument:",a$rob_tool %||b2% "Not applicable")),shiny::p(if(!is.null(a$.human_review))paste("Proposal review:",a$.human_review$decision,a$.human_review$rationale) else ""),shiny::p("Saved PDFs and results are under Results."))})
 field_names<-shiny::reactive({
  x<-packet();shiny::req(x)
  spec<-web_b2_edit_spec()[[input$evidence_table]]
  if(is.null(spec))return(character())
  fields<-spec$fields %||b2% unlist(x$editable[[input$evidence_table]])
  # Permit identity definition only for a NEW Human-owned outcome row.
  if(identical(input$evidence_table,"Target_Outcome_Verification")){
   rid<-as.character(input$evidence_row %||b2% "")
   rows<-x$tables$Target_Outcome_Verification %||b2% list()
   matches<-Filter(function(a)identical(a$.row_id,rid),rows)
   if(length(matches)==1L&&identical(matches[[1L]]$.source,"HUMAN ENTRY REQUIRED"))
    fields<-unique(c(fields,"outcome_name"))
   if(length(matches)==1L&&isTRUE(matches[[1L]]$.web_harmonized_result))
    fields<-unique(c(fields,"source_location","source_evidence","value_status",
      "human_verified_outcome_definition","human_verified_timepoint",
      "human_verified_data_type","human_verified_intervention_events",
      "human_verified_intervention_total","human_verified_comparator_events",
      "human_verified_comparator_total","human_verified_intervention_mean",
      "human_verified_intervention_sd","human_verified_intervention_n",
      "human_verified_comparator_mean","human_verified_comparator_sd",
      "human_verified_comparator_n","human_verified_intervention_person_time","human_verified_unit",
      "human_verified_threshold","human_verified_true_positive","human_verified_false_positive",
      "human_verified_false_negative","human_verified_true_negative",
      "human_verified_reported_sensitivity","human_verified_reported_specificity",
      "human_verified_diseased_n","human_verified_non_diseased_n",
      "human_verified_km_time_unit","human_verified_km_y_scale",
      "human_verified_km_intervention_points","human_verified_km_comparator_points",
      "human_verified_km_intervention_at_risk","human_verified_km_comparator_at_risk",
      "human_verified_km_coordinate_source",
      "human_verified_effect_measure","human_verified_effect_estimate",
      "human_verified_lower_ci","human_verified_upper_ci",
      "human_verified_adjusted","human_verified_adjustment_variables",
      "human_verified_source_location","human_outcome_notes"))
  }
  fields
 })
 # Only an explicit UI click copies this version's existing R/25 proposal
 # into the browser's UNPERSISTED Human form. The normal human-save and
 # independent-verification contracts remain the exclusive write path.
 output$evidence_ai_study_draft_ui<-shiny::renderUI({
  x<-packet()
  if(is.null(x) || !identical(input$evidence_table,"Target_Study_Verification") ||
     !identical(x$stage,"EXTRACTION"))return(NULL)
  r<-selected()
  draft<-web_b2_ui_ai_study_draft(x,r,field_names())
  if(is.null(draft))return(NULL)
  shiny::div(style="border:1px solid #a6c5e4;background:#f1f7fe;border-radius:9px;padding:13px 15px;margin:14px 0;",
   shiny::strong("AI extraction proposal available — review before use"),
   shiny::p(style="margin:6px 0 9px;",
    paste0(length(draft$values)," matching study-characteristics fields from saved AI extraction for ",draft$screening_id,".")),
   shiny::actionButton("evidence_ai_study_draft_load","Load AI values into editable draft",class="btn-primary"),
   shiny::p(style="font-size:.9em;color:#475569;margin:8px 0 0;",
    "This only fills unsaved browser fields. It does not accept, approve, verify or save any result. Existing unsaved edits to matching fields will be replaced when clicked. Check the original PDF and enter page/source evidence before saving a Human entry."))
 })
 shiny::observeEvent(input$evidence_ai_study_draft_load,{
  shiny::req(identical(input$evidence_table,"Target_Study_Verification"),
             isTRUE(control_visibility()$save))
  x<-packet()
  shiny::req(x,identical(x$stage,"EXTRACTION"))
  r<-selected()
  fields<-as.character(field_names())
  draft<-web_b2_ui_ai_study_draft(x,r,fields)
  shiny::req(!is.null(draft),identical(draft$screening_id,r$screening_id))
  for(k in names(draft$values)) {
   i<-match(k,fields)
   if(!is.na(i))shiny::updateTextAreaInput(session,paste0("evf_",i),
                                          value=draft$values[[k]])
  }
  notice(paste0(length(draft$values)," AI proposal values loaded into the unsaved Human draft for ",draft$screening_id,
    ". Compare against the PDF, add source location/evidence, then explicitly save as a new Evidence Version."))
 })
 # Each proposal row has a stable saved .row_id; selection is always
 # explicit, including when an outcome has multiple timepoints or measures.
 output$evidence_ai_outcome_draft_ui<-shiny::renderUI({
  x<-packet()
  if(is.null(x)||!identical(input$evidence_table,"Target_Outcome_Verification")||
     !identical(x$stage,"EXTRACTION"))return(NULL)
  r<-selected()
  drafts<-web_b2_ui_ai_outcome_drafts(x,r,field_names())
  if(is.null(drafts)) {
    diagnosis<-web_b2_ui_outcome_visibility(x,r)
    if(is.null(diagnosis))return(NULL)
    show_labels<-head(diagnosis$labels,8L)
    return(shiny::div(style="border:1px solid #d4dce7;background:#f8fafc;border-radius:9px;padding:12px 15px;margin:14px 0;",
      shiny::strong("AI outcome suggestions — no candidate for this report"),
      shiny::p(diagnosis$message),
      if(length(show_labels))shiny::tags$ul(lapply(show_labels,function(v)shiny::tags$li(v))) else NULL,
      shiny::p("The saved AI outputs remain available in the read-only extraction review section.")))
  }
  labels<-vapply(drafts$candidates,function(z)z$label,character(1))
  choices<-c("Select one AI extraction source row"="",
    stats::setNames(names(drafts$candidates),labels))
  shiny::div(style="border:1px solid #a6c5e4;background:#f1f7fe;border-radius:9px;padding:13px 15px;margin:14px 0;",
   shiny::strong("One-by-one AI outcome reconciliation — Human review required"),
   shiny::p(paste0(length(drafts$candidates)," saved source row(s) for report ",
     drafts$screening_id,". These are NOT automatically equivalent to ‘",
     drafts$outcome_name,"’.")),
   shiny::selectInput("evidence_ai_outcome_choice","Saved AI source outcome / timepoint",
     choices=choices,selected=""),
   shiny::uiOutput("evidence_ai_outcome_fieldmap_ui"),
   shiny::actionButton("evidence_ai_outcome_load","Load selected AI fields into unsaved Human draft",class="btn-primary"),
   shiny::p(style="font-size:.9em;color:#475569;margin:8px 0 0;",
    "This never creates a Human approval or saves an Evidence Version. Where labels differ or combine multiple endpoints, select each value independently and confirm its PDF correspondence. An outcome requires its own Human row; use Add another outcome/timepoint for additional endpoints."))
 })
 output$evidence_ai_outcome_fieldmap_ui<-shiny::renderUI({
  if(!identical(input$evidence_table,"Target_Outcome_Verification"))return(NULL)
  x<-packet();if(is.null(x)||!identical(x$stage,"EXTRACTION"))return(NULL)
  r<-selected();drafts<-web_b2_ui_ai_outcome_drafts(x,r,field_names())
  if(is.null(drafts))return(NULL)
  chosen<-as.character(input$evidence_ai_outcome_choice %||b2% "")
  if(length(chosen)!=1L||is.na(chosen)||!chosen %in% names(drafts$candidates))return(NULL)
  entry<-drafts$candidates[[chosen]]
  if(!length(entry$values))return(shiny::p("This source row has no matching editable proposal fields."))
  if(!isTRUE(entry$requires_manual))return(shiny::p(
    "Exact single-outcome label. The nonempty source fields will be loaded into the unsaved draft; verify every value against the PDF."))
  # Scope confirmation controls to the exact Evidence Version, Human row and AI source.
  key<-gsub("[^A-Za-z0-9_]","_",paste(input$version,input$evidence_row,chosen,sep="_"))
  labs<-vapply(names(entry$values),function(k)paste0(gsub("_"," ",k),
    " = ",substr(gsub("[\r\n]+"," ",entry$values[[k]]),1L,125L)),character(1))
  shiny::div(style="border-left:4px solid #b45309;margin:10px 0;padding:10px 12px;",
   shiny::strong("Ambiguous or different outcome labels — field-by-field selection required"),
   shiny::p(paste0("AI source label: ",entry$source_outcome_name,
     " | Human target label: ",drafts$outcome_name)),
   shiny::p(paste0("Saved AI source row ID: ",chosen)),
   shiny::p("The AI row may contain one number set for several named outcomes. Do not select a number unless the PDF proves it belongs to THIS exact outcome, group and timepoint. Unselected fields remain blank. Record the source row ID in Human outcome notes for traceability."),
   shiny::checkboxGroupInput(paste0("evidence_ai_outcome_selected_fields_",key),
      "Individually supported AI values to load",
      choices=stats::setNames(names(labs),labs),selected=character()),
   shiny::checkboxInput(paste0("evidence_ai_outcome_source_confirm_",key),
      "I matched every selected field independently to this Human outcome in the source PDF",FALSE))
 })
 shiny::observeEvent(input$evidence_ai_outcome_load,{
  shiny::req(identical(input$evidence_table,"Target_Outcome_Verification"),
             isTRUE(control_visibility()$save))
  x<-packet();shiny::req(x,identical(x$stage,"EXTRACTION"))
  r<-selected();fields<-as.character(field_names())
  drafts<-web_b2_ui_ai_outcome_drafts(x,r,fields)
  shiny::req(!is.null(drafts))
  chosen<-as.character(input$evidence_ai_outcome_choice %||b2% "")
  shiny::req(length(chosen)==1L,!is.na(chosen),nzchar(chosen),
             chosen %in% names(drafts$candidates))
  entry<-drafts$candidates[[chosen]]
  if(!length(entry$values)){
   notice("The AI source row has no usable matching fields; nothing was imported.")
   return()
  }
  selected_fields<-names(entry$values)
  if(isTRUE(entry$requires_manual)){
   key<-gsub("[^A-Za-z0-9_]","_",paste(input$version,input$evidence_row,chosen,sep="_"))
   selected_fields<-as.character(input[[paste0("evidence_ai_outcome_selected_fields_",key)]] %||b2% character())
   confirmed<-isTRUE(input[[paste0("evidence_ai_outcome_source_confirm_",key)]])
   if(!confirmed||!length(selected_fields)||
      anyNA(selected_fields)||anyDuplicated(selected_fields)||
      !all(selected_fields %in% names(entry$values))){
     notice("For ambiguous/different endpoints, select individually verified fields and confirm their PDF mapping before importing.")
     return()
   }
  }
  # Clear any stale proposal values before loading the SELECTED fields only.
  # This is a browser draft action, not a persisted decision or verification.
  for(k in drafts$clear_fields) {
   i<-match(k,fields)
   if(!is.na(i))shiny::updateTextAreaInput(session,paste0("evf_",i),value="")
  }
  for(k in selected_fields) {
   i<-match(k,fields)
   if(!is.na(i))shiny::updateTextAreaInput(session,paste0("evf_",i),
       value=entry$values[[k]])
  }
  vi<-match("value_status",fields)
  if(!is.na(vi))shiny::updateSelectInput(session,paste0("evf_",vi),selected="")
  notice(paste0(length(selected_fields)," AI proposal fields loaded into UNSAVED draft for report ",
     drafts$screening_id,". Source outcome: ",entry$source_outcome_name,
     ". Verify the single endpoint, counts, denominators, timepoint and PDF citation; then explicitly save and independently verify."))
 })
 # Context-aware review actions: show only when the current stage/table/row
 # permits that action. The canonical service still enforces every write gate.
 control_visibility<-shiny::reactive({
  x<-packet();table<-input$evidence_table %||b2% ""
  id<-input$evidence_row %||b2% ""
  empty<-web_b2_ui_review_control_visibility("","",FALSE)
  if(is.null(x)||!nzchar(table)||!nzchar(id)||
     is.null(x$tables[[table]]))return(empty)
  matches<-Filter(function(r)identical(as.character(r$.row_id %||b2% ""),id),
                  x$tables[[table]])
  if(length(matches)!=1L)return(empty)
  spec<-web_b2_edit_spec()[[table]]
  editable<-FALSE
  if(!is.null(spec) && identical(spec$stage,x$stage)){
    f<-spec$fields %||b2% unlist(x$editable[[table]],use.names=FALSE)
    editable<-length(f)>0L
  }
  actor<-as.character(matches[[1L]]$.actor %||b2% "")
  web_b2_ui_review_control_visibility(x$stage,table,TRUE,editable,
    length(actor)==1L && !is.na(actor) && nzchar(trimws(actor)))
 })
 output$evidence_proposal_controls<-shiny::renderUI({
  if(!isTRUE(control_visibility()$proposal))return(NULL)
  shiny::tagList(
   shiny::selectInput("proposal_decision","AI proposal review (does not approve scientific values)",
     c("Choose explicitly"="","Accept for manual entry"="ACCEPT_FOR_MANUAL_ENTRY",
       "Reject"="REJECT","Uncertain"="UNCERTAIN")),
   shiny::textInput("proposal_rationale","Proposal review rationale"),
   shiny::actionButton("proposal_review","Record proposal review"))
 })
 output$evidence_add_outcome_control<-shiny::renderUI({
  if(!isTRUE(control_visibility()$add_outcome))return(NULL)
  shiny::tagList(
   shiny::actionButton("evidence_add_row","Add another outcome/timepoint for selected report"),
   shiny::p(style="font-size:.9em;color:#475569;margin:6px 0 0;",
    "Save the current reviewed outcome first. Adding a row creates a new Evidence Version; unsaved browser edits will not be included. Verify any copied fields in the new row against the intended outcome."))
 })
 output$evidence_save_control<-shiny::renderUI({
  if(input$evidence_table %in% c("Reviewer_1","Reviewer_2"))
    return(shiny::p("Screening decisions are read-only here. Use the selective Human Review Excel above."))
  if(!isTRUE(control_visibility()$save))return(NULL)
  shiny::actionButton("evidence_save","Save human entry as new version")
 })
 output$evidence_verify_controls<-shiny::renderUI({
  if(!isTRUE(control_visibility()$verify))return(NULL)
  shiny::tagList(
   shiny::checkboxInput("evidence_confirm","I independently verified these extracted values against the source",FALSE),
   shiny::textInput("evidence_rationale","Independent verification rationale"),
   shiny::tags$details(style="margin:6px 0 10px;",
     shiny::tags$summary("I am the only reviewer (no second person available)"),
     shiny::checkboxInput("evidence_single_reviewer",
       "Verify my own entry as a single reviewer (reported as a limitation in the manuscript)",FALSE),
     shiny::textInput("evidence_single_reviewer_reason","Reason no second reviewer is available")),
   shiny::actionButton("evidence_verify","Verify extraction as a second reviewer"))
 })
 # The PDF is bound to the report that was selected when the file was chosen.
 # After a save the page moves back to the saved report, so a file chosen for
 # one report must never be attached to whichever report is selected later.
 pdf_target<-shiny::reactiveVal(NULL)
 pdf_controls_reset<-shiny::reactiveVal(0L)
 shiny::observeEvent(input$evidence_pdf,{
  pdf_target(as.character(shiny::isolate(input$evidence_row) %||b2% ""))
 },ignoreInit=TRUE)
 output$evidence_pdf_controls<-shiny::renderUI({
  pdf_controls_reset()
  if(!isTRUE(control_visibility()$pdf))return(NULL)
  shiny::tagList(
   shiny::fileInput("evidence_pdf","Full-text PDF for selected report",accept=".pdf"),
   shiny::actionButton("evidence_upload","Save PDF in a new version"))
 })
 # Saved decisions beside the decision fields and the Save button, in the space
 # they leave free. Shown also before a report is chosen.
 output$evidence_decision_list_ui<-shiny::renderUI({
  x<-packet()
  if(is.null(x)||!identical(x$stage,"FULLTEXT")||!identical(input$evidence_table,"Author_Final_Review"))return(NULL)
  shiny::tagList(shiny::tags$style(
    "#evidence_decision_list_ui{float:right;width:calc(100% - 330px);}@media(max-width:900px){#evidence_decision_list_ui{float:none;width:auto;}}"),
   web_b2_ui_decision_list(x,input$evidence_row))
 })
 output$evidence_fields_intro<-shiny::renderUI({
  x<-packet();a<-selected()
  # The researcher's full-text note stays in view while the study is extracted
  # and its risk of bias is judged.
  if(!is.null(x) && !identical(x$stage,"FULLTEXT"))return(web_study_note_box(x,a$screening_id))
  if(!identical(x$stage,"FULLTEXT")||!identical(input$evidence_table,"Author_Final_Review"))return(NULL)
  shiny::tagList(
   web_study_note_preview(x,a$screening_id),
   shiny::div(
    style="margin:10px 0;padding:9px 12px;border-left:3px solid #6b7280;background:#f8fafc;",
    shiny::strong("Full-text decision — editable"),
    shiny::p(style="margin:4px 0 0;",
     "Select any report, including one previously saved, to revise its Include/Exclude decision, Study ID, or notes. Saving creates a new Evidence Version.")),
   web_b2_ui_eligibility_hint(x,a),
   if(!is.null(a$.pdf_sha256))shiny::p(shiny::tags$button(type="button",class="btn btn-default btn-sm",
    onclick=sprintf("Shiny.setInputValue('evidence_pdf_pick','%s',{priority:'event'})",gsub("[^A-Za-z0-9_-]","",as.character(a$.row_id))),"Open this report's PDF")))
 })
 output$evidence_fields<-shiny::renderUI({
  x<-packet();a<-selected();fields<-field_names()
  if(!length(fields))return(NULL)
  outcome_editor<-identical(x$stage,"EXTRACTION") &&
    identical(input$evidence_table,"Target_Outcome_Verification")
  # The project-specific outcome definition can contain a prose list of
  # endpoints. Such a label must not silently be equated with one event count
  # or effect estimate. The warning changes no data or Human decision.
  ambiguous<-outcome_editor &&
    web_b2_ui_outcome_label_needs_disambiguation(a$outcome_name %||b2% "")
  controls<-lapply(seq_along(fields),function(i){
   k<-fields[i];val<-a[[k]] %||b2% "";choices<-NULL
   if(k=="decision")choices<-unlist(x$choices$decisions)
   if(k %in% c("author_final_decision","final_decision"))
    choices<-if(k=="final_decision")
      c("Include","Exclude","Awaiting full-text clarification") else c("Include","Exclude")
   if(grepl("exclusion_reason$",k))choices<-unlist(x$choices$reasons)
   if(k=="human_include_in_planned_analysis")choices<-c("No","Yes")
   if(k=="audit_status")choices<-c("Confirmed","No overlap","Needs clarification")
   if(k=="value_status")choices<-c("REPORTED","DERIVED","CALCULATED","IMPUTED","MISSING","NOT APPLICABLE")
   if(k=="retrieval_status")choices<-c("Missing","Available","Not retrieved")
   # RoB judgements: the exact tool-specific vocabulary accepted by canonical
   # R/37, so a typo cannot reach finalization as an unreadable judgement.
   if(k %in% c("author_domain_judgement","author_final_overall_judgement"))
    choices<-if(grepl("ROBINS",as.character(a$rob_tool %||b2% ""),ignore.case=TRUE))
     c("Low","Moderate","Serious","Critical","No information") else
    if(grepl("^Hoy",as.character(a$rob_tool %||b2% ""),ignore.case=TRUE))
     (if(k=="author_domain_judgement")c("Low","High") else c("Low","Moderate","High")) else
    if(grepl("^QUADAS",as.character(a$rob_tool %||b2% ""),ignore.case=TRUE))
     c("Low","High","Unclear") else
    if(grepl("^QUIPS",as.character(a$rob_tool %||b2% ""),ignore.case=TRUE))
     c("Low","Moderate","High") else
     c("Low","Some concerns","High")
   if(k=="author_override")choices<-c("No","Yes")
   if(k=="human_response")choices<-c("Y","PY","PN","N","NI","NA")
   width<-if(outcome_editor)"100%" else NULL
   if(!is.null(choices))
    shiny::selectInput(paste0("evf_",i),web_b2_field_label(k),
      c("Choose explicitly"="",choices),selected=val,width=width)
   else shiny::textAreaInput(paste0("evf_",i),web_b2_field_label(k),val,
     rows=if(outcome_editor && k %in% c(
      "outcome_name","outcome_definition","source_location","source_evidence",
      "extraction_notes","adjustment_variables","human_outcome_notes",
      "human_verified_outcome_definition","human_verified_source_location"))4 else 2,
     width=width)
  })
  shiny::tagList(
   if(ambiguous)shiny::div(
    style="border-left:4px solid #b45309;padding:10px 14px;margin:10px 0 18px;max-width:1080px;",
    shiny::strong("Possible multiple endpoints in one outcome name — check before use"),
    shiny::p(style="margin:6px 0 0;",
     "This outcome label appears to list several endpoints. The AI event counts, denominators, and effect estimates must each refer to one precisely defined endpoint and timepoint. Do not assume a value represents every item in the label."),
    shiny::p(style="margin:4px 0 0;",
     "Check the project's defined outcomes and the source PDF. Do not approve or include this row in planned analysis until the endpoint-to-value correspondence is clear. No AI result has been split or changed.")),
   if(outcome_editor)
     shiny::div(style="width:100%;max-width:1100px;",controls)
   else controls,
   if(outcome_editor && "human_verified_km_intervention_points" %in% fields &&
      web_b2_ui_is_km_row(a))
    shiny::div(class="srma-km-upload",style="border:1px solid #d4dce7;background:#f8fafc;border-radius:9px;padding:12px 15px;margin:14px 0;max-width:1100px;",
     shiny::strong("Digitized points (optional)"),
     shiny::p(style="margin:6px 0 9px;",
      "If the AI-read points do not follow the published curve, digitize the curve yourself (for example with WebPlotDigitizer) and upload a CSV with two columns: time and curve value, in the units of the figure. The upload fills the points field below; check it and save."),
     shiny::fileInput("evidence_km_csv_intervention","Upload digitized points for the intervention curve (CSV: time, value)",accept=c(".csv","text/csv")),
     shiny::fileInput("evidence_km_csv_comparator","Upload digitized points for the comparator curve (CSV: time, value)",accept=c(".csv","text/csv")),
     shiny::strong("Check the rebuilt curve against the figure"),
     shiny::p(style="margin:6px 0;",paste0("Figure: ",as.character(a$human_verified_source_location %||b2% a$source_location %||b2% "not recorded"),
      ". The lines are the curves rebuilt from the points and numbers at risk below; the dots are the read points. Compare them with the figure in the PDF.")),
     shiny::downloadButton("evidence_km_pdf","Open the PDF of this study"),
     shiny::actionButton("evidence_km_check_run","Rebuild the curve from the values below",class="btn-sm"),
     shiny::uiOutput("evidence_km_check_text"),
     shiny::plotOutput("evidence_km_plot",height="440px"))
  )
 })
 km_preview<-shiny::reactiveVal(NULL)
 shiny::observeEvent(input$evidence_row,km_preview(NULL),ignoreInit=FALSE)
 shiny::observeEvent(input$evidence_km_check_run,{
  fields<-as.character(field_names());a<-selected();shiny::req(length(fields))
  values<-lapply(a[!startsWith(names(a),".")],function(v)paste(as.character(unlist(v)),collapse="; "))
  for(i in seq_along(fields))values[[fields[i]]]<-as.character(input[[paste0("evf_",i)]] %||b2% "")
  km_preview(safe(request("evidence_km_check",list(project_id=input$project,version_id=input$version,values=values))))
 })
 output$evidence_km_check_text<-shiny::renderUI({z<-km_preview();shiny::req(z)
  col<-switch(z$status,PASS="#166534",WARN="#92400e","#991b1b")
  shiny::div(style=paste0("margin:8px 0;color:",col,";"),shiny::p(style="margin:0;",z$message),
   if(!is.null(z$hr))shiny::p(style="margin:2px 0 0;color:#334155;",z$hr))})
 output$evidence_km_plot<-shiny::renderPlot({z<-km_preview();shiny::req(z,z$result)
  a<-selected();web_b2_km_plot(z,as.character(a$human_verified_km_time_unit %||b2% a$km_time_unit %||b2% ""))})
 output$evidence_km_pdf<-shiny::downloadHandler(filename=function()paste0(as.character(selected()$screening_id %||b2% "study"),".pdf"),
  content=function(file){shiny::req(!is.null(safe(request("evidence_pdf",list(project_id=input$project,version_id=input$version,
   screening_id=as.character(selected()$screening_id),destination=file)))))},contentType="application/pdf")
 km_sources<-shiny::reactiveVal(list())
 shiny::observeEvent(input$evidence_row,km_sources(list()),ignoreInit=FALSE)
 km_upload<-function(file,group,field){
  shiny::req(file,isTRUE(control_visibility()$save))
  fields<-as.character(field_names())
  i<-match(field,fields);j<-match("human_verified_km_coordinate_source",fields)
  shiny::req(!is.na(i))
  z<-tryCatch(web_b2_km_csv_points(file$datapath,file$name),error=function(e)e)
  if(inherits(z,"error")){notice(conditionMessage(z));return(invisible())}
  s<-km_sources();s[[group]]<-z;km_sources(s)
  shiny::updateTextAreaInput(session,paste0("evf_",i),value=z$text)
  if(!is.na(j))shiny::updateTextAreaInput(session,paste0("evf_",j),value=web_b2_km_coordinate_source(s))
  notice(paste0(z$points," digitized points loaded for the ",tolower(group)," curve. Check them against the figure, then save."))
 }
 shiny::observeEvent(input$evidence_km_csv_intervention,km_upload(input$evidence_km_csv_intervention,"Intervention","human_verified_km_intervention_points"))
 shiny::observeEvent(input$evidence_km_csv_comparator,km_upload(input$evidence_km_csv_comparator,"Comparator","human_verified_km_comparator_points"))
 shiny::observeEvent(input$proposal_review,saved(safe(request("evidence_review_proposal",list(project_id=input$project,version_id=input$version,table=input$evidence_table,row_id=input$evidence_row,decision=input$proposal_decision,rationale=input$proposal_rationale)))))
 # Adding an outcome creates an immutable version. Auto-load it and select
 # the newly generated row by its exact ID difference (never row order).
 shiny::observeEvent(input$evidence_add_row,{
  x<-packet();shiny::req(x,identical(x$stage,"EXTRACTION"),
    identical(input$evidence_table,"Target_Outcome_Verification"))
  r<-selected();rows<-x$tables$Target_Outcome_Verification
  old_ids<-vapply(rows,function(a)as.character(a$.row_id %||b2% ""),character(1))
  shiny::req(length(old_ids)>0L,any(old_ids==input$evidence_row))
  added<-safe(request("evidence_add_row",list(project_id=input$project,
    version_id=input$version,row_id=input$evidence_row)))
  saved(added,auto_load=TRUE,return_kind="OUTCOME_ADD",
    return_table="Target_Outcome_Verification",return_row=input$evidence_row,
    previous_ids=old_ids,source_screening_id=r$screening_id)
 })
 shiny::observeEvent(input$evidence_save,{
  shiny::req(packet(),input$project,input$version,input$evidence_table,input$evidence_row)
  # Remember the exact selected row, before the new immutable version exists.
  table<-as.character(input$evidence_table)
  row_id<-as.character(input$evidence_row)
  shiny::req(isTRUE(control_visibility()$save))
  fields<-field_names()
  shiny::req(length(fields)>0L)
  values<-stats::setNames(lapply(seq_along(fields),function(i)
   input[[paste0("evf_",i)]] %||b2% ""),fields)
  new_version<-safe(request("evidence_edit",list(project_id=input$project,
   version_id=input$version,table=table,row_id=row_id,values=values)))
  saved(new_version,auto_load=TRUE,return_kind="HUMAN_EDIT",
        return_table=table,return_row=row_id)
 })
 # Stay in the review queue after independent verification; do not mark
 # other rows as verified or repeat the scientific finalization.
 shiny::observeEvent(input$evidence_verify,{
  shiny::req(input$evidence_table,input$evidence_row)
  table<-as.character(input$evidence_table)
  row<-as.character(input$evidence_row)
  result<-safe(request("evidence_verify",list(project_id=input$project,
    version_id=input$version,table=table,row_id=row,
    approved=isTRUE(input$evidence_confirm),rationale=input$evidence_rationale,
    single_reviewer=isTRUE(input$evidence_single_reviewer),
    single_reviewer_reason=as.character(input$evidence_single_reviewer_reason %||b2% ""))))
  saved(result,auto_load=TRUE,return_kind="HUMAN_EDIT",
    return_table=table,return_row=row)
 })
 # One Human action for every report that could not be obtained, instead
 # of one edit per report. Reports with a PDF or a decision are not changed.
 output$evidence_not_retrieved_controls<-shiny::renderUI({
  x<-packet()
  if(is.null(x) || !identical(x$stage,"FULLTEXT"))return(NULL)
  n<-length(web_b2_not_retrieved_candidates(x))
  if(!n)return(NULL)
  shiny::div(style="margin:14px 0;padding:9px 12px;border-left:3px solid #6b7280;background:#f8fafc;",
   shiny::strong(paste0(n," report",if(n==1)"" else "s"," have no PDF and no decision yet")),
   shiny::p(style="margin:4px 0 6px;",
    "Upload the PDFs you could get first. Then record the rest as 'Not retrieved' in one step: they count as reports not retrieved in the PRISMA flow diagram and are not sent to the AI."),
   shiny::textInput("evidence_not_retrieved_reason","Why could they not be obtained?",width="100%"),
   shiny::actionButton("evidence_not_retrieved_save",paste0("Mark ",n," report",if(n==1)"" else "s"," as Not retrieved")))
 })
 # The PDFs of the reports under review: one button adds the free copies the
 # toolkit may download; the rest is a list with a link and an upload button.
 # Opens one report from the list: its number in the search box leaves only it.
 shiny::observeEvent(input$evidence_decision_pick,{
  x<-packet();shiny::req(x,identical(x$stage,"FULLTEXT"))
  hit<-Filter(function(a)identical(as.character(a$.row_id),as.character(input$evidence_decision_pick)),x$tables$Author_Final_Review)
  shiny::req(length(hit)==1L)
  shiny::updateSelectInput(session,"evidence_table",selected="Author_Final_Review")
  shiny::updateSelectInput(session,"evidence_queue",selected="all")
  shiny::updateTextInput(session,"evidence_filter",value=as.character(hit[[1L]]$screening_id))
 })
 evidence_pdf_picked<-shiny::reactiveVal(NULL)
 pdf_search_running<-shiny::reactive({
  now<-evidence_now()
  !is.null(now)&&identical(now$kind,"running")&&identical(now$operation,"find_free_pdfs")
 })
 output$evidence_pdf_list_ui<-shiny::renderUI(web_b2_ui_pdf_list(packet(),pdf_search_running()))
 shiny::observeEvent(input$evidence_find_free_pdfs,{
  shiny::req(input$project,input$version)
  id<-safe(request("submit",list(project_id=input$project,version_id=input$version,operation="find_free_pdfs")))
  if(is.null(id))return()
  auto_save_ids(unique(c(shiny::isolate(auto_save_ids()),as.character(id))))
  notice("Searching for free PDFs. This usually takes a minute or two; the result is saved as a new version automatically.")
 })
 shiny::observeEvent(input$evidence_pdf_pick,{
  x<-packet();shiny::req(x,identical(x$stage,"FULLTEXT"),!pdf_search_running())
  hit<-Filter(function(a)identical(as.character(a$.row_id),as.character(input$evidence_pdf_pick)),x$tables$Author_Final_Review)
  shiny::req(length(hit)==1L);a<-hit[[1L]]
  evidence_pdf_picked(list(version=input$version,row_id=as.character(a$.row_id),screening_id=as.character(a$screening_id)))
  has<-!is.null(a$.pdf_sha256)
  shiny::showModal(shiny::modalDialog(title=web_b2_ui_report_name(a),easyClose=TRUE,
   shiny::p(as.character(a$title %||b2% "")),
   if(has)shiny::tagList(shiny::downloadButton("evidence_pdf_open","Open the saved PDF"),
     shiny::p(style="margin:12px 0 4px;","Wrong paper? Choose the right PDF below. It replaces the saved one and clears this report's decision.")),
   shiny::fileInput("evidence_pdf_one","Choose the PDF of this report",accept=".pdf",width="100%"),
   shiny::p(style="margin:0;color:#475569;",shiny::span("Suggested file name:")," ",shiny::strong(web_b2_ui_pdf_name(a)),shiny::br(),
    shiny::span("Any file name works. The toolkit saves the PDF under the report number.")),
   footer=shiny::tagList(shiny::modalButton("Close"),shiny::actionButton("evidence_pdf_one_save","Save this PDF",class="btn-primary"))))
 })
 output$evidence_pdf_open<-shiny::downloadHandler(
  filename=function()paste0(as.character(evidence_pdf_picked()$screening_id %||b2% "report"),".pdf"),
  content=function(file){p<-evidence_pdf_picked();shiny::req(p,!is.null(safe(request("evidence_pdf",
   list(project_id=input$project,version_id=p$version,screening_id=p$screening_id,destination=file)))))},
  contentType="application/pdf")
 shiny::observeEvent(input$evidence_pdf_one_save,{
  p<-evidence_pdf_picked()
  if(is.null(p)||is.null(input$evidence_pdf_one)){notice("Choose a PDF first.");return()}
  shiny::req(identical(p$version,input$version))
  result<-safe(request("evidence_upload",list(project_id=input$project,version_id=p$version,row_id=p$row_id,upload=input$evidence_pdf_one)))
  if(is.null(result))return()
  evidence_pdf_picked(NULL);shiny::removeModal()
  saved(result,auto_load=TRUE,return_table="Author_Final_Review",return_row=p$row_id,return_kind="PDF")
 })
 output$evidence_review_title<-shiny::renderText(web_b2_ui_review_heading(packet()$stage,!is.null(packet()$result_inventory_selection))$title)
 output$evidence_review_hint<-shiny::renderText(web_b2_ui_review_heading(packet()$stage)$hint)
 # Reviewed bulk acceptance of the AI risk-of-bias proposals: one table of
 # every pending AI judgement, one explicit confirmation, one new version.
 # Rows already entered by a Human are never changed.
 output$evidence_rob_bulk_ui<-shiny::renderUI({
  x<-packet()
  if(is.null(x) || !identical(x$stage,"ROB"))return(NULL)
  cand<-web_b2_rob_bulk_candidates(x)
  n<-length(cand$domains)+length(cand$overall)
  # Nothing left to accept, but some judgements still need the reviewer's own
  # entry (e.g. the overall judgement of a study whose domain was changed):
  # say so, or finalizing fails with no visible reason.
  if(!n && cand$left_for_manual>0L)return(shiny::div(
   style="margin:14px 0;padding:9px 12px;border-left:3px solid #b45309;background:#fffbeb;",
   shiny::strong(paste0(cand$left_for_manual,if(cand$left_for_manual==1)" risk-of-bias judgement still needs"
     else " risk-of-bias judgements still need"," your own entry")),
   shiny::p(style="margin:4px 0 0;",
     "The AI gave no clear proposal, or you changed a domain of that study, so its overall judgement must be entered again. Use 'Risk of bias: check or change single judgements' below.")))
  if(!n)return(NULL)
  studies<-unique(c(vapply(cand$domains,function(z)z$screening_id,character(1)),
    vapply(cand$overall,function(z)z$screening_id,character(1))))
  domain_ids<-web_b2_domain_order(unique(vapply(cand$domains,function(z)z$domain_id,character(1))))
  domain_names<-vapply(domain_ids,function(d)Filter(function(z)identical(z$domain_id,d),cand$domains)[[1L]]$domain,character(1))
  cell<-function(list_,sid,d=NULL){
    hit<-Filter(function(z)identical(z$screening_id,sid) && (is.null(d)||identical(z$domain_id,d)),list_)
    if(length(hit))shiny::tags$td(style="padding:3px 8px;",title=hit[[1L]]$rationale,hit[[1L]]$judgement)
    else shiny::tags$td(style="padding:3px 8px;color:#94a3b8;","—")
  }
  label<-function(sid){
    z<-Filter(function(z)identical(z$screening_id,sid),c(cand$domains,cand$overall))
    z[[1L]]$study
  }
  shiny::div(style="margin:14px 0;padding:12px 15px;border:1px solid #a6c5e4;background:#f1f7fe;border-radius:9px;",
   shiny::strong(paste0("Accept the AI risk-of-bias judgements (",n," judgement",if(n==1)"" else "s",")")),
   shiny::p(style="margin:6px 0;","Read each report, compare it with the AI judgements below (point at a judgement to see the AI's reason), then accept them in one step. To disagree with a judgement, change that one in the review section below first; the rest can still be accepted here."),
   shiny::tags$table(style="border-collapse:collapse;margin:6px 0 10px;font-size:.95em;",
    shiny::tags$thead(shiny::tags$tr(
      shiny::tags$th(style="padding:3px 8px;text-align:left;","Study"),
      lapply(seq_along(domain_ids),function(i)shiny::tags$th(style="padding:3px 8px;text-align:left;",
        title=domain_names[[i]],domain_ids[[i]])),
      shiny::tags$th(style="padding:3px 8px;text-align:left;","Overall"))),
    shiny::tags$tbody(lapply(studies,function(sid)shiny::tags$tr(
      shiny::tags$td(style="padding:3px 8px;",label(sid)),
      lapply(domain_ids,function(d)cell(cand$domains,sid,d)),
      cell(cand$overall,sid))))),
   if(cand$left_for_manual>0L)shiny::p(style="color:#92400e;",
     paste0(cand$left_for_manual," other judgement",if(cand$left_for_manual==1)"" else "s",
       " need your own entry (the AI gave no clear proposal, or you changed a domain of that study).")),
   shiny::checkboxInput("evidence_rob_bulk_confirm","I read the reports and agree with every judgement in this table",FALSE),
   shiny::actionButton("evidence_rob_bulk_save",paste0("Accept ",n," judgement",if(n==1)"" else "s"),class="btn-primary"))
 })
 shiny::observeEvent(input$evidence_rob_bulk_save,{
  shiny::req(input$project,input$version)
  result<-safe(request("evidence_edit",list(project_id=input$project,version_id=input$version,
    table="__ROB_ACCEPT_AI__",row_id="__ALL_PENDING__",
    values=list(confirm=if(isTRUE(input$evidence_rob_bulk_confirm))"yes" else ""))))
  saved(result,auto_load=TRUE,return_kind="HUMAN_EDIT")
 })
 shiny::observeEvent(input$evidence_not_retrieved_save,{
  shiny::req(input$project,input$version)
  result<-safe(request("evidence_edit",list(project_id=input$project,version_id=input$version,
    table="__FULLTEXT_NOT_RETRIEVED__",row_id="__ALL_WITHOUT_PDF__",
    values=list(reason=as.character(input$evidence_not_retrieved_reason %||b2% "")))))
  saved(result,auto_load=TRUE,return_kind="HUMAN_EDIT")
 })
 shiny::observeEvent(input$evidence_upload,{
  shiny::req(input$project,input$version,input$evidence_row,input$evidence_pdf)
  report_id<-input$evidence_row
  if(!identical(pdf_target(),as.character(report_id))){
   notice("The selected report changed after this PDF was chosen. Choose the PDF again for the selected report. Nothing was saved.")
   return()
  }
  pdf_target(NULL);pdf_controls_reset(pdf_controls_reset()+1L)
  result<-safe(request("evidence_upload",list(project_id=input$project,
    version_id=input$version,row_id=report_id,upload=input$evidence_pdf)))
  saved(result,auto_load=TRUE,return_table="Author_Final_Review",return_row=report_id,return_kind="PDF")
 })
 shiny::observeEvent(input$evidence_run,{
  shiny::req(input$project,input$version,input$evidence_operation)
  # A second click or another tab must not pay for the same AI step twice.
  if(is.null(latest_evidence_job())&&web_b2_ui_step_done(packet(),input$evidence_operation)){
    notice("This step is already done and saved in this version. Nothing was started.")
    set_run_button(TRUE,"Done")
    return()
  }
  if(identical(input$evidence_operation,"recommend_study_design")&&
     !is.null(design_summary())) {
    set_run_button(TRUE,"Completed & Saved")
    notice("AI Include classification is already saved in this Evidence Version. Continue with Human Reviewer 2 below; no new AI processing was started.")
    return()
  }
  start_step(input$evidence_operation)
 })
 # The Start button beside the next step. What it starts is decided here from
 # the saved state, never by the browser, and never twice.
 shiny::observeEvent(input$evidence_run_next,{
  shiny::req(input$project,input$version)
  now<-evidence_now();op<-now$operation
  if(!isTRUE(now$ready)||!identical(as.character(input$evidence_run_next),op)){
    notice("The next step changed. Check the step shown now and try again.");return()
  }
  view<-safe(request("view",list(project_id=input$project)));if(is.null(view))return()
  j<-view$jobs
  if((is.data.frame(j)&&nrow(j)&&any(j$version_id==input$version&j$operation==op&j$state %in% c("QUEUED","RUNNING","COMPLETE")))||
     web_b2_ui_step_done(packet(),op)){
    notice("This step has already been started in this version. Nothing new was started.");return()
  }
  shiny::updateSelectInput(session,"evidence_operation",selected=op)
  start_step(op)
  refresh(refresh()+1L)
 })
 start_step<-function(operation){
  id<-safe(request("submit",list(project_id=input$project,version_id=input$version,operation=operation)))
  if(is.null(id))set_run_button(FALSE,"Start")
  else {
    auto_save_ids(unique(c(shiny::isolate(auto_save_ids()),as.character(id))))
    if(identical(operation,"recommend_screening")) {
      all<-safe(request("view",list(project_id=input$project)))
      if(!is.null(all) && !is.null(all$jobs) && nrow(all$jobs)) {
        hit<-all$jobs[all$jobs$id==id,,drop=FALSE]
        if(nrow(hit)==1L && !identical(as.character(hit$version_id[[1L]]),as.character(input$version))) {
          versions<-all$versions
          choices<-stats::setNames(versions$id,versions$label)
          packet(NULL);refresh(refresh()+1L)
          target_version<-as.character(hit$version_id[[1L]])
          session$onFlushed(function() shiny::updateSelectInput(session,"version",
            choices=choices,selected=target_version),once=TRUE)
          notice("A compatible Luna screening version was created automatically; existing decisions will be restored without re-screening.")
        } else notice("AI screening started. Decisions already made are kept.")
      } else notice("AI screening started. Decisions already made are kept.")
    } else notice("Processing started. When it finishes, the result is saved as a new version automatically.")
  }
 }
 shiny::observeEvent(input$evidence_accept,{
  shiny::req(input$project,input$version,input$evidence_job)
  h<-saved_history()
  if(input$evidence_job %in% h$id){
    notice("This result is already saved in this version's history. No duplicate was created.")
    set_save_button(TRUE,"Already saved — no action needed")
    return()
  }
  view<-safe(request("view",list(project_id=input$project)))
  if(is.null(view)||is.null(view$jobs))return()
  j<-view$jobs
  hit<-j[j$id==input$evidence_job & j$version_id==input$version &
    j$state=="COMPLETE" & j$operation %in% names(web_b2_operations()),,drop=FALSE]
  if(nrow(hit)!=1L){
    notice("This result does not belong to the selected version. Choose the latest version in the Version bar.")
    set_save_button(TRUE,"No unsaved completed result")
    return()
  }
  result<-safe(request("evidence_accept",list(project_id=input$project,
    version_id=input$version,job_id=input$evidence_job)))
  if(is.null(result)){
    set_save_button(FALSE,"Save result as new evidence version")
    return()
  }
  if(identical(as.character(hit$operation[[1L]]),"discover_pdf_results"))
    saved(result,auto_load=TRUE,return_kind="DISCOVERY")
  else
    saved(result)
 })
}
