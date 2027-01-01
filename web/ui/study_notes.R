# Follow-ups from the study notes: one list, shown on the analysis and
# manuscript pages, and the note itself beside the evidence tables.
web_study_kind_label <- function(kind)switch(kind,OVERLAP="Shared patients",SENSITIVITY="Sensitivity analysis",
  DEVIATION="Protocol deviation",AUTHOR_QUERY="Question for the authors",CHECK="Check before pooling",kind)
web_study_kind_help <- function(kind)switch(kind,
  OVERLAP="These two studies cannot be put in the same analysis. Nothing to do.",
  SENSITIVITY="Run a sensitivity analysis without this study and approve its result; it is then marked as done by itself. If you will not run it, give the reason.",
  DEVIATION="Check the sentence. It is printed in the Methods.",
  AUTHOR_QUERY="Record what the authors answered, or why there is no answer.",
  CHECK="Record what you checked. This is not printed in the manuscript.","")
web_study_choice_labels <- function(kind) {
  labels<-switch(kind,
    OVERLAP=c("They do not share patients"="NOT_NEEDED"),
    SENSITIVITY=c("Not done"="NOT_DONE","Not needed"="NOT_NEEDED"),
    DEVIATION=c("Report this sentence"="DONE","Not a deviation"="NOT_NEEDED"),
    AUTHOR_QUERY=c("The authors answered"="DONE","No answer, or not asked"="NOT_DONE","Not needed"="NOT_NEEDED"),
    CHECK=c("Checked"="DONE","Not needed"="NOT_NEEDED"))
  c("Choose"="",labels)
}
web_study_status_label <- function(i)switch(paste(i$kind,i$status),"OVERLAP ENFORCED"="Applied automatically",
  "SENSITIVITY DONE"="Done: approved result found","DEVIATION DONE"="Sentence confirmed","AUTHOR_QUERY DONE"="Answered",
  "CHECK DONE"="Checked",switch(i$status,NOT_DONE="Not done, reason recorded",NOT_NEEDED="Not needed","To settle"))
# The note of one report, beside the table that is being reviewed.
web_study_note_box <- function(packet,screening_id) {
  r<-web_study_note(packet,screening_id)
  if(is.null(r))return(NULL)
  shiny::div(class="srma-study-note",style="margin:10px 0;padding:9px 12px;border-left:3px solid #d97706;background:#fffbeb;",
    shiny::strong("Your note on this study"),
    shiny::p(`data-srma-no-i18n`="true",style="margin:4px 0 0;white-space:pre-line;",r$note))
}
# What the toolkit will remember from the notes, shown while they are written.
web_study_note_preview <- function(packet,screening_id) {
  r<-web_study_note(packet,screening_id)
  if(is.null(r) || !identical(r$decision,"Include") || !nzchar(r$study))return(NULL)
  items<-Filter(function(i)r$study %in% unlist(i$studies),web_study_note_items(packet))
  if(!length(items))return(NULL)
  shiny::div(class="srma-study-note-preview",style="margin:10px 0;padding:9px 12px;border-left:3px solid #2563eb;background:#f1f7fe;",
    shiny::strong("The toolkit will follow up on your saved note"),
    shiny::tags$ul(style="margin:4px 0 0;",lapply(items,function(i)shiny::tags$li(shiny::span(web_study_kind_label(i$kind)),
      if(identical(i$kind,"OVERLAP"))shiny::span(`data-srma-no-i18n`="true",paste0(" (",paste(unlist(i$studies),collapse=", "),")"))))))
}
web_study_followup_card <- function(i,prefix,editing=FALSE,draft=function(id)NULL) {
  id<-function(part)paste(prefix,part,substr(i$key,1L,12L),sep="_")
  click<-function(action)sprintf("Shiny.setInputValue('study_followup_click',{action:'%s',key:'%s',prefix:'%s'},{priority:'event'})",action,i$key,prefix)
  final<-identical(i$kind,"SENSITIVITY") && identical(i$status,"DONE")
  printed<-web_study_printed(i$kind,i$status) && nzchar(i$text)
  form<-isTRUE(editing)
  shiny::div(class="srma-followup",style=paste0("margin:6px 0;padding:8px 14px;border:1px solid #e2e8f0;border-radius:8px;border-left:4px solid ",
      if(i$settled)"#16a34a" else "#d97706",";background:#fff;"),
    shiny::div(style="display:flex;flex-wrap:wrap;gap:8px;align-items:baseline;",
      shiny::strong(web_study_kind_label(i$kind)),
      shiny::span(`data-srma-no-i18n`="true",paste(unlist(i$studies),collapse=" + ")),
      shiny::span(style=paste0("margin-left:auto;font-size:12px;color:",if(i$settled)"#166534" else "#9a3412",";"),web_study_status_label(i))),
    shiny::p(`data-srma-no-i18n`="true",style="margin:4px 0;color:#475569;",i$note),
    if(i$settled && nzchar(i$text))shiny::p(style="margin:4px 0;",shiny::span(if(printed)"Printed in the manuscript:" else "Your record:"),
      shiny::span(`data-srma-no-i18n`="true",paste0(" ",i$text))),
    if(form)shiny::tagList(
      shiny::p(style="margin:4px 0;font-size:13px;",web_study_kind_help(i$kind)),
      shiny::selectInput(id("status"),"What happened?",web_study_choice_labels(i$kind),
        selected=if(i$status %in% web_study_statuses(i$kind))i$status else
          draft(id("status")) %||b2% (if(identical(i$kind,"DEVIATION"))"DONE" else ""),width="100%"),
      shiny::textAreaInput(id("text"),"Reason or sentence (in English)",
        value=if(nzchar(i$text))i$text else draft(id("text")) %||b2% (i$suggested %||b2% ""),rows=2,width="100%"),
      shiny::tags$button(type="button",class="btn btn-primary btn-sm",onclick=click("save"),"Save"),
      shiny::tags$button(type="button",class="btn btn-link btn-sm",onclick=click("cancel"),"Cancel"))
    else if(!final)shiny::tags$button(type="button",class=if(i$settled)"btn btn-link btn-sm" else "btn btn-default btn-sm",
      style=if(i$settled)"padding-left:0;" else NULL,onclick=click("edit"),if(i$settled)"Change" else "Settle"))
}
web_study_followup_panel <- function(state,prefix,editing="",adding=FALSE,draft=function(id)NULL,expand=FALSE) {
  if(is.null(state) || !length(state$studies))return(NULL)
  items<-state$items;open<-Filter(function(i)!i$settled,items);done<-Filter(function(i)i$settled,items)
  card<-function(i)web_study_followup_card(i,prefix,identical(i$key,editing),draft)
  click<-function(action)sprintf("Shiny.setInputValue('study_followup_click',{action:'%s',key:'',prefix:'%s'},{priority:'event'})",action,prefix)
  manuscript<-identical(prefix,"manuscript")
  # On the analysis pages only what matters for pooling is open; the rest waits.
  later<-if(manuscript)list() else Filter(function(i)i$kind %in% c("DEVIATION","AUTHOR_QUERY"),open)
  now<-Filter(function(i)!i$key %in% vapply(later,`[[`,character(1),"key"),open)
  shiny::div(class="srma-followups",style="margin:12px 0;padding:12px 16px;border:1px solid #cbd5e1;border-radius:10px;background:#f8fafc;",
    shiny::h4(style="margin-top:0;","Follow-ups from your study notes"),
    if(!length(items))shiny::p("Your notes ask for nothing more.") else if(length(open))
      shiny::tagList(shiny::p(paste0(length(open)," of ",length(items)," still to settle.")),
        shiny::p(if(manuscript)"Settle them before you generate the manuscript." else
          "You can run your analyses now. They must be settled before the manuscript.")) else
      shiny::p(style="color:#166534;",paste0("All ",length(items)," follow-ups are settled.")),
    if(isTRUE(state$changed))shiny::p(style="color:#9a3412;",
      "These follow-ups changed after this manuscript was planned. Generate the manuscript again to include them."),
    lapply(now,card),
    if(length(later))shiny::tags$details(open=if(isTRUE(expand))NA else NULL,
      shiny::tags$summary(paste0("To settle before the manuscript: ",length(later))),lapply(later,card)),
    if(length(done))shiny::tags$details(open=if(editing %in% vapply(done,`[[`,character(1),"key"))NA else NULL,
      shiny::tags$summary(paste0("Settled: ",length(done))),lapply(done,card)),
    if(length(state$notes))shiny::tags$details(shiny::tags$summary("Show all notes on the included studies"),
      lapply(state$notes,function(n)shiny::p(`data-srma-no-i18n`="true",style="white-space:pre-line;",shiny::strong(n$study),": ",n$note))),
    if(!adding)shiny::tags$button(type="button",class="btn btn-link btn-sm",style="padding-left:0;",onclick=click("open_add"),"Add a follow-up")
    else shiny::div(style="margin-top:8px;padding:10px 14px;border:1px dashed #94a3b8;border-radius:8px;",
      shiny::selectInput(paste0(prefix,"_add_kind"),"Kind",c("Choose"="",stats::setNames(web_study_kinds(),vapply(web_study_kinds(),web_study_kind_label,character(1))))),
      shiny::selectInput(paste0(prefix,"_add_studies"),"Study (choose two for shared patients)",unlist(state$studies),multiple=TRUE),
      shiny::textAreaInput(paste0(prefix,"_add_note"),"What should be followed up? (in English)",rows=2,width="100%"),
      shiny::tags$button(type="button",class="btn btn-primary btn-sm",onclick=click("add"),"Add"),
      shiny::tags$button(type="button",class="btn btn-link btn-sm",onclick=click("cancel"),"Cancel")))
}
web_study_followup_pages <- function()c(analysis="Meta-analysis",nma="Network Meta-analysis",manuscript="Manuscript")
web_study_followup_server <- function(input,output,session,request,safe,notice,refresh) {
  state<-shiny::reactiveVal(NULL);editing<-shiny::reactiveVal("");adding<-shiny::reactiveVal(FALSE);expand<-shiny::reactiveVal(FALSE)
  args<-function()list(project_id=input$project,version_id=input$version)
  # Versions without reviewed studies have no follow-ups; that is not an error.
  load<-function()state(tryCatch(request("study_followups",args()),error=function(e)NULL))
  shiny::observeEvent(list(input$page,input$project,input$version,refresh()),{
    editing("");adding(FALSE);expand(FALSE)
    if(!isTRUE(input$page %in% web_study_followup_pages()) || !srma_has_text(input$project) || !srma_has_text(input$version)) {
      state(NULL);return()
    }
    load()
  },priority=-10)
  lapply(names(web_study_followup_pages()),function(prefix) {
    output[[paste0(prefix,"_followups")]]<-shiny::renderUI({
      if(!identical(input$page,web_study_followup_pages()[[prefix]]))return(NULL)
      # Saving one answer redraws the list; text already typed elsewhere stays.
      web_study_followup_panel(state(),prefix,editing(),adding(),function(id)shiny::isolate(input[[id]]),expand())
    })
  })
  shiny::observeEvent(input$study_followup_click,{
    z<-input$study_followup_click;prefix<-as.character(z$prefix %||b2% "");key<-as.character(z$key %||b2% "")
    if(!prefix %in% names(web_study_followup_pages()))return()
    switch(as.character(z$action %||b2% ""),
      edit={
        editing(key)
        hit<-Filter(function(i)identical(i$key,key),state()$items)
        if(length(hit) && !isTRUE(hit[[1L]]$settled) && hit[[1L]]$kind %in% c("DEVIATION","AUTHOR_QUERY"))expand(TRUE)
      },
      cancel={editing("");adding(FALSE)},
      open_add=adding(TRUE),
      save={
        part<-substr(key,1L,12L)
        v<-safe(request("study_followup_save",c(args(),list(key=key,status=input[[paste(prefix,"status",part,sep="_")]] %||b2% "",
          text=input[[paste(prefix,"text",part,sep="_")]] %||b2% ""))))
        if(!is.null(v)) {editing("");load();notice("Follow-up saved.")}
      },
      add={
        v<-safe(request("study_followup_add",c(args(),list(kind=input[[paste0(prefix,"_add_kind")]] %||b2% "",
          studies=as.list(input[[paste0(prefix,"_add_studies")]]),note=input[[paste0(prefix,"_add_note")]] %||b2% ""))))
        if(!is.null(v)) {adding(FALSE);load();notice("Follow-up added.")}
      })
  },ignoreInit=TRUE)
  state
}
