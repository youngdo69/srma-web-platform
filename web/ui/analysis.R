web_c1_ui <- function() shiny::tabPanel("Meta-analysis",
 shiny::uiOutput("analysis_stepper"),
 shiny::uiOutput("analysis_followups"),
 srma_step(1,"Choose the study data",hint="Pick a group of comparable results from your approved study data.",
  shiny::tableOutput("analysis_groups"),
  shiny::selectInput("analysis_group","Result group",character()),shiny::selectInput("analysis_rows","Data rows to include",character(),multiple=TRUE),
  shiny::uiOutput("analysis_km_note"),
  shiny::actionButton("analysis_catalog","Reload study data",class="btn-link btn-sm")),
 srma_step(2,"Set up the analysis plan",hint="Each choice is recorded with the plan.",
  shiny::selectInput("analysis_role","Analysis role",c("Choose"="","Primary"="PRIMARY","Secondary"="SECONDARY","Sensitivity"="SENSITIVITY","Subgroup"="SUBGROUP","Exploratory"="EXPLORATORY")),
  shiny::selectInput("analysis_parent","Main analysis this one belongs to (sensitivity/subgroup only)",c("Choose"="")),
  shiny::textInput("analysis_outcome","Outcome"),shiny::textInput("analysis_definition","Outcome or subgroup definition"),
  shiny::textInput("analysis_timepoint","Time point"),shiny::textInput("analysis_design","Study design"),shiny::textInput("analysis_population","Population or subset"),
  shiny::selectInput("analysis_basis","Estimates to use",c("Choose"="","Raw counts/measurements"="RAW","Adjusted estimates"="ADJUSTED","Unadjusted estimates"="UNADJUSTED")),
  srma_details(shiny::verbatimTextOutput("analysis_methods"),label="Statistical methods used"),
  shiny::checkboxInput("analysis_methods_confirm","I reviewed and accept these methods",FALSE),
  shiny::textAreaInput("analysis_exclusion_reason","Reason for leaving out the unselected rows"),shiny::textAreaInput("analysis_rationale","Reason for this analysis (e.g. protocol section)"),
  shiny::selectInput("analysis_diagnostics","Leave-one-out and influence checks",c("Choose"="","No"="no","Yes"="yes")),
  shiny::selectInput("analysis_exploratory","Funnel plot, Egger test and moderator checks (may be underpowered)",c("Choose"="","No"="no","Yes"="yes")),
  shiny::textInput("analysis_moderators","Moderator variables, separated by commas (leave blank for none). Needs at least 10 studies by default."),
  shiny::actionButton("analysis_save","Save plan",class="btn-primary")),
 srma_step(3,"Approve the plan",
  shiny::textOutput("analysis_status"),shiny::uiOutput("analysis_plan_summary"),shiny::uiOutput("analysis_plan_approval"),
  shiny::actionButton("analysis_load","Reload",class="btn-link btn-sm")),
 srma_step(4,"Run the analysis",hint="Run the approved plan. When it finishes, save the result to review it.",
  shiny::actionButton("analysis_run","Run analysis",class="btn-primary"),
  shiny::selectInput("analysis_job","Finished run",character()),shiny::actionButton("analysis_accept","Save result")),
 srma_step(5,"Review and approve the results",
  shiny::tableOutput("analysis_results"),shiny::uiOutput("analysis_warnings"),shiny::uiOutput("analysis_forest"),shiny::uiOutput("analysis_sroc"),shiny::tableOutput("analysis_linked"),
  shiny::selectInput("analysis_artifact","Result file (table or figure)",character()),shiny::downloadButton("analysis_download","Download"),
  shiny::checkboxInput("analysis_result_confirm","I checked the studies, outcome, time point, warnings and analysis role",FALSE),
  shiny::textAreaInput("analysis_result_rationale","Reason"),shiny::actionButton("analysis_approve","Approve results",class="btn-primary")))
web_c1_server <- function(input,output,session,request,safe,notice,refresh) {
 catalog<-shiny::reactiveVal(NULL);packet<-shiny::reactiveVal(NULL)
 args<-function()list(project_id=input$project,version_id=input$version)
 saved<-function(v){if(!is.null(v)){packet(NULL);catalog(NULL);refresh(refresh()+1L);all<-safe(request("view",list(project_id=v$project_id)));choices<-stats::setNames(all$versions$id,all$versions$label);shiny::updateSelectInput(session,"version",choices=choices,selected=v$version_id);session$onFlushed(function()shiny::updateSelectInput(session,"version",choices=choices,selected=v$version_id),once=TRUE);notice("New analysis version saved. Earlier approvals do not carry over.")}}
 shiny::observeEvent(list(input$project,input$version),{catalog(NULL);packet(NULL)})
 use_catalog<-function(x){catalog(x);if(!is.null(x)){shiny::updateSelectInput(session,"analysis_group",choices=c("Choose"="",x$groups$analysis_group));shiny::updateSelectInput(session,"analysis_parent",choices=c("Choose"="",stats::setNames(x$parents$version_id,x$parents$label)))}}
 shiny::observeEvent(input$analysis_catalog,use_catalog(safe(request("analysis_catalog",args()))))
 # Load automatically when the page opens or the version changes. A version
 # may be study data (catalog) or an analysis (plan/result); try both quietly.
 quiet<-function(action)tryCatch(request(action,args()),error=function(e)NULL)
 shiny::observeEvent(list(input$page,input$project,input$version),{
  if(!identical(input$page,"Meta-analysis")||!srma_has_text(input$project)||!srma_has_text(input$version))return()
  use_catalog(quiet("analysis_catalog"));packet(quiet("analysis_view"))},priority=-10)
 output$analysis_groups<-shiny::renderTable({x<-catalog();shiny::req(x);g<-x$groups[,intersect(c("analysis_group","meta_analysis_role","study_count","study_design","outcome","timepoint","effect_measure","next_action"),names(x$groups)),drop=FALSE]
  if("next_action" %in% names(g))g$next_action<-srma_plain_text(as.character(g$next_action));g})
 # Hazard ratios rebuilt from Kaplan-Meier curves: say so and offer the two
 # plan suggestions (reported HR first; sensitivity analysis without them).
 output$analysis_km_note<-shiny::renderUI({x<-catalog();g<-input$analysis_group %||b2% "";shiny::req(x,nzchar(g))
  km<-x$km[[g]];if(is.null(km)||!any(km$km))return(NULL)
  parents<-Filter(function(p)identical(p$group,g),x$parent_rows)
  shiny::div(class="srma-km-note",style="border-left:4px solid #2563eb;background:#f1f7fe;padding:10px 14px;margin:8px 0 12px;",
   shiny::strong("Hazard ratios rebuilt from Kaplan-Meier curves"),
   shiny::p(style="margin:6px 0;",paste0(sum(km$km)," hazard ratio(s) in this group were rebuilt from a published Kaplan-Meier curve: ",
    paste(unique(km$study_id[km$km]),collapse=", "),". A reported hazard ratio is used first; a sensitivity analysis without the rebuilt values is recommended.")),
   shiny::actionButton("analysis_km_reported_first","Select rows: reported hazard ratio first",class="btn-sm"),
   if(length(parents))shiny::actionButton("analysis_km_sensitivity","Set up the sensitivity analysis without rebuilt hazard ratios",class="btn-sm"))})
 shiny::observeEvent(input$analysis_km_reported_first,{x<-catalog();g<-input$analysis_group;shiny::req(x,nzchar(g %||b2% ""))
  z<-web_c1_km_suggestion(x$km[[g]],"reported_first");shiny::req(z)
  shiny::updateSelectInput(session,"analysis_rows",selected=z$rows)
  if(length(z$dropped))shiny::updateTextAreaInput(session,"analysis_exclusion_reason",value=z$reason)
  notice("Rows selected: reported hazard ratios first. Check the selection, then complete and save the plan.")})
 shiny::observeEvent(input$analysis_km_sensitivity,{x<-catalog();g<-input$analysis_group;shiny::req(x,nzchar(g %||b2% ""))
  ids<-names(Filter(function(p)identical(p$group,g),x$parent_rows))
  parent<-if(input$analysis_parent %in% ids)input$analysis_parent else ids[1]
  z<-safe(web_c1_km_suggestion(x$km[[g]],"without_km",x$parent_rows[[parent]]$row_ids));shiny::req(z)
  shiny::updateSelectInput(session,"analysis_role",selected="SENSITIVITY")
  shiny::updateSelectInput(session,"analysis_parent",selected=parent)
  shiny::updateSelectInput(session,"analysis_rows",selected=z$rows)
  shiny::updateTextAreaInput(session,"analysis_exclusion_reason",value=z$reason)
  shiny::updateTextAreaInput(session,"analysis_rationale",value=z$rationale)
  notice("Sensitivity analysis set up without rebuilt hazard ratios. Check the selection, then complete and save the plan.")})
 shiny::observeEvent(input$analysis_group,{x<-catalog();shiny::req(x,nzchar(input$analysis_group));m<-x$groups[x$groups$analysis_group==input$analysis_group,,drop=FALSE];shiny::req(nrow(m)==1);rows<-x$rows[x$rows$outcome_row_id %in% unlist(x$group_rows[[input$analysis_group]]),,drop=FALSE];shiny::updateSelectInput(session,"analysis_rows",choices=stats::setNames(rows$outcome_row_id,paste(rows$screening_id,rows$outcome_name,rows$timepoint)),selected=character());for(k in c("outcome","timepoint"))shiny::updateTextInput(session,paste0("analysis_",k),value=m[[k]]);shiny::updateTextInput(session,"analysis_design",value=m$study_design)
  # A sensitivity set that adds studies belongs to one main analysis: fill it in.
  if(identical(as.character(m$analysis_set_type %||b2% ""),"composite_sensitivity")) {
   ids<-names(Filter(function(p)web_c1_extends_parent(m,p$group),x$parent_rows))
   ids<-ids[ids %in% x$parents$version_id]
   if(length(ids)) {shiny::updateSelectInput(session,"analysis_role",selected="SENSITIVITY");shiny::updateSelectInput(session,"analysis_parent",selected=ids[1])} else
    notice("This sensitivity analysis adds studies to a main analysis. Finish and approve that main analysis first, then set up this one.")
  }})
 # Saved method settings, described for the researcher (the stored values are unchanged).
 output$analysis_methods<-shiny::renderText({m<-web_c1_methods()
  plain<-c(model="Model",estimator="Between-study variance (tau\u00b2)",inference="Confidence intervals",
   confidence="Confidence level",binary_correction="Studies with zero events",transformation="Effect scale")
  value<-unlist(m)
  if(identical(m$inference,"Knapp-Hartung"))value[["inference"]]<-"Knapp-Hartung adjustment"
  if(identical(m$estimator,"REML"))value[["estimator"]]<-"restricted maximum likelihood (REML)"
  if(identical(m$binary_correction,"0.5 only0; drop00 FALSE"))value[["binary_correction"]]<-
   "0.5 is added to each cell when one group has zero events; studies with no events in either group are kept"
  if(grepl("ratio measures log scale",m$transformation,fixed=TRUE))value[["transformation"]]<-
   "ratio measures (risk ratio, odds ratio) are pooled on the log scale"
  # A single-group proportion: the same stored settings, described for one group.
  x<-catalog();g<-input$analysis_group
  measure<-if(!is.null(x) && length(g)==1L && nzchar(g))x$groups$effect_measure[x$groups$analysis_group==g] else character()
  # A saved plan or result carries its own measure (no study-data list is loaded then).
  if(!length(measure) || !nzchar(as.character(measure[[1L]]))) {
   p<-packet();measure<-as.character(p$plan$effect_measure %||b2% "")
  }
  if(identical(as.character(measure),"PROP")) {
   if(identical(m$binary_correction,"0.5 only0; drop00 FALSE"))value[["binary_correction"]]<-
    "0.5 is added to the event and non-event counts when no participant or every participant has the outcome"
   value[["transformation"]]<-"proportions are pooled on the logit scale and back-transformed to percentages"
  }
  # A single-group mean or incidence rate, likewise.
  if(identical(as.character(measure),"MEAN")) {
   value[["binary_correction"]]<-"not applicable (means)"
   value[["transformation"]]<-"means are pooled on their original scale"
  }
  if(identical(as.character(measure),"IR")) {
   if(identical(m$binary_correction,"0.5 only0; drop00 FALSE"))value[["binary_correction"]]<-
    "0.5 is added to the event count of studies with no events"
   value[["transformation"]]<-"incidence rates are pooled on the log scale and back-transformed to rates per person-time"
  }
  if(identical(as.character(measure),"COR")) {
   value[["binary_correction"]]<-"not applicable (correlations)"
   value[["transformation"]]<-"correlation coefficients are pooled as Fisher's z and back-transformed to r"
  }
  # Diagnostic accuracy: one bivariate model for sensitivity and specificity.
  if(identical(as.character(measure),"DTA")) {
   value[["model"]]<-"bivariate random-effects model for sensitivity and specificity together (binomial GLMM); the Reitsma bivariate model is a sensitivity analysis"
   value[["estimator"]]<-"maximum likelihood (Laplace approximation)"
   value[["inference"]]<-"Wald intervals on the logit scale"
   value[["binary_correction"]]<-"none in the main model; the sensitivity analysis adds 0.5 to every cell of a study with a zero cell"
   value[["transformation"]]<-"sensitivity and specificity are modelled on the logit scale and back-transformed to percentages"
  }
  label<-ifelse(names(value) %in% names(plain),plain[names(value)],names(value))
  paste(label,value,sep=": ",collapse="\n")})
 shiny::observeEvent(input$analysis_save,{
  x<-catalog();shiny::req(x)
  safe({web_assert(isTRUE(input$analysis_methods_confirm)&&input$analysis_diagnostics %in% c("yes","no")&&input$analysis_exploratory %in% c("yes","no"),"Confirm the methods and choose each diagnostic option.")
   group_rows<-x$rows[x$rows$outcome_row_id %in% unlist(x$group_rows[[input$analysis_group]]),,drop=FALSE]
   excluded<-setdiff(group_rows$outcome_row_id,input$analysis_rows);mods<-trimws(strsplit(input$analysis_moderators %||b2% "",",",fixed=TRUE)[[1]]);mods<-mods[nzchar(mods)]
   spec<-list(group=input$analysis_group,row_ids=as.list(input$analysis_rows),role=input$analysis_role,outcome=input$analysis_outcome,definition=input$analysis_definition,timepoint=input$analysis_timepoint,design=input$analysis_design,population=input$analysis_population,estimate_basis=input$analysis_basis,methods=web_c1_methods(),exclusions=stats::setNames(as.list(rep(input$analysis_exclusion_reason,length(excluded))),excluded),rationale=input$analysis_rationale,parent_version=if(nzchar(input$analysis_parent))input$analysis_parent else NULL,diagnostics=input$analysis_diagnostics=="yes",exploratory=input$analysis_exploratory=="yes",moderators=as.list(mods))
   saved(request("analysis_plan",c(args(),list(spec=spec))))
  })
 })
 shiny::observeEvent(input$analysis_load,{packet(safe(request("analysis_view",args())));refresh(refresh()+1L)})
 output$analysis_status<-shiny::renderText({x<-packet();if(is.null(x))return("Load a saved analysis plan/result.");paste(srma_plain_text(x$plan$role),"—",srma_plain_text(x$stage),if(isTRUE(x$current))"— uses the latest study data" else "— older version: the study data have changed since")})
 output$analysis_plan_summary<-shiny::renderUI({x<-packet();shiny::req(x);p<-x$plan
  basis<-c(RAW="Raw counts/measurements",ADJUSTED="Adjusted estimates",UNADJUSTED="Unadjusted estimates")
  yn<-function(v)if(isTRUE(v))"Yes" else "No"
  shiny::tagList(srma_summary_list(list("Role"=p$role,"Outcome"=p$outcome,"Definition"=p$definition,
   "Time point"=p$timepoint,"Study design"=p$design,"Population"=p$population,
   "Estimates used"=unname(basis[as.character(p$estimate_basis %||b2% "")]),
   "Data rows included"=length(p$row_ids),"Leave-one-out diagnostics"=yn(p$diagnostics),
   "Exploratory diagnostics"=yn(p$exploratory),"Moderators"=unlist(p$moderators),"Reason"=p$rationale)),
   srma_json_details(p))})
 shiny::observeEvent(input$analysis_run,{j<-safe(request("submit",c(args(),list(operation="run_meta_analysis"))));if(!is.null(j))notice("Analysis started. Results will appear when it finishes.")})
 shiny::observe({shiny::invalidateLater(2000,session);shiny::req(packet());x<-safe(request("view",list(project_id=input$project)));shiny::req(x);j<-x$jobs[x$jobs$version_id==input$version&x$jobs$operation=="run_meta_analysis"&x$jobs$state=="COMPLETE",,drop=FALSE];j<-j[order(j$created_at,decreasing=TRUE),,drop=FALSE]
  # Keep the researcher's choice; otherwise preselect the newest finished run,
  # so "Save result" works without an extra pick.
  keep<-shiny::isolate(input$analysis_job);sel<-if(length(keep)&&keep %in% j$id)keep else if(nrow(j))j$id[[1L]] else character()
  shiny::updateSelectInput(session,"analysis_job",choices=stats::setNames(j$id,j$created_at),selected=sel)})
 shiny::observeEvent(input$analysis_accept,saved(safe(request("analysis_accept",c(args(),list(job_id=input$analysis_job))))))
 output$analysis_results<-shiny::renderTable({x<-packet();shiny::req(x$result)
  # Diagnostic accuracy: the linked pair and the measures derived from it.
  if(identical(as.character(x$result$summary$effect_measure),"DTA")&&is.list(x$result$dta$joint))
   return(srma_dta_result_table(x$result$dta$joint))
  labels<-c(studies="Number of studies",effect_measure="Effect measure",model_name="Model",tau2_method="Between-study variance method",
   inference_test="Confidence interval method",pooled_effect="Pooled effect",lower_ci="95% CI, lower",upper_ci="95% CI, upper",
   p_value="P value",tau2="Tau²",i2="I²",q="Cochran's Q",q_df="Q, degrees of freedom",q_p_value="Q test, P value",
   prediction_lower="95% prediction interval, lower",prediction_upper="95% prediction interval, upper")
  keys<-intersect(names(labels),names(x$result$summary))
  value<-vapply(keys,function(k)srma_format_number(x$result$summary[[k]],p_value=k %in% c("p_value","q_p_value")),character(1))
  # A single-group proportion: show the pooled values as percentages and drop
  # the P value, which has no comparison to test.
  if(identical(as.character(x$result$summary$effect_measure),"PROP")) {
   pct<-c(pooled_effect="Pooled proportion (%)",lower_ci="95% CI, lower (%)",upper_ci="95% CI, upper (%)",
    prediction_lower="95% prediction interval, lower (%)",prediction_upper="95% prediction interval, upper (%)")
   for(k in intersect(names(pct),keys)) {
    v<-suppressWarnings(as.numeric(x$result$summary[[k]]))
    if(length(v)==1L && is.finite(v)) {labels[[k]]<-pct[[k]];value[[k]]<-sprintf("%.1f",100*v)}
   }
   labels[["effect_measure"]]<-"Effect measure (single-group proportion)"
   keep<-keys!="p_value";keys<-keys[keep];value<-value[keep]
  }
  # A single-group mean or incidence rate: name the unit and drop the P value.
  sm<-as.character(x$result$summary$effect_measure)
  if(identical(sm,"MEAN")||identical(sm,"IR")) {
   unit<-as.character(x$result$summary$effect_unit %||b2% "")
   unit<-if(length(unit)==1L && !is.na(unit) && nzchar(unit))paste0(" (",unit,")") else ""
   what<-if(identical(sm,"MEAN"))"Pooled mean" else "Pooled incidence rate"
   lab<-c(pooled_effect=what,lower_ci="95% CI, lower",upper_ci="95% CI, upper",
    prediction_lower="95% prediction interval, lower",prediction_upper="95% prediction interval, upper")
   for(k in intersect(names(lab),keys))labels[[k]]<-paste0(lab[[k]],unit)
   labels[["effect_measure"]]<-if(identical(sm,"MEAN"))"Effect measure (single-group mean)" else
    "Effect measure (single-group incidence rate)"
   keep<-keys!="p_value";keys<-keys[keep];value<-value[keep]
  }
  # A correlation: the pooled r with its interval; tau-squared is on the
  # Fisher's z scale. No P value is shown, as for other single estimates.
  if(identical(sm,"COR")) {
   lab<-c(pooled_effect="Pooled correlation (r)",prediction_lower="95% prediction interval, lower",
    prediction_upper="95% prediction interval, upper",tau2="Tau² (Fisher's z scale)")
   for(k in intersect(names(lab),keys))labels[[k]]<-lab[[k]]
   for(k in intersect(c("pooled_effect","lower_ci","upper_ci","prediction_lower","prediction_upper"),keys))
    value[[k]]<-web_c2_cor_num(x$result$summary[[k]],digits=3L)
   labels[["effect_measure"]]<-"Effect measure (correlation coefficient)"
   keep<-keys!="p_value";keys<-keys[keep];value<-value[keep]
  }
  data.frame(Statistic=unname(labels[keys]),Value=unname(value),check.names=FALSE)})
 output$analysis_warnings<-shiny::renderUI({x<-packet();shiny::req(x);w<-unlist(x$result$warnings);if(!length(w))return(NULL)
  shiny::div(class="srma-inline-status",shiny::strong("Warnings"),shiny::tags$ul(lapply(w,shiny::tags$li)))})
 output$analysis_linked<-shiny::renderTable({x<-packet();shiny::req(x);x$linked})
 shiny::observe({x<-packet();shiny::req(x);a<-x$artifacts;shiny::updateSelectInput(session,"analysis_artifact",choices=if(length(a$id))stats::setNames(a$id,a$logical_name) else character())})
 output$analysis_download<-shiny::downloadHandler(filename=function(){x<-packet();shiny::req(x);x$artifacts$logical_name[match(input$analysis_artifact,x$artifacts$id)]},content=function(file){shiny::req(!is.null(safe(request("download",list(project_id=input$project,artifact_id=input$analysis_artifact,destination=file)))))})
 output$analysis_sroc<-shiny::renderUI({x<-packet();shiny::req(x$result$sroc_path);a<-x$artifacts;hit<-which(a$logical_name==basename(x$result$sroc_path));shiny::req(length(hit)==1);f<-tempfile(fileext=".pdf");on.exit(unlink(f));shiny::req(!is.null(safe(request("download",list(project_id=input$project,artifact_id=a$id[hit],destination=f)))));shiny::tags$iframe(title="Summary ROC plot",src=paste0("data:application/pdf;base64,",base64enc::base64encode(f)),width="100%",height="650")})
 output$analysis_forest<-shiny::renderUI({x<-packet();shiny::req(x$result$forest_path);a<-x$artifacts;hit<-which(a$logical_name==basename(x$result$forest_path));shiny::req(length(hit)==1);f<-tempfile(fileext=".pdf");on.exit(unlink(f));shiny::req(!is.null(safe(request("download",list(project_id=input$project,artifact_id=a$id[hit],destination=f)))));shiny::tags$iframe(title="Forest plot",src=paste0("data:application/pdf;base64,",base64enc::base64encode(f)),width="100%",height="650")})
 # In-page approval of the saved analysis plan (previously only reachable from
 # another page). The service still enforces stage, current evidence and an
 # explicit rationale; this only records the researcher's own decision.
 plan_gates<-shiny::reactive({refresh();x<-packet();shiny::req(x,input$project,input$version)
  v<-safe(request("view",list(project_id=input$project)));shiny::req(v)
  g<-v$gates;if(is.null(g)||!nrow(g))return(g)
  g[g$version_id==input$version&g$gate_type=="analysis_plan",,drop=FALSE]})
 output$analysis_plan_approval<-shiny::renderUI({x<-packet();shiny::req(x);if(!identical(x$stage,"PLAN"))return(NULL)
  g<-plan_gates();if(is.null(g)||!nrow(g))return(NULL)
  if(any(g$status=="APPROVED"))return(shiny::div(class="srma-inline-status ok","This plan is approved. You can run the analysis."))
  if(!any(g$status=="PENDING"))return(shiny::div(class="srma-inline-status","This plan was not approved. Save a revised plan to continue."))
  shiny::div(class="srma-inline-approval",shiny::strong("Approve this analysis plan"),
   shiny::p("Check the plan above. Your approval is recorded with your name and reason."),
   shiny::textAreaInput("analysis_plan_reason","Reason *",rows=2),
   shiny::actionButton("analysis_plan_approve","Approve plan",class="btn-primary"),
   shiny::actionButton("analysis_plan_reject","Reject plan",class="btn-outline-danger"))})
 decide_plan<-function(decision){g<-plan_gates();reason<-trimws(input$analysis_plan_reason %||b2% "")
  pending<-if(is.null(g))g else g[g$status=="PENDING",,drop=FALSE]
  if(is.null(pending)||nrow(pending)!=1L){notice("This plan has no open approval. Load the plan again.");return()}
  if(!nzchar(reason)){notice("Enter a reason for your decision.");return()}
  done<-safe({request("decide_gate",list(project_id=input$project,gate_id=pending$id[[1L]],decision=decision,rationale=reason));TRUE})
  if(isTRUE(done)){shiny::updateTextAreaInput(session,"analysis_plan_reason",value="");refresh(refresh()+1L)
   notice(if(decision=="APPROVED")"Analysis plan approved. You can now run the analysis." else "Analysis plan rejected. Save a revised plan to continue.")}}
 output$analysis_stepper<-shiny::renderUI({x<-packet()
  if(is.null(x)){c<-catalog()
   if(is.null(c))return(srma_step_banner(1,5,"Choose the study data","Select a version with approved study data."))
   return(srma_step_banner(1,5,"Choose the study data and set up the plan"))}
  if(!isTRUE(x$current))return(srma_step_banner(0,5,"This is an older version","Newer study data exist, so it cannot be used further."))
  if(identical(x$stage,"PLAN")){g<-tryCatch(plan_gates(),error=function(e)NULL);st<-if(is.null(g)||!nrow(g))"" else g$status
   if(any(st=="APPROVED"))return(srma_step_banner(4,5,"Run the analysis"))
   if(length(st)&&!any(st=="PENDING"))return(srma_step_banner(2,5,"Revise the plan","The plan was not approved."))
   return(srma_step_banner(3,5,"Approve the plan"))}
  if(identical(x$stage,"RESULT"))return(srma_step_banner(5,5,"Review and approve the results"))
  if(identical(x$stage,"APPROVED"))return(srma_step_banner(5,5,"Results approved","You can continue to the manuscript.",done=TRUE))
  NULL})
 shiny::observeEvent(input$analysis_plan_approve,decide_plan("APPROVED"))
 shiny::observeEvent(input$analysis_plan_reject,decide_plan("REJECTED"))
 shiny::observeEvent(input$analysis_approve,saved(safe(request("analysis_approve",c(args(),list(confirmed=isTRUE(input$analysis_result_confirm),rationale=input$analysis_result_rationale))))))
}

# Result table for a diagnostic accuracy analysis (one row of
# dta_joint_summary.csv from R/27). Percentages for sensitivity and
# specificity; ratios to two decimals; variances on the logit scale.
srma_dta_result_table <- function(j) {
 n<-function(k){v<-suppressWarnings(as.numeric(j[[k]] %||b2% NA));if(length(v)==1L)v else NA_real_}
 txt<-function(k){v<-j[[k]];if(is.null(v)||length(v)!=1L||is.na(v))"" else as.character(v)}
 pct<-function(k)if(is.finite(n(k)))sprintf("%.1f",100*n(k)) else "not available"
 pci<-function(k,lo=paste0(k,"_lower"),hi=paste0(k,"_upper"))if(is.finite(n(k)))paste0(pct(k)," (",pct(lo),"\u2013",pct(hi),")") else "not available"
 r2<-function(k)if(is.finite(n(k)))sprintf("%.2f",n(k)) else "not available"
 rci<-function(k)if(is.finite(n(k)))paste0(r2(k)," (",r2(paste0(k,"_lower")),"\u2013",r2(paste0(k,"_upper")),")") else "not available"
 v3<-function(k)if(is.finite(n(k)))sprintf("%.3f",n(k)) else "not available"
 rows<-c("Number of studies"=srma_format_number(n("studies")),
  "People with the condition"=srma_format_number(n("diseased_n")),
  "People without the condition"=srma_format_number(n("non_diseased_n")),
  "Model"=txt("model_name"))
 if(nzchar(txt("fallback_reason")))rows<-c(rows,"Why the simpler model was used"=txt("fallback_reason"))
 rows<-c(rows,
  "Pooled sensitivity, % (95% CI)"=pci("sensitivity"),
  "Pooled specificity, % (95% CI)"=pci("specificity"),
  "Sensitivity, 95% prediction interval (%)"=if(is.finite(n("sensitivity_pred_lower")))paste0(pct("sensitivity_pred_lower"),"\u2013",pct("sensitivity_pred_upper")) else "not available",
  "Specificity, 95% prediction interval (%)"=if(is.finite(n("specificity_pred_lower")))paste0(pct("specificity_pred_lower"),"\u2013",pct("specificity_pred_upper")) else "not available",
  "Diagnostic odds ratio (95% CI)"=rci("dor"),
  "Positive likelihood ratio (95% CI)"=rci("lr_positive"),
  "Negative likelihood ratio (95% CI)"=rci("lr_negative"),
  "Tau\u00b2 of sensitivity (logit scale)"=v3("tau2_logit_sensitivity"),
  "Tau\u00b2 of specificity (logit scale)"=v3("tau2_logit_specificity"),
  "Correlation of sensitivity and specificity (logit scale)"=v3("rho"),
  "Sensitivity analysis model"=if(nzchar(txt("sa_model_name")))txt("sa_model_name") else txt("sa_fallback_reason"),
  "Sensitivity analysis: pooled sensitivity, % (95% CI)"=pci("sa_sensitivity"),
  "Sensitivity analysis: pooled specificity, % (95% CI)"=pci("sa_specificity"),
  "2\u00d72 tables rebuilt from reported sensitivity and specificity"=srma_format_number(n("rebuilt_tables")),
  "2\u00d72 tables completed from group sizes"=srma_format_number(n("completed_tables")),
  "Deeks' funnel plot asymmetry test"=if(identical(txt("deeks_status"),"DONE"))paste0("P = ",srma_format_number(n("deeks_p_value"),p_value=TRUE)) else txt("deeks_note"))
 data.frame(Statistic=names(rows),Value=unname(rows),check.names=FALSE)
}
