# Operator-controlled approval and append-only call journal. An unresolved
# reservation can have reached the provider and must never be sent again.
# Responses endpoint of the AI provider. The engine rule also accepts a local
# recording/replay server (SRMA_AI_REPLAY_URL, loopback only) for tests.
web_ai_responses_url <- function() {
  root<-get0("web_root",ifnotfound=Sys.getenv("SRMA_ENGINE_ROOT",getwd()))
  e<-new.env();sys.source(file.path(root,"R","utils","ai_endpoint_utils.R"),envir=e)
  paste0(e$srma_ai_base_url(),"/responses")
}
web_r40_ai_steps <- function() c("01_numeric_claim_mapping","02_cross_section_consistency")

web_r40_ai_write <- function(value,path) {
  tmp<-tempfile(".r40-",tmpdir=dirname(path))
  on.exit(unlink(tmp),add=TRUE)
  jsonlite::write_json(list(value=value,sha256=web_c2_hash(value)),tmp,auto_unbox=TRUE,null="null",digits=NA)
  Sys.chmod(tmp,"0600")
  web_assert(!file.exists(path) && file.rename(tmp,path),"Unable to preserve the R/40 journal.","SYSTEM_FAILED")
}

web_r40_ai_read <- function(path,limit=2e6) {
  web_assert(isTRUE(file.info(path)$size<=limit),"R/40 journal record is missing or oversized.","SYSTEM_FAILED")
  x<-jsonlite::read_json(path,simplifyVector=FALSE)
  web_assert(identical(x$sha256,web_c2_hash(x$value)),"R/40 journal integrity failed.","ARTIFACT_INTEGRITY_FAILED")
  x$value
}

# Output allowance of one R/40 step. Reasoning models count their reasoning in
# output tokens, so the cross-section audit of a full manuscript can need more
# than 12000 (a GPT-5.5 run stopped there with AI_RESPONSE_INCOMPLETE,
# 2026-12-14). The operator's model file sets it; this ceiling bounds it.
web_r40_ai_output_ceiling <- function() 32000L
web_r40_ai_output_tokens <- function(offer) {
  x<-suppressWarnings(as.integer(offer$max_output_tokens %||b2% 12000L))
  if(length(x)!=1L || is.na(x) || x<1L)12000L else min(x,web_r40_ai_output_ceiling())
}

web_r40_ai_dir <- function(settings,fingerprint) {
  web_assert(srma_qc_link_sha(fingerprint),"Invalid R/40 approval scope.")
  web_inside(file.path(settings$data_root,"r40-ai",fingerprint),settings$data_root,FALSE)
}

web_r40_ai_uint <- function(x,maximum=1e9) is.numeric(x) && length(x)==1L && is.finite(x) &&
  x>=0 && x<=maximum && x==floor(x)

web_r40_ai_validate_grant <- function(g,scope,mode) {
  numbers<-g[c("budget_microusd","max_input_tokens","max_output_tokens","input_microusd_per_million",
    "cached_input_microusd_per_million","output_microusd_per_million")]
  web_assert(identical(g$scope,scope) && identical(g$mode,mode) && nzchar(srma_qc_one(g$operator)) &&
    length(numbers)==6L && all(vapply(numbers,web_r40_ai_uint,logical(1))) &&
    g$max_input_tokens>0 && g$max_output_tokens>0 && g$max_output_tokens<=web_r40_ai_output_ceiling() &&
    g$input_microusd_per_million>=g$cached_input_microusd_per_million &&
    isTRUE(g$expires_at>as.numeric(Sys.time())) && web_r40_ai_uint(g$expires_at,1e11) &&
    grepl("^[a-zA-Z0-9._-]+$",srma_qc_one(g$model)) &&
    (is.null(g$service_tier) || identical(g$service_tier,"flex")) &&
    (is.null(g$prompt_cache_retention) || identical(g$prompt_cache_retention,"in_memory") ||
      identical(g$prompt_cache_retention,"24h")),
    "R/40 call approval is invalid or expired.","USER_ACTION_REQUIRED")
  if(mode=="LIVE")web_assert(g$budget_microusd>0 && g$input_microusd_per_million>0 &&
    g$output_microusd_per_million>0 && grepl("-[0-9]{4}-[0-9]{2}-[0-9]{2}$",g$model) &&
    nzchar(srma_qc_one(g$rate_source)) && web_r40_ai_uint(g$model_context_tokens) &&
    g$model_context_tokens>0 && g$max_input_tokens>=g$model_context_tokens,
    "Live R/40 needs a priced, fixed model snapshot and its full context ceiling.","USER_ACTION_REQUIRED")
  reserve<-ceiling((as.double(g$max_input_tokens)*g$input_microusd_per_million+
    as.double(g$max_output_tokens)*g$output_microusd_per_million)/1e6)
  web_assert(reserve*length(web_r40_ai_steps())<=g$budget_microusd,
    "R/40 approval cannot cover the maximum charge of the authorized steps.","USER_ACTION_REQUIRED")
  reserve
}

web_r40_ai_grant <- function(settings,scope,grant,mode) {
  grant$scope<-scope
  grant$mode<-mode
  web_r40_ai_validate_grant(grant,scope,mode)
  dir<-web_r40_ai_dir(settings,scope$fingerprint)
  dir.create(dir,recursive=TRUE,showWarnings=FALSE,mode="0700")
  web_assert(dir.create(file.path(dir,"approval"),mode="0700",showWarnings=FALSE),
    "An R/40 approval already exists for this scope.","USER_ACTION_REQUIRED")
  web_r40_ai_write(grant,file.path(dir,"approval","grant.json"))
  invisible(TRUE)
}

web_r40_ai_revoke <- function(settings,scope,operator) {
  dir<-web_r40_ai_dir(settings,scope$fingerprint)
  approval<-web_inside(file.path(dir,"approval"),settings$data_root)
  grant<-web_r40_ai_read(web_inside(file.path(approval,"grant.json"),settings$data_root))
  web_assert(identical(grant$scope,scope) && identical(grant$operator,operator),"Only the recorded operator can revoke this approval.")
  if(dir.create(file.path(approval,"revoked"),mode="0700",showWarnings=FALSE))
    web_r40_ai_write(list(scope=scope,operator=operator,at=web_now()),file.path(approval,"revoked","record.json"))
  invisible(TRUE)
}

web_r40_ai_cost <- function(usage,g) {
  input<-usage$input_tokens
  cached<-usage$cached_input_tokens
  output<-usage$output_tokens
  web_assert(web_r40_ai_uint(input,g$max_input_tokens) && web_r40_ai_uint(cached,input) &&
    web_r40_ai_uint(output,g$max_output_tokens),"R/40 provider usage is missing or outside its approved bounds.","SYSTEM_FAILED")
  ceiling(((as.double(input)-cached)*g$input_microusd_per_million+as.double(cached)*g$cached_input_microusd_per_million+
    as.double(output)*g$output_microusd_per_million)/1e6)
}

# What this project has been billed for R/40 AI steps (recorded results), plus the
# reserved maximum of calls whose outcome is unknown: those may also be billed.
web_r40_ai_project_spend <- function(settings,project_id) {
  total<-0;checks<-0L;outstanding<-0
  for(dir in list.dirs(file.path(settings$data_root,"r40-ai"),recursive=FALSE)) {
    cost<-0
    for(step in web_r40_ai_steps())tryCatch({
      slot<-file.path(dir,step)
      reservation<-web_r40_ai_read(file.path(slot,"reservation.json"))
      if(identical(reservation$scope$project_id,project_id)) {
        if(file.exists(file.path(slot,"result.json"))) {
          result<-web_r40_ai_read(file.path(slot,"result.json"))
          if(web_r40_ai_uint(result$cost_microusd))cost<-cost+result$cost_microusd
        } else if(!web_r40_ai_refused(slot) && web_r40_ai_uint(reservation$reserve_microusd))
          outstanding<-outstanding+reservation$reserve_microusd
      }
    },error=function(e)NULL)
    if(cost>0){total<-total+cost;checks<-checks+1L}
  }
  list(spent_microusd=total,checks=checks,outstanding_microusd=outstanding)
}

# T3 (2026-12): in-app approval and a server-enforced project budget. Models and
# prices come from the operator's configuration, never from the browser.
web_r40_ai_offers <- function(settings) {
  f<-file.path(settings$engine_root,"web/config/r40_ai_models.json")
  x<-if(file.exists(f))tryCatch(jsonlite::read_json(f,simplifyVector=FALSE),error=function(e)NULL)
  rates<-function(r)is.list(r) && all(vapply(r[c("input","cached_input","output")],web_r40_ai_uint,logical(1))) &&
    r$input>0 && r$output>0 && r$input>=r$cached_input
  ok<-function(o)is.list(o) && grepl("^[a-zA-Z0-9._-]+-[0-9]{4}-[0-9]{2}-[0-9]{2}$",srma_qc_one(o$model)) &&
    web_r40_ai_uint(o$context_tokens) && o$context_tokens>0 && rates(o$standard) && (is.null(o$flex) || rates(o$flex))
  models<-Filter(ok,if(is.list(x$models))x$models else list())
  list(rate_source=srma_qc_one(x$rate_source),models=if(nzchar(srma_qc_one(x$rate_source)))models else list())
}
# Operator ceiling for any project budget set in the app (USD, default 50).
web_r40_ai_budget_cap <- function() {
  v<-suppressWarnings(as.numeric(Sys.getenv("SRMA_R40_MAX_PROJECT_BUDGET_USD","50")))
  if(length(v)!=1L || is.na(v) || v<0)0 else round(v*1e6)
}
web_r40_ai_budget_dir <- function(settings,project_id) {
  web_assert(is.character(project_id) && length(project_id)==1L && grepl("^[A-Za-z0-9_-]{1,80}$",project_id),
    "Invalid project.","VALIDATION_FAILED")
  web_inside(file.path(settings$data_root,"r40-ai-budget",project_id),settings$data_root,FALSE)
}
# The latest budget record of the project (append-only), or NULL when none was set.
web_r40_ai_budget <- function(settings,project_id) {
  files<-sort(list.files(web_r40_ai_budget_dir(settings,project_id),"^[0-9]{14}-[a-z0-9]+[.]json$",full.names=TRUE))
  if(!length(files))return(NULL)
  b<-web_r40_ai_read(tail(files,1L))
  web_assert(is.list(b) && identical(b$project_id,project_id) && web_r40_ai_uint(b$budget_microusd,1e10),
    "The project AI budget record is invalid.","ARTIFACT_INTEGRITY_FAILED")
  b
}
web_r40_ai_budget_set <- function(settings,project_id,budget_microusd,actor) {
  cap<-web_r40_ai_budget_cap()
  web_assert(web_r40_ai_uint(budget_microusd,1e10) && budget_microusd>0 && budget_microusd<=cap,
    paste0("Enter a project budget above USD 0 and at most USD ",sprintf("%.2f",cap/1e6),"."),"USER_ACTION_REQUIRED")
  dir<-web_r40_ai_budget_dir(settings,project_id)
  dir.create(dir,recursive=TRUE,showWarnings=FALSE,mode="0700")
  record<-list(project_id=project_id,budget_microusd=budget_microusd,set_by=actor,at=web_now())
  web_r40_ai_write(record,file.path(dir,paste0(sprintf("%014.0f",as.numeric(Sys.time())*1000),"-",
    gsub("[^a-z0-9]","",tolower(basename(tempfile("")))),".json")))
  record
}
# "" when the call fits the project budget; otherwise the state that stops it.
# Without a recorded budget only test (MOCK) calls may run.
web_r40_ai_budget_state <- function(settings,scope,reserve,mode) {
  id<-scope$project_id
  if(!is.character(id) || length(id)!=1L || !grepl("^[A-Za-z0-9_-]{1,80}$",id))
    return(if(identical(mode,"LIVE"))"AI_PROJECT_BUDGET_REQUIRED" else "")
  b<-tryCatch(web_r40_ai_budget(settings,id),error=function(e)FALSE)
  if(isFALSE(b))return("AI_PROJECT_BUDGET_INVALID")
  if(is.null(b))return(if(identical(mode,"LIVE"))"AI_PROJECT_BUDGET_REQUIRED" else "")
  s<-web_r40_ai_project_spend(settings,scope$project_id)
  if(s$spent_microusd+s$outstanding_microusd+reserve>b$budget_microusd)"AI_PROJECT_BUDGET_EXCEEDED" else ""
}
# Records a LIVE approval from the app: the author's choice of an offered model and
# processing option, at the configured prices, for this exact check scope (24 h).
web_r40_ai_approve <- function(settings,scope,actor,model,service_tier) {
  web_assert(identical(Sys.getenv("SRMA_R40_ALLOW_PAID"),"1"),
    "Paid AI checks are turned off in this toolkit's settings.","USER_ACTION_REQUIRED")
  offers<-web_r40_ai_offers(settings)
  o<-Filter(function(o)identical(o$model,srma_qc_one(model)),offers$models)
  tier<-srma_qc_one(service_tier)
  web_assert(length(o)==1L && tier %in% c("flex","standard") && is.list(o[[1L]][[tier]]),
    "Choose an offered model and processing option.","USER_ACTION_REQUIRED")
  o<-o[[1L]];r<-o[[tier]]
  dir<-web_r40_ai_dir(settings,scope$fingerprint)
  approval<-file.path(dir,"approval")
  if(dir.exists(approval)) {
    old<-tryCatch(web_r40_ai_read(file.path(approval,"grant.json")),error=function(e)NULL)
    valid<-!dir.exists(file.path(approval,"revoked")) && identical(old$mode,"LIVE") &&
      !is.null(tryCatch(web_r40_ai_validate_grant(old,scope,"LIVE"),error=function(e)NULL))
    if(valid && identical(old$model,o$model) && identical(old$service_tier %||b2% "standard",tier))return(invisible(old))
    # A finished step was made with the earlier model and option; its record stays valid only with them.
    if(any(file.exists(file.path(dir,web_r40_ai_steps(),"result.json"))))
      web_assert(identical(old$model,o$model) && identical(old$service_tier %||b2% "standard",tier),
        "Part of this check already ran; keep the same model and processing option.","USER_ACTION_REQUIRED")
    web_assert(!valid,"This check is already approved with other settings.","USER_ACTION_REQUIRED")
    web_assert(file.rename(approval,paste0(approval,".replaced-",format(Sys.time(),"%Y%m%d%H%M%S"),"-",
      basename(tempfile("")))),"Unable to preserve the R/40 approval record.","SYSTEM_FAILED")
  }
  grant<-list(operator=actor,explicit_paid_approval=TRUE,model=o$model,
    rate_source=paste0(offers$rate_source,"; approved in the app by ",actor," at ",web_now()),
    model_context_tokens=o$context_tokens,expires_at=ceiling(as.numeric(Sys.time())+86400),
    max_input_tokens=o$context_tokens,max_output_tokens=web_r40_ai_output_tokens(o),
    input_microusd_per_million=r$input,cached_input_microusd_per_million=r$cached_input,
    output_microusd_per_million=r$output)
  if(tier=="flex")grant$service_tier<-"flex"
  if(srma_qc_one(o$prompt_cache_retention) %in% c("in_memory","24h"))grant$prompt_cache_retention<-o$prompt_cache_retention
  reserve<-ceiling((as.double(grant$max_input_tokens)*r$input+as.double(grant$max_output_tokens)*r$output)/1e6)
  grant$budget_microusd<-reserve*length(web_r40_ai_steps())
  web_r40_ai_grant(settings,scope,grant,"LIVE")
  invisible(grant)
}

# Returned instead of starting when the next check would bill the provider, so the
# author is told the possible cost and must answer yes first. NULL when nothing is billed.
# Without a valid approval the notice asks for one (model, processing option, budget).
web_r40_ai_cost_notice <- function(settings,scope) {
  if(!identical(Sys.getenv("SRMA_R40_ALLOW_PAID"),"1") || !is.list(scope) ||
     !isTRUE(tryCatch(srma_qc_link_sha(scope$fingerprint),error=function(e)FALSE)))return(NULL)
  dir<-web_r40_ai_dir(settings,scope$fingerprint)
  pending<-Filter(function(step)!file.exists(file.path(dir,step,"result.json")),web_r40_ai_steps())
  if(!length(pending))return(NULL)
  approval<-file.path(dir,"approval","grant.json")
  g<-if(file.exists(approval))tryCatch(web_r40_ai_read(approval),error=function(e)NULL)
  if(identical(g$mode,"MOCK"))return(NULL)  # test transport: nothing is billed
  revoked<-dir.exists(file.path(dir,"approval","revoked"))
  reserve<-if(identical(g$mode,"LIVE") && !revoked)tryCatch(web_r40_ai_validate_grant(g,scope,"LIVE"),error=function(e)NULL)
  budget<-tryCatch(web_r40_ai_budget(settings,scope$project_id),error=function(e)NULL)
  base<-c(list(steps=length(pending),budget_microusd=budget$budget_microusd %||b2% NULL,
    budget_cap_microusd=web_r40_ai_budget_cap()),web_r40_ai_project_spend(settings,scope$project_id))
  if(is.null(reserve)) {
    offers<-web_r40_ai_offers(settings)
    if(!length(offers$models))return(NULL)
    done<-length(pending)<length(web_r40_ai_steps())
    return(c(base,list(approval_required=TRUE,
      offers=lapply(offers$models,function(o)list(model=o$model,label=srma_qc_one(o$label %||b2% o$model),
        flex=is.list(o$flex),max_microusd=length(pending)*ceiling((as.double(o$context_tokens)*
          (if(is.list(o$flex))o$flex else o$standard)$input+as.double(web_r40_ai_output_tokens(o))*(if(is.list(o$flex))o$flex else o$standard)$output)/1e6))),
      # Part of the check already ran: the same model and option must be kept.
      locked=if(done && is.list(g))list(model=g$model,service_tier=g$service_tier %||b2% "standard"))))
  }
  c(base,list(model=g$model,max_microusd=reserve*length(pending),
    service_tier=if(identical(g$service_tier,"flex"))"flex" else "standard"))
}

# TRUE only when the slot holds no result and its error record shows the provider
# answered with a refusal (HTTP 4xx except 408 timeout): nothing was processed.
web_r40_ai_refused <- function(slot) {
  if(file.exists(file.path(slot,"result.json")) || !file.exists(file.path(slot,"error.json")))return(FALSE)
  status<-tryCatch(web_r40_ai_read(file.path(slot,"error.json"))$http_status,error=function(e)NULL)
  web_r40_ai_uint(status,599) && status>=400 && status<500 && status!=408
}

# What the transport or provider reported for a failed call: HTTP status, the
# provider's error code and a short message. Never request content or credentials.
web_r40_ai_failure <- function(e) {
  resp<-e$resp
  status<-if(inherits(resp,"httr2_response"))tryCatch(httr2::resp_status(resp),error=function(x)NULL)
  err<-if(!is.null(status))tryCatch(httr2::resp_body_json(resp,simplifyVector=FALSE)$error,error=function(x)NULL)
  first<-function(x)if(is.character(x) && length(x) && !is.na(x[[1L]]))x[[1L]] else ""
  text<-if(nzchar(first(err$message)))err$message else conditionMessage(e)
  text<-gsub("(sk-[A-Za-z0-9_-]+|Bearer [A-Za-z0-9._-]+)","[redacted]",first(text))
  list(class=class(e)[[1L]],http_status=status,code=first(err$code %||b2% err$type),message=substr(text,1L,300L))
}

web_r40_ai_call <- function(settings,scope,request,policy,transport,mode,check_lease) {
  web_assert(request$step %in% web_r40_ai_steps() && identical(request$policy_sha256,policy$sha256) &&
    all(vapply(request[c("system","user")],function(s)is.character(s) && length(s)==1L && nzchar(s),logical(1))),
    "Invalid R/40 semantic request.","VALIDATION_FAILED")
  dir<-web_r40_ai_dir(settings,scope$fingerprint)
  approval<-web_inside(file.path(dir,"approval","grant.json"),settings$data_root,FALSE)
  if(!file.exists(approval))return(list(state="AI_APPROVAL_REQUIRED"))
  g<-web_r40_ai_read(approval)
  # Live classes are selected only in the Worker. Tests inject their own transport.
  if(!identical(g$mode,mode))return(list(state="AI_APPROVAL_MODE_MISMATCH"))
  system<-paste(policy$text,request$system,sep="\n\n")
  body<-list(model=g$model,system=system,user=request$user,max_output_tokens=g$max_output_tokens)
  # Flex processing: same model at half the standard price, possibly slower. The
  # approval then carries flex rates.
  if(identical(g$service_tier,"flex"))body$service_tier<-"flex"
  # T4: a stable cache key per project and step routes re-checks to the provider's
  # prompt cache (unchanged prefix: policy, instructions, frozen R/38 evidence);
  # optional longer retention comes from the approval. No content is changed.
  body$prompt_cache_key<-paste0("srma-r40-",substr(web_c2_hash(list(scope$project_id,request$step)),1L,32L))
  if(!is.null(g$prompt_cache_retention))body$prompt_cache_retention<-g$prompt_cache_retention
  identity<-web_c2_hash(list(scope=scope,step=request$step,body=body))
  slot<-web_inside(file.path(dir,request$step),settings$data_root,FALSE)
  result_file<-web_inside(file.path(slot,"result.json"),settings$data_root,FALSE)
  if(file.exists(result_file)) {
    response<-web_r40_ai_read(result_file)
    web_assert(identical(response$id,identity) && identical(response$mode,mode),
      "R/40 checkpoint belongs to a different request.","STALE_UPSTREAM_VERSION")
    response$reused<-TRUE
    return(response)
  }
  # A call the provider refused outright (HTTP 4xx other than 408) was never processed
  # or billed; keep its record beside the slot and allow the call again.
  if(dir.exists(slot) && web_r40_ai_refused(slot))
    web_assert(file.rename(slot,paste0(slot,".refused-",format(Sys.time(),"%Y%m%d%H%M%S"),"-",basename(tempfile("")))),
      "Unable to preserve the R/40 journal.","SYSTEM_FAILED")
  if(dir.exists(slot))return(list(state="AI_REQUEST_OUTCOME_UNKNOWN"))
  if(dir.exists(file.path(dirname(approval),"revoked")))return(list(state="AI_APPROVAL_REVOKED"))
  if(mode=="LIVE" && !identical(Sys.getenv("SRMA_R40_ALLOW_PAID"),"1"))return(list(state="AI_LIVE_DISABLED"))
  reserve<-tryCatch(web_r40_ai_validate_grant(g,scope,mode),error=function(e)NULL)
  if(is.null(reserve))return(list(state="AI_APPROVAL_INVALID_OR_EXPIRED"))
  # Same operator credential path as the other AI jobs (engine-root .env).
  if(mode=="LIVE" && !nzchar(Sys.getenv("OPENAI_API_KEY","")))tryCatch(web_provider_ready(settings),error=function(e)FALSE)
  if(mode=="LIVE" && !nzchar(Sys.getenv("OPENAI_API_KEY","")))return(list(state="AI_PROVIDER_CREDENTIAL_REQUIRED"))
  # Use full approved input ceiling for cost reservation, including framing.
  if(nchar(enc2utf8(system),type="bytes")+nchar(enc2utf8(request$user),type="bytes")+1024>g$max_input_tokens)
    return(list(state="AI_INPUT_LIMIT_EXCEEDED"))
  if(mode=="LIVE")web_no_secrets(body,settings$engine_root)
  # Project budget: billed + possibly billed (unknown outcomes) + this call's maximum.
  over<-web_r40_ai_budget_state(settings,scope,reserve,mode)
  if(nzchar(over))return(list(state=over,reserve_microusd=reserve))
  if(!isTRUE(check_lease()))return(list(state="WORKER_LEASE_LOST"))
  if(!dir.create(slot,mode="0700",showWarnings=FALSE))return(list(state="AI_REQUEST_OUTCOME_UNKNOWN"))
  web_r40_ai_write(list(id=identity,scope=scope,step=request$step,model=g$model,
    reserve_microusd=reserve,at=web_now()),file.path(slot,"reservation.json"))
  if(!isTRUE(check_lease()) || dir.exists(file.path(dirname(approval),"revoked")))
    return(list(state="AI_REQUEST_STOPPED_BEFORE_DISPATCH",id=identity))
  failure<-NULL
  outcome<-tryCatch({
    response<-transport(body)
    web_assert(identical(response$model,g$model) && nzchar(srma_qc_one(response$provider_id)),
      "Unverified R/40 provider response.","SYSTEM_FAILED")
    usage<-response$usage
    cost<-web_r40_ai_cost(usage,g)
    # Served at standard instead of flex: record the standard (double) price.
    if(identical(body$service_tier,"flex") && !identical(response$service_tier,"flex"))cost<-2*cost
    status<-if(!identical(response$completed,FALSE) && nzchar(srma_qc_one(response$text)) &&
      nchar(response$text,type="bytes")<=512000L)"COMPLETE" else "AI_RESPONSE_INCOMPLETE"
    list(state=status,id=identity,mode=mode,step=request$step,model=g$model,
      text=if(status=="COMPLETE")response$text,
      provider_id=response$provider_id,usage=usage,cost_microusd=cost,
      service_tier=response$service_tier %||b2% NULL,at=web_now())
  },error=function(e){failure<<-web_r40_ai_failure(e);NULL})
  if(is.null(outcome)) {
    # Still never resent, but keep what was reported so the operator can act.
    tryCatch(web_r40_ai_write(failure,file.path(slot,"error.json")),error=function(e)NULL)
    state<-if(web_r40_ai_refused(slot))"AI_REQUEST_REFUSED" else "AI_REQUEST_OUTCOME_UNKNOWN"
    return(list(state=state,id=identity,reserve_microusd=reserve,dispatched=TRUE,error=failure))
  }
  web_r40_ai_write(outcome,result_file)
  outcome$reused<-FALSE
  outcome$dispatched<-TRUE
  outcome
}

# A timed-out call is journalled as AI_REQUEST_OUTCOME_UNKNOWN and never resent,
# yet may already be billed. A 120-150k-token audit prompt can take minutes on a
# reasoning model, so the default allows 10 minutes (bounded 60-1800 seconds).
# The single Worker only reclaims stale jobs between jobs, so a long call is safe.
web_r40_ai_timeout <- function() {
  x<-suppressWarnings(as.numeric(Sys.getenv("SRMA_R40_AI_TIMEOUT","600")))
  if(!is.finite(x) || x<60 || x>1800)600 else x
}

# The provider request for one step. Content order is unchanged: system, then user.
web_r40_ai_payload <- function(body) {
  payload<-list(model=body$model,max_output_tokens=body$max_output_tokens,store=FALSE,
    service_tier=if(identical(body$service_tier,"flex"))"flex" else "default",
    input=list(list(role="system",content=body$system),list(role="user",content=body$user)))
  if(!is.null(body$prompt_cache_key))payload$prompt_cache_key<-body$prompt_cache_key
  if(!is.null(body$prompt_cache_retention))payload$prompt_cache_retention<-body$prompt_cache_retention
  payload
}
web_r40_ai_openai <- function(body) {
  key<-Sys.getenv("OPENAI_API_KEY","")
  web_assert(nzchar(key),"R/40 provider credential is unavailable.","DEPENDENCY_FAILED")
  payload<-web_r40_ai_payload(body)
  ans<-httr2::request(web_ai_responses_url()) |>
    httr2::req_headers(Authorization=paste("Bearer",key)) |>
    httr2::req_options(followlocation=FALSE) |>
    httr2::req_body_json(payload,auto_unbox=TRUE) |>
    httr2::req_timeout(seconds=web_r40_ai_timeout()) |>
    httr2::req_perform() |>
    httr2::resp_body_json(simplifyVector=FALSE)
  content<-unlist(lapply(Filter(function(o)identical(o$type,"message"),ans$output),function(o)
    lapply(Filter(function(a)identical(a$type,"output_text"),o$content),`[[`,"text")),use.names=FALSE)
  list(model=ans$model,provider_id=ans$id,service_tier=ans$service_tier,
    completed=identical(ans$status,"completed"),text=paste(content,collapse="\n"),usage=list(
    input_tokens=ans$usage$input_tokens,output_tokens=ans$usage$output_tokens,
    cached_input_tokens=ans$usage$input_tokens_details$cached_tokens %||b2% 0L))
}
