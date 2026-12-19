# T3 (2026-12): in-app approval of paid R/40 checks and a server-enforced project
# budget. Mock transport only; no provider is contacted.
source("web/load.R")
source("web/qc/runtime.R",encoding="UTF-8")

local({
  root<-tempfile("r40-budget-");dir.create(root)
  on.exit({unlink(root,recursive=TRUE);Sys.unsetenv(c("SRMA_R40_ALLOW_PAID","SRMA_R40_MAX_PROJECT_BUDGET_USD"))},add=TRUE)
  Sys.unsetenv("SRMA_R40_ALLOW_PAID")
  settings<-list(data_root=root,engine_root=web_root)
  policy<-srma_qc_policy_load(web_root)
  scope_for<-function(tag,project="proj-a")list(fingerprint=web_c2_hash(list(tag)),project_id=project,
    manuscript_version_id="review",engine_sha256=web_r40_script_sha(web_root),inputs_sha256=web_c2_hash(list(tag)),
    policy_sha256=policy$sha256)
  grant<-list(operator="op",model="mock-2026-01-01",expires_at=ceiling(as.numeric(Sys.time())+3600),
    budget_microusd=1000000L,max_input_tokens=500000L,max_output_tokens=12000L,
    input_microusd_per_million=100000L,cached_input_microusd_per_million=50000L,output_microusd_per_million=200000L)
  reserve<-ceiling((500000*100000+12000*200000)/1e6)   # 52400 micro-USD per step
  req<-function(i=1L)list(step=web_r40_ai_steps()[i],system="Check",user="Input",policy_sha256=policy$sha256)
  calls<-0L
  mock<-function(body){calls<<-calls+1L;list(text="{}",model=body$model,provider_id="mock",
    usage=list(input_tokens=100L,cached_input_tokens=20L,output_tokens=10L))}
  call<-function(s,i=1L,tr=mock,mode="MOCK")web_r40_ai_call(settings,s,req(i),policy,tr,mode,function()TRUE)
  invalid<-function(expr)inherits(tryCatch(force(expr),error=identity),"srma_web_error")

  # --- Offers come from the operator configuration only.
  offers<-web_r40_ai_offers(settings)
  stopifnot(length(offers$models)>=1L,nzchar(offers$rate_source),
    all(vapply(offers$models,function(o)grepl("-[0-9]{4}-[0-9]{2}-[0-9]{2}$",o$model),logical(1))))
  stopifnot(identical(web_r40_ai_offers(list(engine_root=tempfile()))$models,list()))

  # --- Budget record: bounded by the operator cap, append-only, latest wins.
  stopifnot(is.null(web_r40_ai_budget(settings,"proj-a")))
  stopifnot(invalid(web_r40_ai_budget_set(settings,"proj-a",0,"op")),
    invalid(web_r40_ai_budget_set(settings,"proj-a",50000001,"op")),
    invalid(web_r40_ai_budget_set(settings,"../x",1000,"op")))
  Sys.setenv(SRMA_R40_MAX_PROJECT_BUDGET_USD="5")
  stopifnot(invalid(web_r40_ai_budget_set(settings,"proj-a",6e6,"op")))
  Sys.unsetenv("SRMA_R40_MAX_PROJECT_BUDGET_USD")
  web_r40_ai_budget_set(settings,"proj-a",1e6,"op");Sys.sleep(.01)
  web_r40_ai_budget_set(settings,"proj-a",reserve+5,"op")
  stopifnot(web_r40_ai_budget(settings,"proj-a")$budget_microusd==reserve+5,
    length(list.files(web_r40_ai_budget_dir(settings,"proj-a")))==2L)

  # --- A call above the remaining project budget is refused before dispatch.
  s1<-scope_for("one");web_r40_ai_grant(settings,s1,grant,"MOCK")
  first<-call(s1)
  stopifnot(first$state=="COMPLETE",first$cost_microusd==11,calls==1L)
  second<-call(s1,2L)                                  # 11 spent + 52400 reserved > 52405
  stopifnot(second$state=="AI_PROJECT_BUDGET_EXCEEDED",calls==1L,
    !dir.exists(file.path(web_r40_ai_dir(settings,s1$fingerprint),web_r40_ai_steps()[2L])))
  spend<-web_r40_ai_project_spend(settings,"proj-a")
  stopifnot(spend$spent_microusd==11,spend$outstanding_microusd==0,spend$checks==1L)
  web_r40_ai_budget_set(settings,"proj-a",1e6,"op")
  stopifnot(call(s1,2L)$state=="COMPLETE",calls==2L)    # raised budget: the same step runs

  # --- An unknown outcome may be billed: its reserved maximum counts against the budget.
  s2<-scope_for("lost");web_r40_ai_grant(settings,s2,grant,"MOCK")
  lost<-call(s2,tr=function(body){calls<<-calls+1L;stop("Connection lost")})
  stopifnot(lost$state=="AI_REQUEST_OUTCOME_UNKNOWN",calls==3L)
  spend<-web_r40_ai_project_spend(settings,"proj-a")
  stopifnot(spend$outstanding_microusd==reserve,spend$spent_microusd==22)
  web_r40_ai_budget_set(settings,"proj-a",22+reserve+reserve-1,"op")
  s3<-scope_for("next");web_r40_ai_grant(settings,s3,grant,"MOCK")
  stopifnot(call(s3)$state=="AI_PROJECT_BUDGET_EXCEEDED",calls==3L)
  # Other projects' spending does not count.
  s4<-scope_for("other","proj-b");web_r40_ai_grant(settings,s4,grant,"MOCK")
  stopifnot(call(s4)$state=="COMPLETE",calls==4L)
  # A corrupted budget record stops the call (fail closed).
  bad<-tail(sort(list.files(web_r40_ai_budget_dir(settings,"proj-a"),full.names=TRUE)),1L)
  writeLines('{"value":{"project_id":"proj-a","budget_microusd":1e9},"sha256":"0"}',bad)
  stopifnot(call(s3)$state=="AI_PROJECT_BUDGET_INVALID",calls==4L)

  # --- Live calls need a recorded project budget.
  live<-scope_for("live","proj-c")
  web_r40_ai_grant(settings,live,c(grant,list(rate_source="fixture",model_context_tokens=500000L)),"LIVE")
  Sys.setenv(SRMA_R40_ALLOW_PAID="1")
  key<-Sys.getenv("OPENAI_API_KEY",unset=NA);Sys.setenv(OPENAI_API_KEY="fixture-not-a-key")
  stopifnot(call(live,mode="LIVE")$state=="AI_PROJECT_BUDGET_REQUIRED",calls==4L)
  if(is.na(key))Sys.unsetenv("OPENAI_API_KEY") else Sys.setenv(OPENAI_API_KEY=key)

  # --- Cost notice: approval request when nothing is approved; nothing for test approvals.
  fresh<-scope_for("fresh","proj-d")
  n<-web_r40_ai_cost_notice(settings,fresh)
  stopifnot(isTRUE(n$approval_required),n$steps==2L,length(n$offers)>=1L,is.null(n$budget_microusd),
    n$budget_cap_microusd==5e7,n$spent_microusd==0,all(vapply(n$offers,function(o)o$max_microusd>0,logical(1))))
  stopifnot(is.null(web_r40_ai_cost_notice(settings,s3)))          # MOCK approval: not billed

  # --- In-app approval: offered model and option only, configured prices, 24 hours.
  o<-offers$models[[1L]]
  Sys.unsetenv("SRMA_R40_ALLOW_PAID")
  stopifnot(invalid(web_r40_ai_approve(settings,fresh,"author",o$model,"flex")))
  Sys.setenv(SRMA_R40_ALLOW_PAID="1")
  stopifnot(invalid(web_r40_ai_approve(settings,fresh,"author","unknown-2026-01-01","flex")),
    invalid(web_r40_ai_approve(settings,fresh,"author",o$model,"priority")))
  g<-web_r40_ai_approve(settings,fresh,"author",o$model,"flex")
  stored<-web_r40_ai_read(file.path(web_r40_ai_dir(settings,fresh$fingerprint),"approval","grant.json"))
  per_step<-web_r40_ai_validate_grant(stored,fresh,"LIVE")
  stopifnot(identical(stored$service_tier,"flex"),stored$input_microusd_per_million==o$flex$input,
    stored$output_microusd_per_million==o$flex$output,stored$operator=="author",
    stored$budget_microusd==2*per_step,stored$expires_at<=as.numeric(Sys.time())+86401,
    grepl("approved in the app by author",stored$rate_source,fixed=TRUE))
  n<-web_r40_ai_cost_notice(settings,fresh)
  stopifnot(!isTRUE(n$approval_required),identical(n$service_tier,"flex"),n$max_microusd==2*per_step)
  stopifnot(identical(web_r40_ai_approve(settings,fresh,"author",o$model,"flex")$operator,"author"))  # reused
  stopifnot(invalid(web_r40_ai_approve(settings,fresh,"author",o$model,"standard")))             # already approved
  web_r40_ai_revoke(settings,fresh,"author")
  web_r40_ai_approve(settings,fresh,"author",o$model,"standard")                                 # replaces revoked
  dir<-web_r40_ai_dir(settings,fresh$fingerprint)
  stopifnot(length(list.files(dirname(file.path(dir,"approval")),"^approval[.]replaced-"))==1L,
    is.null(web_r40_ai_read(file.path(dir,"approval","grant.json"))$service_tier))
  # Part of the check already ran: a replacement must keep the same model and option.
  dir.create(file.path(dir,web_r40_ai_steps()[1L]),mode="0700")
  web_r40_ai_write(list(cost_microusd=1),file.path(dir,web_r40_ai_steps()[1L],"result.json"))
  web_r40_ai_revoke(settings,fresh,"author")
  stopifnot(invalid(web_r40_ai_approve(settings,fresh,"author",o$model,"flex")))
  n<-web_r40_ai_cost_notice(settings,fresh)
  stopifnot(isTRUE(n$approval_required),n$steps==1L,identical(n$locked$model,o$model),
    identical(n$locked$service_tier,"standard"))
  web_r40_ai_approve(settings,fresh,"author",o$model,"standard")
  if(!is.null(o$prompt_cache_retention))
    stopifnot(identical(web_r40_ai_read(file.path(dir,"approval","grant.json"))$prompt_cache_retention,o$prompt_cache_retention))

  # --- T4: re-checks of the same project step share a cache key; content order unchanged.
  seen<-list();capture<-function(body){seen[[length(seen)+1L]]<<-body;mock(body)}
  web_r40_ai_budget_set(settings,"proj-e",1e6,"op")
  ca<-scope_for("cache-a","proj-e");cb<-scope_for("cache-b","proj-e");cc<-scope_for("cache-c","proj-f")
  for(s in list(ca,cb,cc))web_r40_ai_grant(settings,s,c(grant,list(prompt_cache_retention="24h")),"MOCK")
  call(ca,tr=capture);call(cb,tr=capture);call(ca,2L,tr=capture);call(cc,tr=capture)
  stopifnot(length(seen)==4L,grepl("^srma-r40-[a-f0-9]{32}$",seen[[1L]]$prompt_cache_key),
    identical(seen[[1L]]$prompt_cache_key,seen[[2L]]$prompt_cache_key),       # revised manuscript, same step
    !identical(seen[[1L]]$prompt_cache_key,seen[[3L]]$prompt_cache_key),      # other step
    !identical(seen[[1L]]$prompt_cache_key,seen[[4L]]$prompt_cache_key),      # other project
    identical(seen[[1L]]$prompt_cache_retention,"24h"))
  p<-web_r40_ai_payload(seen[[1L]])
  stopifnot(identical(p$prompt_cache_key,seen[[1L]]$prompt_cache_key),identical(p$prompt_cache_retention,"24h"),
    identical(vapply(p$input,function(m)m$role,character(1)),c("system","user")),
    identical(p$input[[1L]]$content,seen[[1L]]$system),identical(p$input[[2L]]$content,seen[[1L]]$user),
    identical(p$store,FALSE),identical(p$service_tier,"default"))
  stopifnot(is.null(web_r40_ai_payload(list(model="m",system="s",user="u"))$prompt_cache_retention))
  stopifnot(invalid(web_r40_ai_grant(settings,scope_for("bad-retention"),c(grant,list(prompt_cache_retention="forever")),"MOCK")))
  # --- T6: an unanswered question is remembered per author, project and version.
  f1<-web_r40_cost_pending_file(settings,"author","proj-a","v1")
  stopifnot(startsWith(normalizePath(dirname(f1),winslash="/",mustWork=FALSE),normalizePath(root,winslash="/")),
    !identical(f1,web_r40_cost_pending_file(settings,"other","proj-a","v1")),
    !identical(f1,web_r40_cost_pending_file(settings,"author","proj-a","v2")),
    identical(f1,web_r40_cost_pending_file(settings,"author","proj-a","v1")))
  dir.create(dirname(f1),recursive=TRUE,showWarnings=FALSE);writeLines("open",f1)
  authorized<-NULL
  real<-web_authorize
  assign("web_authorize",function(con,actor,project_id){authorized<<-c(actor,project_id);TRUE},envir=globalenv())
  web_r40_cost_cancel(NULL,settings,"author","proj-a","v1")
  assign("web_authorize",real,envir=globalenv())
  stopifnot(!file.exists(f1),identical(authorized,c("author","proj-a")))
  cat("r40_ai_budget: PASS\n")
})
