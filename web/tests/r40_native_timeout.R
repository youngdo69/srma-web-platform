# One canonical R/40 invocation gets an operator-configurable limit (default
# 300 s) capped by the job limit; the former fixed 60 s cut off valid re-runs
# after an AI step (2026-12-14).
source("web/load.R")
source("web/qc/runtime.R",encoding="UTF-8")

local({
  prev<-Sys.getenv("SRMA_R40_NATIVE_TIMEOUT",unset=NA_character_)
  on.exit(if(is.na(prev))Sys.unsetenv("SRMA_R40_NATIVE_TIMEOUT") else Sys.setenv(SRMA_R40_NATIVE_TIMEOUT=prev),add=TRUE)
  Sys.unsetenv("SRMA_R40_NATIVE_TIMEOUT")
  stopifnot(web_r40_native_timeout(list(timeout=900L))==300)
  stopifnot(web_r40_native_timeout(list(timeout=120L))==120)
  Sys.setenv(SRMA_R40_NATIVE_TIMEOUT="600")
  stopifnot(web_r40_native_timeout(list(timeout=900L))==600)
  Sys.setenv(SRMA_R40_NATIVE_TIMEOUT="5000")
  stopifnot(web_r40_native_timeout(list(timeout=900L))==900)
  for(bad in c("abc","10","-1")) {
    Sys.setenv(SRMA_R40_NATIVE_TIMEOUT=bad)
    stopifnot(web_r40_native_timeout(list(timeout=900L))==300)
  }
  # Both canonical invocation sites use the shared limit; no fixed 60 s remains.
  for(f in c("web/R/qc_r40_execute.R","web/R/qc_r40_full.R")) {
    src<-readLines(file.path(web_root,f),warn=FALSE)
    stopifnot(!any(grepl("min(60,",src,fixed=TRUE)),any(grepl("web_r40_native_timeout(scientific)",src,fixed=TRUE)))
  }
})
# One step's output allowance comes from the operator's model file, bounded by
# the shared ceiling, and the grant validator accepts what it produced.
local({
  stopifnot(web_r40_ai_output_tokens(list(max_output_tokens=20000))==20000L,
    web_r40_ai_output_tokens(list(max_output_tokens=99999))==web_r40_ai_output_ceiling(),
    web_r40_ai_output_tokens(list())==12000L,web_r40_ai_output_tokens(list(max_output_tokens="x"))==12000L)
  models<-jsonlite::read_json(file.path(web_root,"web/config/r40_ai_models.json"),simplifyVector=FALSE)$models
  for(o in models)stopifnot(web_r40_ai_output_tokens(o)>12000L,web_r40_ai_output_tokens(o)<=web_r40_ai_output_ceiling())
  scope<-list(fingerprint=strrep("a",64))
  g<-list(operator="op",model="mock-2026-01-01",mode="MOCK",scope=scope,expires_at=ceiling(as.numeric(Sys.time())+3600),
    budget_microusd=1e7,max_input_tokens=500000L,max_output_tokens=32000L,input_microusd_per_million=100000L,
    cached_input_microusd_per_million=50000L,output_microusd_per_million=200000L)
  stopifnot(is.numeric(web_r40_ai_validate_grant(g,scope,"MOCK")))
  g$max_output_tokens<-32001L
  stopifnot(inherits(tryCatch(web_r40_ai_validate_grant(g,scope,"MOCK"),error=identity),"error"))
})
cat("r40_native_timeout: PASS\n")
