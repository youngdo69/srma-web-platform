# Manuscript drafting model and reasoning effort (PM decision 2026-12-20).
# Checks the defaults, operator overrides, the request body and the record of
# what the provider used, without calling the provider.
if (dir.exists("web/.library")) .libPaths(c(normalizePath("web/.library"), .libPaths()))
source("web/load.R")
local({
  old <- Sys.getenv(c("SRMA_MANUSCRIPT_MODEL", "SRMA_MANUSCRIPT_REASONING_EFFORT"), unset = NA)
  on.exit(for (k in names(old)) if (is.na(old[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, as.list(old[k])))
  Sys.unsetenv(c("SRMA_MANUSCRIPT_MODEL", "SRMA_MANUSCRIPT_REASONING_EFFORT"))
  stopifnot(identical(web_c2_ai_config(), list(model = "gpt-6.3-astra", effort = "xhigh")))
  Sys.setenv(SRMA_MANUSCRIPT_MODEL = "gpt-6.3-astra-healthcare", SRMA_MANUSCRIPT_REASONING_EFFORT = "HIGH")
  stopifnot(identical(web_c2_ai_config(), list(model = "gpt-6.3-astra-healthcare", effort = "high")))
  Sys.setenv(SRMA_MANUSCRIPT_REASONING_EFFORT = "extreme")
  stopifnot(inherits(tryCatch(web_c2_ai_config(), error = identity), "error"))
  Sys.setenv(SRMA_MANUSCRIPT_MODEL = "gpt/../x", SRMA_MANUSCRIPT_REASONING_EFFORT = "high")
  stopifnot(inherits(tryCatch(web_c2_ai_config(), error = identity), "error"))
})
ai <- list(model = "gpt-6.3-astra", effort = "xhigh")
p <- web_c2_ai_payload(ai, "system text", "user text", 11500L)
stopifnot(identical(p$model, "gpt-6.3-astra"), identical(p$reasoning, list(effort = "xhigh")),
  identical(p$max_output_tokens, 11500L + 64000L), identical(p$input[[2]]$content[[1]]$text, "user text"),
  web_c2_ai_payload(list(model = "m", effort = "high"), "s", "u", 1000L)$max_output_tokens == 33000L)
json <- list(model = "gpt-6.3-astra-2026-11-30", status = "completed",
  usage = list(input_tokens = 9000, output_tokens = 21000, output_tokens_details = list(reasoning_tokens = 18000)))
r <- web_c2_ai_call_record("introduction", ai, json)
stopifnot(identical(r$model, "gpt-6.3-astra-2026-11-30"), identical(r$reasoning_effort, "xhigh"),
  identical(r$input_tokens, 9000L), identical(r$reasoning_tokens, 18000L))

# A drafted section keeps its AI record in the checkpoint; a cached section
# reports the same record again, so the manuscript always says what wrote it.
e <- new.env(); e$model_name <- ai$model; e$reasoning_effort <- ai$effort
e$ai_log <- new.env(); e$ai_log$calls <- list()
e$call_openai <- function(system_prompt, user_prompt, raw_name, max_output_tokens) {
  e$ai_log$calls[[length(e$ai_log$calls) + 1L]] <- web_c2_ai_call_record(raw_name, ai, json)
  "Depression is common [PMID:12345]."
}
cache <- tempfile("ms-ai-"); dir.create(cache)
engine <- normalizePath(".")
web_c2_8e_cached_section(cache, "introduction", "prompt", "context", e, engine, 1000L)
saved <- jsonlite::read_json(file.path(cache, "introduction.json"), simplifyVector = FALSE)
stopifnot(identical(saved$ai$model, "gpt-6.3-astra-2026-11-30"))
e$call_openai <- function(...) stop("a cached section must not call the provider")
web_c2_8e_cached_section(cache, "introduction", "prompt", "context", e, engine, 1000L)
s <- web_c2_ai_summary(e)
stopifnot(length(s$calls) == 2L, isTRUE(s$calls[[2]]$cached), identical(s$requested_model, "gpt-6.3-astra"),
  identical(unlist(s$models_used), "gpt-6.3-astra-2026-11-30"), s$reasoning_tokens == 36000L)
cat("manuscript_ai_model: PASS\n")
