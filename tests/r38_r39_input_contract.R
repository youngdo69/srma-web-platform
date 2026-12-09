# Isolated producer/consumer fixtures. R/39 is invoked only in preflight mode.
local({
  engine <- normalizePath(getwd(), winslash = "/")
  scratch <- tempfile("r38-r39-p1r-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  r38 <- file.path(engine, "R/38_prepare_manuscript_evidence_package.R")
  r39 <- file.path(engine, "R/39_generate_manuscript_draft_with_verified_literature.R")
  production <- "results/manuscript/production"
  hash <- function(path) digest::digest(file = path, algo = "sha256")
  run <- function(file, root, args = character()) {
    old <- setwd(root)
    on.exit(setwd(old))
    output <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), shQuote(c("--vanilla", file, args)),
      stdout = TRUE, stderr = TRUE, timeout = 90L))
    list(ok = is.null(attr(output, "status")), log = paste(output, collapse = "\n"))
  }
  expect <- function(result, ok, text = "") {
    if (identical(result$ok, ok) && grepl(text, result$log, fixed = TRUE)) return(invisible(TRUE))
    stop(result$log, call. = FALSE)
  }
  state <- function(root) yaml::read_yaml(file.path(root, production, "manuscript_production_state.yml"))$manuscript_production
  make <- function(name, mode, omit = NULL, quantified = mode != "Narrative") {
    root <- file.path(scratch, name)
    put <- function(relative, lines) {
      path <- file.path(root, relative)
      dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
      writeLines(lines, path, useBytes = TRUE)
      path
    }
    project <- c("project:", "  id: contract-fixture", "  title: Synthetic methods fixture")
    config <- put("config/project_config.yml", c(project,
      if (mode != "Legacy") c("protocol:", paste0("  synthesis_method: ", mode), "  certainty:",
        "    applicable: false", "    rationale: The approved review scope does not require certainty ratings.")))
    sources <- list()
    approve <- function(id, path, version = "E40") {
      if (identical(id, omit)) return(invisible(NULL))
      sources[[id]] <<- list(path = substring(gsub("\\\\", "/", path), nchar(gsub("\\\\", "/", root)) + 2L),
        source_version = version, sha256 = hash(path), approval_id = paste0("approved-", id), approval_state = "APPROVED")
    }
    approve("protocol", config, "P18")
    approve("selection", put("data/processed/full_text/included_studies.csv", c("study_id,screening_id,pmid", "S1,R1,12345678")))
    approve("search", put("results/search/approved_strategy.txt", "Approved search strategy fixture"))
    approve("prisma_registry", put("results/prisma/prisma_source_registry.csv", c("source,status", "fixture,PASS")))
    approve("prisma_audit", put("results/prisma/prisma_flow_audit.csv", c("field,count", "included,1")))
    approve("prisma_exclusions", put("results/prisma/prisma_full_text_exclusion_reasons.csv", c("reason,count", "Scope,0")))
    approve("prisma_figure", put("results/prisma/prisma_2020_flow_diagram.pdf", "%PDF-1.4 fixture"))
    approve("rob", put("results/risk_of_bias/risk_of_bias_final.csv", c("screening_id,domain_id,judgement,rob_tool", "R1,Overall,Low,RoB 2")))
    row <- list(result_id = "result-a", study_id = "S1", analysis_group = "gNarrative", original_outcome = "Fixture outcome",
      reported_timepoint = "12 months", analysis_timepoint = "12 months")
    review <- list(decision = "CONFIRMED", source_location = "Table 2", source_evidence = "Source-reported observation",
      pdf_sha256 = strrep("a",64L), source_digest = "fixture-execution", verified_by = "independent-reviewer")
    record <- c(row,review)
    narr <- file.path(root, "data/processed/narrative/narrative_results.csv")
    dir.create(dirname(narr), recursive = TRUE)
    readr::write_csv(as.data.frame(record, stringsAsFactors = FALSE), narr)
    approve("narrative_results", narr)
    ev <- list(final_study_selection = list(status = "HUMAN_CONFIRMED", study_ids = list("S1")),
      human_outcome_harmonization = list(status = "HUMAN_CONFIRMED"),
      synthesis_plan = list(status = "HUMAN_CONFIRMED", decisions = c(list(list(analysis_group = "gNarrative", mode = "NARRATIVE")),
        if (mode == "Mixed") list(list(analysis_group = "gPool", mode = "QUANTITATIVE_CANDIDATE")))),
      synthesis_execution = list(status = "AUTO_PREPARED", source_digest = "fixture-execution", rows = list(row)),
      narrative_numeric_reviews = list(c(record, list(reported_result = "Study-reported count: 3 of 20"))))
    ep <- put("config/generated/web_evidence.json", as.character(jsonlite::toJSON(ev, auto_unbox = TRUE)))
    approve("evidence", ep)
    if (quantified) {
      summary <- c("analysis_group,status,studies,effect_measure,pooled_effect,lower_ci,upper_ci,i2,tau2",
        "gPool,PASS,3,RR,0.8,0.5,1.3,20,0.01")
      freeze <- function(relative, lines) approve(relative, put(relative, lines))
      freeze("results/meta_analysis/meta_analysis_execution_summary.csv", summary)
      freeze("results/meta_analysis/tables/meta_analysis_summary.csv", summary)
      freeze("results/meta_analysis/tables/study_level_effects.csv", c("study_id,effect", "S1,0.9"))
      freeze("results/meta_analysis/tables/meta_analysis_outputs.xlsx", "Opaque workbook fixture")
      freeze("results/manuscript/tables/manuscript_tables_author_editable.xlsx", "Opaque workbook fixture")
      freeze("results/meta_analysis_diagnostics/meta_analysis_diagnostics_summary.csv", c("group,status", "gPool,PASS"))
      q <- paste0("results/meta_analysis/gPool/", c("meta_analysis_summary.csv", "study_effects_used.csv", "forest_plot.pdf", "model_output.txt"))
      q_contents <- list(summary, c("study_id,effect", "S1,0.9"), "%PDF-1.4 fixture", "Fixed scientific results used only as test inputs")
      for (i in seq_along(q)) approve(paste0("gPool/", basename(q[[i]])), put(q[[i]], q_contents[[i]]), "A47")
    }
    if (mode != "Legacy") yaml::write_yaml(list(schema = "SRMA_R38_INPUT_BINDING_V1", project_id = "contract-fixture",
      protocol_version = "P18", evidence_version = "E40", analyses = if (mode == "Mixed") list(gPool = "A47"), sources = sources),
      file.path(root,"config/generated/r38_input_binding.yml"))
    root
  }
  narrative <- make("narrative", "Narrative")
  expect(run(r38, narrative), TRUE)
  n <- state(narrative)
  results <- readLines(file.path(narrative, production,"results_factual_blocks.md"), encoding = "UTF-8")
  stopifnot(n$status == "FINAL_EVIDENCE_READY", n$input_contract$pooled_statistics$status == "NOT_APPLICABLE",
    n$input_contract$risk_of_bias$status == "REQUIRED", any(grepl("3 of 20", results, fixed = TRUE)),
    !any(grepl("## Quantitative synthesis", results, fixed = TRUE)))
  expect(run(r39,narrative,"--preflight"), TRUE, "R/39 INPUT_PREFLIGHT_PASS")
  stopifnot(!dir.exists(file.path(narrative,production,"drafting")))
  expect(run(r38,narrative), FALSE, "fresh production directory")
  cat("T1/T6 narrative freeze and native R/39 preflight PASS\n")

  for (field in c("protocol", "rob", "narrative_results"))
    expect(run(r38,make(paste0("missing-",field),"Narrative",field)),FALSE,paste("not verified:",field))
  cat("T2 missing Protocol, RoB or study results fail closed PASS\n")

  pairwise <- make("pairwise-present","Legacy")
  expect(run(r38,pairwise),TRUE)
  stopifnot(state(pairwise)$status == "FINAL_EVIDENCE_READY")
  legacy <- make("pairwise-missing","Legacy",quantified=FALSE)
  expect(run(r38,legacy),TRUE)
  stopifnot(state(legacy)$status == "NOT_READY", "meta_execution_summary" %in% state(legacy)$draft_required_missing)
  expect(run(r39,legacy,"--preflight"),FALSE,"NOT_READY")
  cat("T3 legacy pairwise keeps its quantitative requirements PASS\n")

  mixed <- make("mixed","Mixed")
  expect(run(r38,mixed),TRUE)
  m <- state(mixed)
  lines <- readLines(file.path(mixed,production,"results_factual_blocks.md"),encoding="UTF-8")
  stopifnot(m$status == "FINAL_EVIDENCE_READY", m$input_contract$synthesis_mode == "MIXED",
    any(grepl("3 of 20",lines,fixed=TRUE)),any(grepl("## Quantitative synthesis",lines,fixed=TRUE)))
  expect(run(r38,make("mixed-missing","Mixed","gPool/meta_analysis_summary.csv")),FALSE,"gPool/meta_analysis_summary.csv")
  expect(run(r38,make("mixed-narrative-missing","Mixed","narrative_results")),FALSE,"narrative_results")
  cat("T4 mixed requires both strata PASS\n")

  # A real artifact hash by itself does not make another archive the bound dossier.
  copy <- file.path(narrative, production,"results_factual_blocks.md")
  file.copy(file.path(mixed,production,"results_factual_blocks.md"),copy,overwrite=TRUE)
  expect(run(r39,narrative,"--preflight"),FALSE,"frozen file hashes")
  cat("T5 changed frozen archive rejected by native consumer PASS\n")
})
