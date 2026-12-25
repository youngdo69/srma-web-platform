# Web of Science Core Collection and Scopus are guided manual databases
# (2026-12-24): R/11 writes free-text topic strategies, R/12 checks their
# syntax, the TASK018 registry lists them, and the Web shows them for upload.
load_defs <- function(file, names) {
  env <- new.env()
  for (e in parse(file, keep.source = FALSE))
    if (is.call(e) && identical(as.character(e[[1]]), "<-") && is.name(e[[2]]) &&
        as.character(e[[2]]) %in% names) eval(e, env)
  stopifnot(all(names %in% ls(env)))
  env
}

# 1. R/11 builds one free-text block per concept in each database's syntax.
s <- load_defs("R/11_generate_search_strategies.R", c("remove_empty", "escape_quotes", "quote_term",
  "is_plain_search_word", "format_topic_free_text", "topic_terms_for_concept", "build_topic_block"))
concept <- list(free_text_terms = c("aneurysm sac", "regression", "Regression", "F/BEVAR", "endoleak*"),
  pubmed_mesh = "Aortic Aneurysm, Abdominal/surgery")
stopifnot(identical(s$build_topic_block(concept, "TS=("),
  'TS=(\n  "aneurysm sac"\n  OR regression\n  OR "F/BEVAR"\n  OR endoleak*\n)'),
  identical(s$build_topic_block(concept, "TITLE-ABS-KEY("),
  'TITLE-ABS-KEY(\n  "aneurysm sac"\n  OR regression\n  OR "F/BEVAR"\n  OR endoleak*\n)'))
# A concept with only controlled vocabulary keeps its heading words, not the qualifier.
mesh_only <- list(free_text_terms = character(), pubmed_mesh = c("Endovascular Procedures/methods", "Stents"))
stopifnot(identical(s$build_topic_block(mesh_only, "TS=("),
  'TS=(\n  "Endovascular Procedures"\n  OR Stents\n)'),
  identical(s$build_topic_block(list(), "TS=("), ""))
cat("R/11 topic blocks for Web of Science and Scopus PASS\n")

# 2. R/12 accepts each syntax only in its own database.
v <- load_defs("R/12_validate_search_strategies.R", c("has_regex", "foreign_syntax_checks", "validate_wos", "validate_scopus"))
passes <- function(checks) all(vapply(checks, function(x) isTRUE(x$passed), logical(1)))
wos <-paste(s$build_topic_block(concept, "TS=("), s$build_topic_block(mesh_only, "TS=("), sep = "\nAND\n")
scopus <- paste(s$build_topic_block(concept, "TITLE-ABS-KEY("), s$build_topic_block(mesh_only, "TITLE-ABS-KEY("), sep = "\nAND\n")
stopifnot(passes(v$validate_wos(wos)), passes(v$validate_scopus(scopus)),
  !passes(v$validate_wos(scopus)), !passes(v$validate_scopus(wos)),
  !passes(v$validate_wos(paste(wos, "AND aneurysm[Title/Abstract]"))),
  !passes(v$validate_scopus(paste(scopus, "AND 'aneurysm':ti,ab,kw"))),
  !passes(v$validate_wos(paste(wos, "AND NOT TS=(animal*)"))))
cat("R/12 Web of Science and Scopus syntax checks PASS\n")

# 3. The canonical registry and configuration parsing know both databases.
g <- new.env(); sys.source("R/TASK018_database_input_gate_hardening.R", envir = g)
reg <- g$task018_builtin_registry()
for (db in c("wos", "scopus")) stopifnot(identical(reg[[db]]$retrieval_mode, "guided_manual"),
  identical(reg[[db]]$canonical_input_path_keys, paste0(db, "_ris")),
  identical(reg[[db]]$canonical_search_path_keys, paste0(db, "_search")),
  identical(reg[[db]]$manual_refinement_mode, "none"), length(reg[[db]]$search_instructions) > 0L)
stopifnot(identical(g$task018_norm_db("Web of Science Core Collection"), "wos"), identical(g$task018_norm_db("Scopus"), "scopus"))
cu <- new.env(); sys.source("R/utils/config_utils.R", envir = cu)
stopifnot(identical(cu$get_enabled_databases(list(search = list(databases = list("PubMed/MEDLINE",
  "Web of Science Core Collection", "Scopus"))), validate = FALSE), c("pubmed", "wos", "scopus")))
schema <- local({e <- new.env(); sys.source("R/utils/initialization_prompt_utils.R", envir = e)
  e$build_initialization_json_schema()$properties$project_config$properties$search$properties$databases})
stopifnot(all(c("wos", "scopus") %in% unlist(schema$required)), all(c("wos", "scopus") %in% names(schema$properties)))
stopifnot(any(grepl("Web of Science Core Collection", readLines("prompts/project_initialization_prompt.md"), fixed = TRUE)))
cat("Registry, aliases, legacy configuration and AI plan schema PASS\n")

# 4. The Web lists both for strategy download and RIS upload; a 3-database
#    project is unchanged.
if (dir.exists("web/.library")) .libPaths(c(normalizePath("web/.library"), .libPaths()))
source("web/load.R"); source("web/tests/fixture.R")
settings <- web_settings(data_root = tempfile("wos-scopus-")); con <- web_db(settings); web_migrate(con, settings); web_local_identity(con)
f <- web_fixture(tempfile("source-")); cfg <- yaml::read_yaml(file.path(f, "config/project_config.yml"))
cfg$search$databases <- list(pubmed = list(enabled = FALSE, display_name = "PubMed/MEDLINE"),
  wos = list(enabled = TRUE, display_name = "Web of Science Core Collection"), scopus = list(enabled = TRUE, display_name = "Scopus"))
yaml::write_yaml(cfg, file.path(f, "config/project_config.yml"))
writeLines(wos, file.path(f, "search_strategies/wos_search.txt")); writeLines(scopus, file.path(f, "search_strategies/scopus_search.txt"))
v1 <- web_import_project(con, settings, "local-researcher", "local-workspace", f)
info <- web_database_info(con, settings, "local-researcher", v1$project_id, v1$version_id)
stopifnot(identical(vapply(info, `[[`, character(1), "database"), c("wos", "scopus")),
  identical(vapply(info, `[[`, character(1), "label"), c("Web of Science", "Scopus")),
  all(vapply(info, function(x) x$mode == "guided_manual" && x$format == "RIS", logical(1))),
  grepl("^TS=\\(", info[[1]]$strategy), grepl("^TITLE-ABS-KEY\\(", info[[2]]$strategy))
upload_root <- tempfile("session-upload-"); dir.create(upload_root)
path <- file.path(upload_root, "wos.ris"); writeLines(c("TY  - JOUR", "TI  - Synthetic parser test, no real study", "ER  - "), path)
v2 <- web_upload_database(con, settings, "local-researcher", v1$project_id, v1$version_id, "wos",
  data.frame(name = "wos.ris", size = file.info(path)$size, datapath = path), upload_root)
x <- web_version_root(con, settings, "local-researcher", v2$project_id, v2$version_id)
stopifnot(any(grepl("/wos/wos_records\\.ris$", names(x$manifest))))
info2 <- web_database_info(con, settings, "local-researcher", v2$project_id, v2$version_id)
stopifnot(identical(vapply(info2, `[[`, logical(1), "input_present"), c(TRUE, FALSE)))
path2 <- file.path(upload_root, "scopus.ris"); writeLines(c("TY  - JOUR", "TI  - Second synthetic parser test, no real study", "ER  - "), path2)
v3 <- web_upload_database(con, settings, "local-researcher", v2$project_id, v2$version_id, "scopus",
  data.frame(name = "scopus.ris", size = file.info(path2)$size, datapath = path2), upload_root)
x3 <- web_version_root(con, settings, "local-researcher", v3$project_id, v3$version_id)
isolated <- tempfile("preflight-"); dir.create(isolated)
for (p in names(x3$manifest)) {t <- file.path(isolated, p); dir.create(dirname(t), recursive = TRUE, showWarnings = FALSE); file.copy(file.path(x3$root, p), t)}
r <- web_engine_call(settings, list(action = "validate_database_inputs", project_dir = isolated, project_id = v3$project_id,
  job_id = "wos-scopus-preflight", engine_version = "frozen-baseline"))
if (!identical(r$status, "COMPLETE")) print(r)
stopifnot(identical(r$status, "COMPLETE"))
cat("Canonical database preflight completes with both exports PASS\n")
old <- web_fixture(tempfile("three-")); oc <- yaml::read_yaml(file.path(old, "config/project_config.yml"))
oc$search$databases <- list(embase = TRUE, central = TRUE); yaml::write_yaml(oc, file.path(old, "config/project_config.yml"))
for (db in c("embase", "central")) file.copy(file.path(old, "search_strategies/pubmed_search.txt"), file.path(old, "search_strategies", paste0(db, "_search.txt")))
vo <- web_import_project(con, settings, "local-researcher", "local-workspace", old)
stopifnot(identical(vapply(web_database_info(con, settings, "local-researcher", vo$project_id, vo$version_id), `[[`, character(1), "database"), c("embase", "central")))
DBI::dbDisconnect(con)
cat("Web strategy display, RIS upload target and unchanged 3-database projects PASS\n")

# 5. Setup screens and the setup check accept both databases.
stopifnot(any(grepl('"Web of Science" = "wos", "Scopus" = "scopus"', readLines("web/ui/app.R"), fixed = TRUE)),
  any(grepl('"central", "wos", "scopus"))', readLines("web/R/wizard.R"), fixed = TRUE)),
  any(grepl('wos = "Web of Science Core Collection", scopus = "Scopus"', readLines("web/adapter/wizard.R"), fixed = TRUE)))
stopifnot(identical(srma_database_labels(list(wos = list(enabled = TRUE, display_name = "Web of Science Core Collection"),
  scopus = list(enabled = FALSE, display_name = ""), central = TRUE)), c("Web of Science Core Collection", "scopus", "central")))
cat("wos_scopus_search: PASS\n")
