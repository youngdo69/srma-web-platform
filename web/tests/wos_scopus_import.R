# Web of Science and Scopus RIS exports go through the canonical import,
# merge and deduplication (R/17) like the other databases (2026-12-24).
# Synthetic records only; no real studies.
engine <- normalizePath(getwd(), winslash = "/")
dir <- tempfile("wos-scopus-import-"); dir.create(file.path(dir, "config"), recursive = TRUE)
file.copy(list.files("web/tests/fixtures/ai_replay/config", full.names = TRUE), file.path(dir, "config"))
cfg <- yaml::read_yaml(file.path(dir, "config/project_config.yml"))
for (db in names(cfg$search$databases)) cfg$search$databases[[db]]$enabled <- FALSE
cfg$search$databases$wos <- list(enabled = TRUE, display_name = "Web of Science Core Collection")
cfg$search$databases$scopus <- list(enabled = TRUE, display_name = "Scopus")
yaml::write_yaml(cfg, file.path(dir, "config/project_config.yml"))
dir.create(file.path(dir, "R/utils"), recursive = TRUE)
file.copy(file.path(engine, "R/utils", c("config_utils.R", "path_utils.R")), file.path(dir, "R/utils"))
old <- setwd(dir)

u <- new.env(); sys.source("R/utils/config_utils.R", envir = u); sys.source("R/utils/path_utils.R", envir = u)
config <- u$load_project_config("config/project_config.yml", validate = TRUE, quiet = TRUE)
paths <- u$build_project_paths(config = config, create_directories = TRUE, validate = TRUE)
stopifnot(dir.exists(dirname(paths$wos_ris)), dir.exists(dirname(paths$scopus_ris)),
  grepl("/wos/wos_records\\.ris$", paths$wos_ris), grepl("/scopus/scopus_records\\.ris$", paths$scopus_ris),
  grepl("search_strategies/wos_search\\.txt$", paths$wos_search))
missing <- tryCatch({u$validate_merge_inputs(config, paths); ""}, error = conditionMessage)
stopifnot(grepl("wos_records.ris", missing, fixed = TRUE), grepl("scopus_records.ris", missing, fixed = TRUE))

ris <- function(title, year, doi = NULL) c("TY  - JOUR", paste0("TI  - ", title), "AU  - Example, A.", paste0("PY  - ", year),
  "JO  - Journal of Synthetic Records", if (!is.null(doi)) paste0("DO  - ", doi), "AB  - SYNTHETIC TEST RECORD.", "ER  - ", "")
writeLines(c(ris("Synthetic record one", 2020, "10.9999/syn.1"), ris("Synthetic record two", 2021, "10.9999/syn.2"),
  ris("Synthetic record three", 2022, "10.9999/syn.3")), paths$wos_ris)
writeLines(c(ris("Synthetic record one", 2020, "10.9999/SYN.1"), ris("Synthetic record two", 2021, "https://doi.org/10.9999/syn.2"),
  ris("Synthetic record four", 2023, "10.9999/syn.4")), paths$scopus_ris)
u$validate_merge_inputs(config, paths)

e <- new.env(parent = globalenv())
invisible(capture.output(sys.source(file.path(engine, "R/17_import_merge_deduplicate.R"), envir = e)))
counts <- readr::read_csv(paths$prisma_counts_csv, show_col_types = FALSE)
get <- function(stage) counts$count[counts$stage == stage]
stopifnot(identical(as.numeric(get("Records identified from Web of Science")), 3),
  identical(as.numeric(get("Records identified from Scopus")), 3),
  identical(as.numeric(get("Total records before deduplication")), 6),
  identical(as.numeric(get("Duplicate records removed")), 2),
  identical(as.numeric(get("Records after deduplication")), 4),
  !any(grepl("PubMed|Embase|CENTRAL", counts$stage)))
# The text report lists exactly the searched databases, like the counts CSV.
report <- readLines(paths$import_merge_deduplication_report)
stopifnot("Web of Science: 3" %in% report, "Scopus: 3" %in% report,
  "Total before deduplication: 6" %in% report, "Records after deduplication: 4" %in% report,
  !any(grepl("^(PubMed|Embase|CENTRAL): ", report)))
dedup <-readr::read_csv(paths$deduplicated_records_csv, show_col_types = FALSE)
stopifnot(nrow(dedup) == 4L, sum(dedup$duplicate_group_size) == 6L,
  identical(sort(dedup$source_databases), sort(c("Web of Science; Scopus", "Web of Science; Scopus", "Web of Science", "Scopus"))))
merged <- readr::read_csv(paths$merged_records_csv, show_col_types = FALSE)
stopifnot(nrow(merged) == 6L, all(grepl("^(WOS|SCOPUS)_[0-9]{6}$", merged$internal_record_id)),
  identical(as.integer(table(merged$database)[c("Web of Science", "Scopus")]), c(3L, 3L)))

# R/12 checks the strategies R/11 writes for both databases.
b <- new.env()
for (x in parse(file.path(engine, "R/11_generate_search_strategies.R"), keep.source = FALSE))
  if (is.call(x) && identical(as.character(x[[1]]), "<-") && is.name(x[[2]]) && as.character(x[[2]]) %in%
      c("remove_empty", "escape_quotes", "quote_term", "is_plain_search_word", "format_topic_free_text",
        "topic_terms_for_concept", "build_topic_block")) eval(x, b)
concepts <- list(list(free_text_terms = c("synthetic concept", "placeholder*")), list(free_text_terms = c("second synthetic concept", "dummy")))
for (db in c("wos", "scopus")) writeLines(paste(vapply(concepts, b$build_topic_block, character(1),
  opener = if (db == "wos") "TS=(" else "TITLE-ABS-KEY("), collapse = "\nAND\n"), paths[[paste0(db, "_search")]])
v <- new.env(parent = globalenv())
invisible(capture.output(sys.source(file.path(engine, "R/12_validate_search_strategies.R"), envir = v)))
checks <- readr::read_csv(file.path(paths$logs_directory, "search_strategy_validation.csv"), show_col_types = FALSE)
stopifnot(identical(sort(unique(checks$database)), c("Scopus", "Web of Science")), all(checks$passed))
setwd(old)
cat("wos_scopus_import: PASS\n")
