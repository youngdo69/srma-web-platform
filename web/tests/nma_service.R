# Network meta-analysis through the real web service: approved study data ->
# network check -> plan -> Human approval -> worker job running R/27N in the
# scientific runtime -> saved result -> Human approval.
#
# Labelled test seam (one function only): web_c1_evidence, which normally
# proves that the study data came through the full screening/extraction/
# risk-of-bias workflow, returns a fixed context for a real imported project
# version recorded as READY. That workflow now needs the AI screening
# provider, so it cannot run offline. Everything after it is real: versions,
# gates, worker, engine subprocess, integrity checks and approvals.
# Synthetic numbers; not clinical data.
source("web/load.R"); source("web/tests/fixture.R")
reject <- function(expr) { e <- tryCatch({ force(expr); NULL }, error = identity); stopifnot(inherits(e, "error")); invisible(e) }
s <- web_settings(data_root = tempfile("nma-service-")); s$timeout <- 300L
con <- web_db(s); web_migrate(con, s); web_local_identity(con); actor <- "local-researcher"

source("web/tests/fixtures/nma_project.R")
fx <- nma_fixture_project(con, s, actor); v <- fx$v; rows <- fx$rows

# ---- 1. Choose the treatments -------------------------------------------------
cat0 <- web_nma_catalog(con, s, actor, v$project_id, v$version_id)
stopifnot(identical(cat0$groups$analysis_group, "response"), nrow(cat0$data$response$rows) == 5L, nrow(cat0$versions) == 0L)
sug <- cat0$data$response$suggestions
stopifnot(identical(sug$intervention_label[1:3], c("Drug A", "Drug B", "Drug A")), all(nzchar(sug$note[4:5])))
# The researcher corrects the second row of the three-arm study (it compares Drug B).
labels <- sug[c("outcome_row_id", "intervention_label", "comparator_label")]; labels$intervention_label[5] <- "Drug B"
dict <- data.frame(arm_label = c("Drug A", "Placebo", "Drug B"), treatment = c("Drug A", "Placebo", "Drug B"), rationale = "")
spec <- list(group = "response", row_ids = as.list(rows$outcome_row_id), labels = web_nma_records(labels),
  dictionary = web_nma_records(dict), reference_treatment = "Placebo", small_values = "BAD", method_tau = "REML",
  method_rationale = "", transitivity = "SIMILAR", transitivity_note = "Same synthetic population, dose range and follow-up",
  exclusions = structure(list(), names = character()), rationale = "Synthetic protocol section 5")

# ---- 2./3. Check the network and the similarity table ------------------------
chk <- web_nma_check(con, s, actor, v$project_id, v$version_id, spec)
stopifnot(!nrow(chk$issues), !length(chk$dictionary_problems), isTRUE(chk$network$connected), chk$network$studies == 4L,
  setequal(chk$network$treatments, c("Drug A", "Drug B", "Placebo")), nrow(chk$network$edges) == 3L,
  sum(chk$network$edges$studies) == 6L, nrow(chk$similarity) == 4L)
# Without a treatment list the check only reports data problems and the reported names.
stopifnot(setequal(web_nma_check(con, s, actor, v$project_id, v$version_id, spec[setdiff(names(spec), "dictionary")])$names,
  c("Drug A", "Drug B", "Placebo")))
# Unedited suggestions name the same arm twice in STUDY_4: a plain problem, nothing saved.
raw <- spec; raw$labels <- web_nma_records(sug[c("outcome_row_id", "intervention_label", "comparator_label")])
stopifnot(nrow(web_nma_check(con, s, actor, v$project_id, v$version_id, raw)$issues) > 0L)
cat("PASS: network check (3 treatments, 3 comparisons, 4 studies, connected) and similarity table\n")

# ---- Plan refusals ------------------------------------------------------------
bad <- spec; bad$dictionary <- web_nma_records(transform(dict, treatment = c("Drug A", "Placebo", "Drug A"), rationale = c("Same drug", "", "Same drug")))
e <- reject(web_nma_plan(con, s, actor, v$project_id, v$version_id, bad)); stopifnot(grepl("STUDY_3", conditionMessage(e)))
bad <- spec; bad$dictionary <- web_nma_records(transform(dict, treatment = c("Drug A", "Control", "Drug B")))
reject(web_nma_plan(con, s, actor, v$project_id, v$version_id, bad))            # renamed without a reason
bad <- spec; bad$method_tau <- "DL"; reject(web_nma_plan(con, s, actor, v$project_id, v$version_id, bad))
bad <- spec; bad$reference_treatment <- "Drug C"; reject(web_nma_plan(con, s, actor, v$project_id, v$version_id, bad))
bad <- spec; bad$transitivity <- ""; reject(web_nma_plan(con, s, actor, v$project_id, v$version_id, bad))
bad <- spec; bad$extra <- "x"; reject(web_nma_plan(con, s, actor, v$project_id, v$version_id, bad))
bad <- spec; bad$row_ids <- as.list(rows$outcome_row_id[c(1, 4)]); bad$labels <- web_nma_records(labels[c(1, 4), ])
reject(web_nma_plan(con, s, actor, v$project_id, v$version_id, bad))            # unselected rows need a reason
bad$exclusions <- list(R2 = "Synthetic", R3 = "Synthetic", R5 = "Synthetic")    # leaves Drug A vs Placebo only
stopifnot(grepl("not in the data: Drug B", conditionMessage(reject(web_nma_plan(con, s, actor, v$project_id, v$version_id, bad)))))
bad$dictionary <- web_nma_records(dict[1:2, ])
stopifnot(grepl("at least three", conditionMessage(reject(web_nma_plan(con, s, actor, v$project_id, v$version_id, bad)))))
cat("PASS: plan refuses collapsed arms, unexplained renames/methods, unknown reference, missing judgment, extra fields, two-treatment networks\n")

# ---- Plan, approval, run ------------------------------------------------------
plan <- web_nma_plan(con, s, actor, v$project_id, v$version_id, spec)
pv <- web_nma_view(con, s, actor, plan$project_id, plan$version_id)
stopifnot(pv$stage == "PLAN", pv$plan$outcome_type == "BINARY", pv$plan$effect_measure == "OR", isTRUE(pv$current),
  identical(unlist(pv$plan$treatments), c("Drug A", "Drug B", "Placebo")), pv$plan$outcome == "Synthetic response")
vl <- web_view(con, actor, plan$project_id)$versions
stopifnot(grepl("Network analysis plan", vl$label[vl$id == plan$version_id]))
# A network version is not a new evidence revision: the study data stay current.
web_c1_current(con, v$project_id, v$version_id)
reject(web_submit(con, s, actor, plan$project_id, plan$version_id, "run_network_meta_analysis"))
gate <- web_query(con, "SELECT id FROM gates WHERE version_id=?v AND gate_type='nma_plan'", v = plan$version_id)$id
reject(web_decide_gate(con, actor, plan$project_id, gate, "APPROVED", " "))
web_decide_gate(con, actor, plan$project_id, gate, "APPROVED", "Checked treatments, network and similarity")
cat("PASS: plan saved and labelled; it needs a reasoned approval before running\n")

j <- web_submit(con, s, actor, plan$project_id, plan$version_id, "run_network_meta_analysis")
web_worker_once(con, s); job <- web_query(con, "SELECT * FROM jobs WHERE id=?j", j = j)
if (job$state != "COMPLETE") { print(web_parse(job$result_json)); stop("NMA job failed") }
res <- web_nma_accept(con, s, actor, plan$project_id, plan$version_id, j)
stopifnot(identical(res$version_id, web_nma_accept(con, s, actor, plan$project_id, plan$version_id, j)$version_id))
x <- web_nma_view(con, s, actor, res$project_id, res$version_id)
est <- x$result$tables$estimates_vs_reference
stopifnot(x$stage == "RESULT", x$result$status == "PASS", x$result$consistency$status == "PASS",
  length(est) == 2L, setequal(vapply(est, `[[`, "", "treatment"), c("Drug A", "Drug B")),
  length(x$result$tables$treatments_and_ranking) == 3L, x$result$counts$studies_used == 4L,
  all(c("nma_network_graph.png", "nma_forest_vs_reference.png", "nma_outputs.xlsx", "result.json") %in% x$artifacts$logical_name))
cat("PASS: worker ran R/27N; outputs checked and saved as a result version\n")

reject(web_nma_approve(con, s, actor, res$project_id, res$version_id, FALSE, "x"))
reject(web_nma_approve(con, s, actor, plan$project_id, plan$version_id, TRUE, "Plan is not a result"))
why <- "Checked estimates, consistency and warnings"
cert <- list(list(treatment = "Drug A", rating = "Moderate", reason = "Imprecision: wide interval"),
  list(treatment = "Drug B", rating = "High", reason = ""))
reject(web_nma_approve(con, s, actor, res$project_id, res$version_id, TRUE, why))                          # certainty required
reject(web_nma_approve(con, s, actor, res$project_id, res$version_id, TRUE, why, cert[1]))                 # every comparison
bad <- cert; bad[[1]]$reason <- " "; reject(web_nma_approve(con, s, actor, res$project_id, res$version_id, TRUE, why, bad))  # reason below High
bad <- cert; bad[[2]]$rating <- "Very high"; reject(web_nma_approve(con, s, actor, res$project_id, res$version_id, TRUE, why, bad))
bad <- cert; bad[[2]]$treatment <- "Placebo"; reject(web_nma_approve(con, s, actor, res$project_id, res$version_id, TRUE, why, bad))
# A report needs approved results.
reject(web_submit(con, s, actor, res$project_id, res$version_id, "build_nma_report"))
ok <- web_nma_approve(con, s, actor, res$project_id, res$version_id, TRUE, why, rev(cert))
av <- web_nma_view(con, s, actor, ok$project_id, ok$version_id)
stopifnot(av$stage == "APPROVED", is.null(av$report),
  identical(vapply(av$result_review$certainty, `[[`, "", "treatment"), c("Drug A", "Drug B")),
  identical(av$result_review$certainty[[1]]$rating, "Moderate"))
cat("PASS: results approval records a reasoned certainty rating for every comparison\n")

rj <- web_submit(con, s, actor, ok$project_id, ok$version_id, "build_nma_report")
web_worker_once(con, s); job <- web_query(con, "SELECT * FROM jobs WHERE id=?j", j = rj)
if (job$state != "COMPLETE") { print(web_parse(job$result_json)); stop("NMA report job failed") }
av <- web_nma_view(con, s, actor, ok$project_id, ok$version_id)
stopifnot(identical(av$report$job_id, rj),
  setequal(av$report$artifacts$logical_name, c("nma_report.docx", "nma_supplement.xlsx", "nma_report_text.md", "nma_report_checks.json")))
f <- tempfile(fileext = ".json")
web_download(con, s, actor, ok$project_id, av$report$artifacts$id[av$report$artifacts$logical_name == "nma_report_checks.json"], f)
k <- jsonlite::read_json(f, simplifyVector = TRUE)
md <- tempfile(fileext = ".md")
web_download(con, s, actor, ok$project_id, av$report$artifacts$id[av$report$artifacts$logical_name == "nma_report_text.md"], md)
txt <- paste(readLines(md, encoding = "UTF-8"), collapse = "\n")
stopifnot(k$numbers$status == "PASS", k$numbers$numbers_checked > 10L, !any(k$qc_section6$status == "FAIL"),
  grepl("moderate for Drug A versus Placebo", txt, fixed = TRUE), grepl("high for Drug B versus Placebo", txt, fixed = TRUE))
reject(web_submit(con, s, actor, plan$project_id, plan$version_id, "build_nma_report"))   # not from a plan
cat("PASS: worker built the report from approved results; every number checked; quality checks recorded\n")
reject(web_exec(con, "UPDATE nma_versions SET stage='PLAN' WHERE version_id=?v", v = ok$version_id))
reject(web_exec(con, "DELETE FROM nma_versions WHERE version_id=?v", v = ok$version_id))
stopifnot(nrow(web_nma_catalog(con, s, actor, v$project_id, v$version_id)$versions) == 3L)
vl <- web_view(con, actor, plan$project_id)$versions
stopifnot(grepl("Approved network results", vl$label[vl$id == ok$version_id]))
DBI::dbDisconnect(con)
cat("PASS: NMA service lineage (plan -> approved run -> result -> approved, immutable)\n")
