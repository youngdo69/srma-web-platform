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
# R/40 finds that approval: its gate sits on the RESULT version (the parent).
stopifnot(isTRUE(web_r40_network_gate_approved(con, res$project_id, av$result_review$gate_id, ok$version_id)),
  !isTRUE(web_r40_network_gate_approved(con, res$project_id, "no-such-gate", ok$version_id)))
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
cat("PASS: NMA service lineage (plan -> approved run -> result -> approved, immutable)\n")

# ---- 7. The approved network in the main manuscript (plan §18, Phase 7.2) ------
mc <- web_nma_manuscript_catalog(con, s, actor, v$project_id, v$version_id)
stopifnot(nrow(mc) == 1L, identical(mc$version_id, ok$version_id), isTRUE(mc$ready), identical(mc$report_job_id, rj))
mroot <- tempfile("ms-plan-"); dir.create(mroot)
reject(web_nma_manuscript_freeze(con, s, actor, v$project_id, v$version_id, "not-a-network", mroot))
nets <- web_nma_manuscript_freeze(con, s, actor, v$project_id, v$version_id, ok$version_id, mroot)
stopifnot(identical(names(nets), ok$version_id), length(nets[[1]]$files) == 14L, identical(nets[[1]]$plan$reference_treatment, "Placebo"))
mx <- list(spec = list(title = "Drugs for response"), source = list(route = "QUANTITATIVE", networks = nets, analyses = list()))
mout <- tempfile("ms-out-"); dir.create(mout)
base <- list(tables = list(list(title = "Table 1. Study characteristics", data = data.frame(a = 1))),
  figures = list(list(title = "Figure 1. PRISMA 2020 flow diagram", path = "")))
assets <- web_nma_manuscript_assets(base, mx, mroot, mout, s$engine_root)
tt <- vapply(assets$tables, `[[`, "", "title"); ft <- vapply(assets$figures, `[[`, "", "title")
stopifnot(length(tt) == 6L, startsWith(tt[2], "Table 2. Treatments in the network"), startsWith(tt[3], "Table 3. Network estimates against Placebo"),
  startsWith(tt[6], "Table 6. Treatment ranking"), length(ft) == 4L, startsWith(ft[2], "Figure 2. Network of treatments"),
  startsWith(ft[4], "Figure 4. Study data and estimates for each directly compared pair"),
  all(file.exists(vapply(assets$figures[2:4], `[[`, "", "path"))), grepl("Below the diagonal", assets$tables[[4]]$note), file.exists(file.path(mout, "network_supplement.xlsx")),
  "Evidence" %in% names(assets$tables[[3]]$data))
parts <- web_nma_manuscript_parts(mroot, mx, s$engine_root, assets)
stopifnot(startsWith(parts$methods, "### Network meta-analysis\n"), startsWith(parts$results, "### Network meta-analysis results\n"),
  grepl("listed in Table 2", parts$methods, fixed = TRUE), grepl("(Table 3, Figure 3)", parts$results, fixed = TRUE), grepl("are shown in Figure 4", parts$results, fixed = TRUE),
  !grepl("Table 1[^0-9]", paste(parts$methods, parts$results)), !grepl("(^|\\n)## ", paste(parts$methods, parts$results)),
  length(parts$numbers) > 10L, !isTRUE(parts$pairwise),
  grepl("compared with Placebo: Drug A OR", parts$abstract$results, fixed = TRUE),
  grepl("rankings were uncertain", parts$abstract$conclusion, fixed = TRUE))
# A time point already in the outcome name is not repeated.
stopifnot(identical(web_nma_manuscript_what(list(outcome = "Response at 6 to 8 weeks", timepoint = "6 to 8 weeks")), "Response at 6 to 8 weeks"),
  identical(web_nma_manuscript_what(list(outcome = "Response", timepoint = "8 weeks")), "Response (8 weeks)"))
# Every number of the manuscript text is one of the report's traced numbers.
body <- paste(parts$methods, parts$results); tok <- regmatches(body, gregexpr("[0-9]+([.][0-9]+)?", body))[[1]]
tok <- tok[!tok %in% as.character(2:6)]                                   # renumbered Table/Figure labels
stopifnot(all(vapply(tok, function(z) any(grepl(z, parts$numbers, fixed = TRUE)) || grepl(z, paste(unlist(nets[[1]]$plan), collapse = " "), fixed = TRUE) ||
  grepl(z, paste(unlist(nets[[1]]$result), collapse = " "), fixed = TRUE), logical(1))))
# The manuscript title and the AI number check know the network.
stopifnot(grepl("and network meta-analysis$", web_c2_9b_title(mx)))
# A title that already names its network meta-analysis gets no second subtitle.
stopifnot(identical(web_c2_9b_title(list(spec = list(title = "Drugs for response: a network meta-analysis of trials"), source = mx$source)),
  "Drugs for response: a systematic review and network meta-analysis of trials"))
# The review team's certainty reason is reported with its rating (none when blank).
stopifnot(grepl("moderate for Drug A versus Placebo (reason: Imprecision: wide interval)", parts$results, fixed = TRUE),
  grepl("high for Drug B versus Placebo (", parts$results, fixed = TRUE), !grepl("Drug B versus Placebo (reason", parts$results, fixed = TRUE))
# All network tables are named as network tables in the Results sentence.
stopifnot(grepl("network meta-analysis in Tables 2 to 6", web_c2_table_sentence(tt), fixed = TRUE))
# PRISMA item 18 for a network-only manuscript: approved overall RoB per study, cited, no numbers.
rx <- list(source = list(evidence = list(tables = list(
  Overall_Review = list(list(screening_id = "S1", author_final_overall_judgement = "Low"), list(screening_id = "S2", author_final_overall_judgement = "High"),
    list(screening_id = "S3", author_final_overall_judgement = "")),
  AI_study_characteristics = list(list(screening_id = "S1", authors = "Smith J; Lee K", pmid = "123"), list(screening_id = "S2", authors = "Jones AB", pmid = "456")))),
  networks = nets, analyses = list(), route = "QUANTITATIVE"))
rb <- web_c2_9b_network_rob(rx)
stopifnot(startsWith(rb, "### Risk of bias in included studies\n"), grepl("was low for Smith et al. [[PMID:123]]; high for Jones et al. [[PMID:456]].", rb, fixed = TRUE),
  !grepl("[0-9]", gsub("\\[\\[PMID:[0-9]+\\]\\]", "", rb)), identical(web_c2_9b_results(rx), rb),
  identical(web_c2_9b_network_rob(list(source = list(evidence = list(tables = list())))), ""))
mx$nma_numbers <- parts$numbers
src <- web_c2_9f_approved_numeric_sources(mx, web_c2_defs(s$engine_root, 40))
stopifnot(length(src) >= length(unique(parts$numbers)) - 2L)
# A network-only manuscript has no analysis version: its watermark is 0, not
# NA (a stored NA read back empty and broke the staleness query on submit).
w <- web_c2_watermark(con, v$project_id)
stopifnot(is.integer(w), length(w) == 1L, !is.na(w), identical(web_c2_watermark_of(list()), 0L),
  identical(web_c2_watermark_of(list(analysis_watermark = list())), 0L), identical(web_c2_watermark_of(list(analysis_watermark = 7)), 7L))
if (!nrow(web_query(con, "SELECT version_id FROM analysis_versions WHERE project_id=?p", p = v$project_id))) stopifnot(identical(w, 0L))
# ---- 8. Network facts for the R/40 evidence package (Phase 7.3) -------------
nf <- web_nma_dossier_facts(mroot, mx, s$engine_root)
stopifnot(is.data.frame(nf$facts), all(c("network", "geometry", "transitivity", "estimate", "league", "ranking", "heterogeneity",
  "consistency", "evidence") %in% nf$facts$kind), nrow(nf$facts[nf$facts$kind == "estimate", ]) == nrow(assets$tables[[3]]$data),
  any(grepl("^- Drug A versus Placebo: OR ", nf$lines)), any(grepl("Transitivity judgement \\(Human decision\\)", nf$lines)),
  any(grepl("not a probability of being best", nf$lines, fixed = TRUE)), any(grepl("lower values are (better|worse)[.]", nf$lines)), startsWith(nf$lines[[1]], "## Network meta-analysis"))
# The probe: the pinned R/40 turns every numeric line of the Results blocks into
# facts with this pattern; every number of the network text and abstract must be one.
r40_values <- function(lines) { z <- gsub("\u2212", "-", lines, fixed = TRUE)
  as.numeric(unlist(regmatches(z, gregexpr("(?<![A-Za-z0-9.])[-+]?(?:[0-9]+(?:\\.[0-9]+)?|\\.[0-9]+)(?:[eE][-+]?[0-9]+)?", z, perl = TRUE)))) }
known <- r40_values(nf$lines)
said <- r40_values(c(gsub("(Supplementary )?(Table|Figure) S?[0-9]+", "", c(parts$methods, parts$results)),
  parts$abstract$results, parts$abstract$conclusion))
missing <- setdiff(said, known)
if (length(missing)) print(missing)
stopifnot(length(said) > 10L, !length(missing))
# Groups analysed only by a network leave the pairwise R/38 synthesis plan.
ev <- list(synthesis_plan = list(decisions = list(list(analysis_group = nets[[1]]$plan$group, mode = "QUANTITATIVE_CANDIDATE"),
  list(analysis_group = "OTHER", mode = "QUANTITATIVE_CANDIDATE"))))
stopifnot(identical(web_dossier_network_groups(mx, ev), nets[[1]]$plan$group),
  !length(web_dossier_network_groups(list(source = list(networks = nets, analyses = list(a = list(plan = list(group = nets[[1]]$plan$group))))), ev)),
  !length(web_dossier_network_groups(list(source = list(analyses = list())), ev)))
# Appended after the R/38 Results blocks, with the hashes recorded.
rf <- tempfile(fileext = ".md"); writeLines(c("# Results factual blocks", "- k = 4"), rf); r0 <- web_sha(rf)
ap <- web_dossier_append_network(mroot, mx, s$engine_root, rf); rt <- readLines(rf, encoding = "UTF-8")
stopifnot(identical(ap$r38_results_sha256, r0), identical(rt[1:2], c("# Results factual blocks", "- k = 4")),
  "## Network meta-analysis — approved network facts" %in% rt, identical(unlist(ap$versions), names(nets)),
  identical(unlist(ap$groups), nets[[1]]$plan$group), grepl("^[a-f0-9]{64}$", ap$facts_sha256))
cat("PASS: network facts for the R/40 evidence package cover every number of the network text\n")
# A frozen file that changes afterwards is refused.
f1 <- file.path(mroot, nets[[1]]$files[["nma_estimates_vs_reference.csv"]]$path); cat("x\n", file = f1, append = TRUE)
reject(web_nma_manuscript_read(mroot, nets[[1]]))
cat("PASS: the approved network enters the manuscript: frozen files, renumbered tables and figures, traced text, abstract, title and number check\n")
DBI::dbDisconnect(con)
