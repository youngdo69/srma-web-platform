# Screening & Evidence step guide: where a version stands and the one thing to
# do now, for each workflow situation. Synthetic view tables only.
source("web/load.R")
source("web/ui/evidence.R")
source("web/ui/study_notes.R")
`%||b2%` <- function(x, y) if (is.null(x) || !length(x) || is.na(x[1])) y else x
versions <- function(...) {
  r <- list(...)
  data.frame(id = vapply(r, `[[`, "", "id"), version = vapply(r, function(x) as.integer(x$version), 1L),
    evidence_stage = vapply(r, function(x) x$stage %||b2% "", ""),
    evidence_parent = vapply(r, function(x) x$parent %||b2% "", ""), stringsAsFactors = FALSE)
}
jobs <- function(...) {
  r <- list(...)
  if (!length(r)) return(data.frame(id = character(), version_id = character(), operation = character(), state = character(), created_at = character()))
  data.frame(id = paste0("j", seq_along(r)), version_id = vapply(r, `[[`, "", "v"), operation = vapply(r, `[[`, "", "op"),
    state = vapply(r, `[[`, "", "state"), created_at = sprintf("2026-12-27T10:%02d:00Z", seq_along(r)), stringsAsFactors = FALSE)
}
gates <- function(...) {
  r <- list(...)
  if (!length(r)) return(data.frame(version_id = character(), status = character(), gate_type = character()))
  data.frame(version_id = vapply(r, `[[`, "", "v"), status = "PENDING", gate_type = vapply(r, `[[`, "", "type"), stringsAsFactors = FALSE)
}
labels <- c(prepare_screening = "Combine records and remove duplicates (no AI cost)",
  recommend_screening = "AI title/abstract screening (AI cost)", recommend_study_design = "Classify included studies by design (AI)",
  finalize_screening = "Finalize title/abstract screening")
now <- function(view, v, saved = character()) web_b2_ui_now(view, v, saved, labels)

# Input version: the database check must pass first, then Start, then the started version is opened.
v <- versions(list(id = "in", version = 9))
x <- now(list(versions = v, jobs = jobs(), gates = gates()), "in")
stopifnot(x$step == 1L, x$kind == "blocked")
x <- now(list(versions = v, jobs = jobs(list(v = "in", op = "validate_database_inputs", state = "COMPLETE")), gates = gates()), "in")
stopifnot(x$step == 1L, x$kind == "start")
v2 <- versions(list(id = "in", version = 9), list(id = "ev", version = 10, stage = "INPUT", parent = "in"))
x <- now(list(versions = v2, jobs = jobs(list(v = "in", op = "validate_database_inputs", state = "COMPLETE")), gates = gates()), "in")
stopifnot(x$kind == "open", x$target == "ev", grepl("version 10", x$text))

# Started version: approve the screening start, then combine and remove duplicates.
x <- now(list(versions = v2, jobs = jobs(), gates = gates(list(v = "ev", type = "b2_protocol"))), "ev")
stopifnot(x$step == 2L, x$kind == "approve", x$parts[["label"]] == "Approve screening start")
x <- now(list(versions = v2, jobs = jobs(), gates = gates()), "ev")
stopifnot(x$kind == "run", x$operation == "prepare_screening", x$parts[["label"]] == "Combine records and remove duplicates (no AI cost)")
x <- now(list(versions = v2, jobs = jobs(list(v = "ev", op = "prepare_screening", state = "RUNNING")), gates = gates()), "ev")
stopifnot(x$kind == "running")
x <- now(list(versions = v2, jobs = jobs(list(v = "ev", op = "prepare_screening", state = "COMPLETE")), gates = gates()), "ev")
stopifnot(x$kind == "save")
x <- now(list(versions = v2, jobs = jobs(list(v = "ev", op = "prepare_screening", state = "FAILED")), gates = gates()), "ev")
stopifnot(x$kind == "retry")

# Screening version: AI screening next (marked as AI cost); a finalize step asks for human decisions first.
v3 <- versions(list(id = "sc", version = 11, stage = "SCREENING", parent = "ev"))
x <- now(list(versions = v3, jobs = jobs(), gates = gates()), "sc")
stopifnot(x$step == 3L, x$operation == "recommend_screening", grepl("AI cost", x$text))
x <- now(list(versions = v3, jobs = jobs(), gates = gates()), "sc", saved = c("recommend_screening", "recommend_study_design"))
stopifnot(x$operation == "finalize_screening", grepl("^Record the human decisions below", x$text))

# Approved package.
v4 <- versions(list(id = "rd", version = 20, stage = "READY", parent = "x"))
stopifnot(now(list(versions = v4, jobs = jobs(), gates = gates()), "rd")$kind == "done")

# The guide lists the stages in order, marks the finished ones and names the one to do now.
html <- as.character(web_b2_ui_guide(now(list(versions = v3, jobs = jobs(), gates = gates()), "sc")))
stopifnot(grepl("✓ Combine records and remove duplicates", html, fixed = TRUE),
  grepl("srma-ev-step-now\">Title/abstract screening", html, fixed = TRUE),
  grepl("AI title/abstract screening (AI cost)", html, fixed = TRUE))
cat("PASS: Screening & Evidence step guide names the one step to do now in workflow order\n")

# The page: Start is offered on the checked input version; the screening
# version opens by itself (no Load click) with the guide at the top and the
# same next step at the end; Start opens the new version.
st <- new.env(); st$started <- FALSE; st$loaded <- character()
view_of <- function() list(
  versions = data.frame(id = c("ev", "in"), version = c(10L, 9L), label = c("Version 10", "Version 9"),
    evidence_stage = c(if (st$started) "INPUT" else "", ""), evidence_parent = c(if (st$started) "in" else "", ""), stringsAsFactors = FALSE)[if (st$started) 1:2 else 2, ],
  jobs = data.frame(id = "pre", version_id = "in", operation = "validate_database_inputs", state = "COMPLETE",
    created_at = "2026-12-27T10:05:25Z", message = "", progress = 100L, stringsAsFactors = FALSE),
  gates = data.frame(id = "g1", version_id = "ev", status = "PENDING", gate_type = "b2_protocol", stringsAsFactors = FALSE))
fake <- function(action, args = list()) switch(action,
  view = view_of(),
  evidence_view = { st$loaded <- c(st$loaded, args$version_id); list(stage = "INPUT", tables = list(), history = list()) },
  evidence_start = { st$started <- TRUE; list(project_id = "p", version_id = "ev") },
  NULL)
shiny::testServer(function(input, output, session) {
  notice <- shiny::reactiveVal(""); refresh <- shiny::reactiveVal(0L)
  safe <- function(expr) tryCatch(expr, error = function(e) { notice(conditionMessage(e)); NULL })
  web_b2_server(input, output, session, fake, safe, notice, refresh); output$notice <- shiny::renderText(notice())
}, {
  session$setInputs(project = "p", version = "in"); session$flushReact(); session$elapse(2100); session$flushReact()
  stopifnot(grepl("Click Start screening from the checked database files.", output$evidence_guide$html, fixed = TRUE),
    grepl("evidence_start", output$evidence_start_ui$html, fixed = TRUE), grepl("btn-primary", output$evidence_start_ui$html, fixed = TRUE),
    !length(st$loaded))
  session$setInputs(evidence_start = 1); session$flushReact()
  stopifnot(grepl("Screening started in a new version", output$notice, fixed = TRUE))
  session$setInputs(version = "ev"); session$flushReact(); session$elapse(2100); session$flushReact()
  stopifnot("ev" %in% st$loaded, grepl("Approve screening start", output$evidence_guide$html, fixed = TRUE),
    grepl("\u2713 Start from the checked database files", output$evidence_guide$html, fixed = TRUE),
    grepl("Approve screening start", output$evidence_next_step$html, fixed = TRUE),
    is.null(output$evidence_start_ui) || !grepl("evidence_start\"", output$evidence_start_ui$html, fixed = TRUE),
    !grepl("Human Excel", output$notice, fixed = TRUE))
  # Back on the input version, Start is not offered again: the started version is opened instead.
  session$setInputs(version = "in"); session$flushReact(); session$elapse(2100); session$flushReact()
  stopifnot(grepl("evidence_open_child", output$evidence_start_ui$html, fixed = TRUE), !grepl("id=\"evidence_start\"", output$evidence_start_ui$html, fixed = TRUE))
})
cat("PASS: the page offers Start once, opens the screening version by itself and ends with the same next step\n")

# Search and deduplication counts: read from the version root and shown as a
# table, database rows by name and the records to screen emphasised.
root <- tempfile("dedup-counts-"); dir.create(file.path(root, "data/processed/search"), recursive = TRUE)
stopifnot(is.null(web_b2_search_dedup_counts(root)), is.null(web_b2_dedup_summary_rows(NULL)))
write.csv(data.frame(stage = c("Records identified from PubMed", "Records identified from Scopus",
  "Total records before deduplication", "Duplicate records removed", "Records after deduplication"),
  count = c(3151L, 3796L, 6947L, 2000L, 4947L)), file.path(root, "data/processed/search/search_and_deduplication_counts.csv"), row.names = FALSE)
counts <- web_b2_search_dedup_counts(root)
d <- web_b2_dedup_summary_rows(counts)
stopifnot(identical(d$step, c("PubMed", "Scopus", "Total found in all databases", "Duplicates removed", "Records to screen (title/abstract)")),
  identical(d$records, c("3,151", "3,796", "6,947", "2,000", "4,947")), identical(d$emphasis, c(FALSE, FALSE, FALSE, FALSE, TRUE)))
# After a JSON round trip (as the packet reaches the page) the rows are the same.
stopifnot(identical(web_b2_dedup_summary_rows(jsonlite::fromJSON(jsonlite::toJSON(counts), simplifyVector = FALSE)), d))
writeLines("stage,count\nRecords after deduplication,not a number", file.path(root, "data/processed/search/search_and_deduplication_counts.csv"))
stopifnot(is.null(web_b2_search_dedup_counts(root)))
cat("PASS: search and deduplication counts are shown as a table on the screening version\n")

# After AI screening is saved, the human decisions come before the approval,
# and the paid study-design step is never named as the next step.
pend <- gates(list(v = "sc", type = "b2_screening"))
nowh <- function(g, human, j = jobs()) web_b2_ui_now(list(versions = v3, jobs = j, gates = g), "sc", "recommend_screening", labels, human_screening_pending = human)
x <- nowh(pend, TRUE)
stopifnot(x$kind == "human", x$step == 3L, grepl("Human Reviewer 2", x$text), !grepl("approval box", x$text))
stopifnot(nowh(pend, FALSE)$kind == "approve", identical(nowh(gates(), FALSE)$operation, "finalize_screening"))
stopifnot(nowh(pend, TRUE, jobs(list(v = "sc", op = "recommend_study_design", state = "RUNNING")))$kind == "running")

# Full-text review: PDFs, then decisions, then one approval, then finalize.
v5 <- versions(list(id = "ft", version = 16, stage = "FULLTEXT", parent = "sc"))
rep1 <- function(id, ...) utils::modifyList(list(.row_id = id, screening_id = id, retrieval_status = "Missing", author_final_decision = "", study_id = ""), list(...))
ft <- function(...) list(stage = "FULLTEXT", tables = list(Author_Final_Review = list(...)))
decided <- rep1("A", retrieval_status = "Available", .pdf_sha256 = "x", .actor = "u", author_final_decision = "Include", study_id = "Doe 2024")
absent <- rep1("B", retrieval_status = "Not retrieved", .actor = "u")
stopifnot(web_b2_ui_fulltext_pending(ft(decided, rep1("B"))) == "find",
  web_b2_ui_fulltext_pending(c(ft(decided, rep1("B")), list(free_pdf_search = list(added = 0L)))) == "pdf",
  web_b2_ui_fulltext_pending(ft(rep1("A", retrieval_status = "Available", .pdf_sha256 = "x"), absent)) == "decision",
  web_b2_ui_fulltext_pending(ft(utils::modifyList(decided, list(study_id = "")))) == "decision",
  web_b2_ui_fulltext_pending(ft(decided, absent)) == "",
  web_b2_ui_fulltext_pending(list(stage = "SCREENING", tables = list())) == "")
pend5 <- gates(list(v = "ft", type = "b2_inclusion"))
nowf <- function(p, g = pend5, j = jobs()) web_b2_ui_now(list(versions = v5, jobs = j, gates = g), "ft", character(), labels, fulltext_pending = p)
stopifnot(nowf("pdf")$kind == "human", grepl("^Upload the PDFs", nowf("pdf")$text), nowf("pdf")$step == 4L,
  nowf("decision")$kind == "human", grepl("Study ID", nowf("decision")$text),
  nowf("")$kind == "approve", nowf("", gates())$operation == "finalize_included_studies",
  nowf("decision", j = jobs(list(v = "ft", op = "recommend_eligibility", state = "RUNNING")))$kind == "running")
ko <- jsonlite::fromJSON("web/ui/i18n_ko.json", simplifyVector = FALSE)$exact
stopifnot(nowf("find")$kind == "human", grepl("Find free PDFs", nowf("find")$text))
stopifnot(all(c(nowf("find")$text, nowf("pdf")$text, nowf("decision")$text) %in% names(ko)))
# The approval form itself is not offered before its turn.
undecided <- rep1("A", retrieval_status = "Available", .pdf_sha256 = "x")
with_ai <- ft(undecided, decided); with_ai$tables$AI_Eligibility <- list(list(screening_id = "A"))
stopifnot(web_b2_ui_fulltext_pending(with_ai) == "decision_ai", grepl("^Compare the AI suggestions", nowf("decision_ai")$text),
  nowf("decision_ai")$kind == "human", nowf("decision_ai")$text %in% names(ko),
  grepl("1 of 2 done", web_b2_ui_gate_waits(with_ai, "b2_inclusion")), grepl("1 of 3 done", web_b2_ui_gate_waits(ft(rep1("B"), undecided, absent), "b2_inclusion")),
  web_b2_ui_gate_waits(ft(decided, absent), "b2_inclusion") == "", web_b2_ui_gate_waits(NULL, "b2_inclusion") == "",
  web_b2_ui_gate_waits(list(stage = "SCREENING", tables = list(AI_Screening = list(1))), "b2_screening") == "It opens after the Excel file with your screening decisions is imported.",
  web_b2_ui_gate_waits(list(stage = "SCREENING", tables = list(AI_Screening = list(1)), screening_excel_review = list(1)), "b2_screening") == "")
gate_page <- function(x) {
  html <- NULL; asked <- character(); said <- ""
  fake <- function(action, args = list()) { asked <<- c(asked, action); switch(action,
    view = list(versions = v5, jobs = data.frame(id = character(), version_id = character(), operation = character(), state = character(),
      created_at = character(), message = character(), progress = integer()), gates = data.frame(id = "g", version_id = "ft", status = "PENDING", gate_type = "b2_inclusion")),
    evidence_view = x, NULL) }
  shiny::testServer(function(input, output, session) {
    notice <- shiny::reactiveVal(""); refresh <- shiny::reactiveVal(0L)
    web_b2_server(input, output, session, fake, function(expr) tryCatch(expr, error = function(e) NULL), notice, refresh)
    shiny::observe(said <<- notice())
  }, {
    session$setInputs(project = "p", version = "ft"); session$setInputs(evidence_refresh = 1)
    html <<- output$evidence_gate_ui$html
    session$setInputs(evidence_gate = "g", evidence_gate_decision = "APPROVED", evidence_gate_rationale = "ok"); session$setInputs(evidence_gate_record = 1)
  })
  list(html = html, approved = "decide_gate" %in% asked, said = said)
}
early <- gate_page(with_ai); ready <- gate_page(ft(decided, absent))
stopifnot(grepl("Nothing to approve yet", early$html), !grepl("evidence_gate_record", early$html), !early$approved, grepl("1 of 2 done", early$said),
  grepl("evidence_gate_record", ready$html), ready$approved)
# A finished AI step cannot be started (and paid for) again.
step_page <- function(x, op = "recommend_eligibility") {
  asked <- character(); out <- list(); sent <- list()
  fake <- function(action, args = list()) { asked <<- c(asked, action); switch(action,
    view = list(versions = v5, jobs = data.frame(id = character(), version_id = character(), operation = character(), state = character(),
      created_at = character(), message = character(), progress = integer()), gates = data.frame(id = "g", version_id = "ft", status = "PENDING", gate_type = "b2_inclusion")),
    evidence_view = x, submit = "job", NULL) }
  session <- shiny::MockShinySession$new()
  session$sendCustomMessage <- function(type, message) if (type == "srmaEvidenceRunButton") sent[[length(sent) + 1L]] <<- message
  shiny::testServer(function(input, output, session) {
    notice <- shiny::reactiveVal(""); refresh <- shiny::reactiveVal(0L)
    web_b2_server(input, output, session, fake, function(expr) tryCatch(expr, error = function(e) NULL), notice, refresh)
  }, {
    session$setInputs(project = "p", version = "ft", evidence_operation = op, evidence_table = "Author_Final_Review", evidence_filter = "", evidence_queue = "all")
    session$setInputs(evidence_refresh = 1)
    out <<- list(status = output$evidence_job_status$html, button = sent[[length(sent)]])
    out$list <<- output$evidence_decision_list_ui$html # shown before a report is chosen
    session$setInputs(evidence_row = "A"); out$fields <<- paste(output$evidence_fields_intro$html, output$evidence_fields$html)
    session$setInputs(evidence_filter = "no such words"); out$none <<- output$evidence_row_none$html
    session$setInputs(evidence_run = 1)
  }, session = session)
  c(out, list(started = "submit" %in% asked))
}
with_ai$tables$AI_Eligibility <- list(list(screening_id = "A", agent_decision = "Human Review Required", agent_rationale = "Timing is unclear.", agent_eligibility_evidence = "Methods p. 2"))
other <- utils::modifyList(decided, list(.row_id = "C", screening_id = "C")); with_ai$tables$Author_Final_Review <- list(undecided, other)
done <- step_page(with_ai); open <- step_page(ft(undecided, other))
stopifnot(isTRUE(done$button$disabled), done$button$label == "Done", grepl("saved in this version", done$status), !done$started,
  !isTRUE(open$button$disabled), grepl("Not started", open$status), open$started,
  grepl("1 of 2 reports decided and saved.", done$list, fixed = TRUE),
  grepl("left this one to you", done$fields), grepl("Timing is unclear", done$fields), grepl("Open this report", done$fields), grepl("Your decision", done$fields), !grepl("author final", done$fields),
  !grepl("AI suggestion", open$fields), grepl("No record matches", done$none),
  web_b2_ui_step_done(list(stage = "SCREENING", tables = list(AI_Screening = list(1))), "recommend_screening"),
  !web_b2_ui_step_done(list(stage = "FULLTEXT", tables = list()), "recommend_eligibility"), !web_b2_ui_step_done(with_ai, "finalize_included_studies"))
people <- list(list(screening_id = "S1", authors = "Rastogi V; Doe J", year = "2024"), list(screening_id = "S2", authors = "Gallitto E", year = "2024"))
found <- function(q) vapply(web_b2_ui_find_rows(people, q), `[[`, "", "screening_id")
stopifnot(identical(found("Rastogi 2024"), "S1"), identical(found(" 2024  rastogi "), "S1"), length(found("2024")) == 2L, length(found("")) == 2L, !length(found("Rastogi 2023")))
# A short name is also inside other words: "Li 2022" must open Li, not stay on another report.
people <- list(list(screening_id = "S1", authors = "Chait J; Oliver B", year = "2023", doi = "10.1016/j.jvs.2022.09.019"),
  list(screening_id = "S2", authors = "Li M; Stern JR", year = "2022"), list(screening_id = "S3", authors = "Gallitto E", year = "2024", author_notes = "Overlaps Gallitto 2026; 2016-2022"),
  list(screening_id = "S4", authors = "Gallitto E", year = "2026"), list(screening_id = "S5", authors = "de Bruin JL; Li X", year = 2022L), list(screening_id = "S6", study_id = "Zehner 2025", year = NA))
stopifnot(identical(found("Li 2022"), "S2"), identical(found("2022 li"), "S2"), identical(found("Gallitto 2026"), "S4"), identical(found("de Bruin 2022"), "S5"),
  identical(found("zehner 2025"), "S6"), identical(found("stern 2022"), "S2"), identical(found("overlaps 2024"), "S3"), identical(found("li"), paste0("S", 1:5)))
# The list of saved decisions shows what this version holds, not what the AI suggests.
listed <- function(...) as.character(web_b2_ui_decision_list(list(stage = "FULLTEXT", tables = list(Author_Final_Review = list(...),
  AI_Eligibility = list(list(screening_id = "S2", agent_decision = "Exclude"))))))
one <- function(id, ...) utils::modifyList(list(.row_id = paste0("r", id), screening_id = id, authors = "Rastogi V; Doe J", year = "2024", title = paste("Title", id)), list(...))
l <- listed(one("S1", .actor = "me", .timestamp = "2027-01-01T04:34:45.703088Z", author_final_decision = "Include", study_id = "Rastogi 2024", author_notes = "My <b>note</b>"),
  one("S2"), one("S3", .actor = "me", author_final_decision = "Exclude", author_final_exclusion_reason = "Wrong timing"),
  one("S4", .actor = "me", retrieval_status = "Not retrieved"), one("S5", author_final_decision = "Include", study_id = "Old"))
at <- format(as.POSIXct("2027-01-01 04:34:45", tz = "UTC"), "%m-%d %H:%M", tz = "")
count <- function(p) lengths(regmatches(l, gregexpr(p, l, fixed = TRUE)))
stopifnot(grepl("2 of 5 reports decided and saved.", l, fixed = TRUE), grepl("Saved: 2", l, fixed = TRUE), grepl("Still to decide: 3", l, fixed = TRUE),
  grepl(at, l, fixed = TRUE), grepl("My &lt;b&gt;note", l, fixed = TRUE), count("Not decided yet") == 2L, grepl("Wrong timing", l), count("The Study ID is missing.") == 1L,
  count("Check or change") == 2L, regexpr("S4", l) < regexpr("Still to decide", l), count("Last saved") == 1L,
  is.null(web_b2_ui_decision_list(NULL)), is.null(web_b2_ui_decision_list(list(stage = "EXTRACTION", tables = list(Author_Final_Review = list(one("S1")))))))
cat("PASS: a finished AI step is locked; its suggestion is shown beside the decision; search finds author and year\n")
cat("PASS: the approval form opens only after every report is decided\n")
cat("PASS: full-text guide asks for free PDFs, uploads, then decisions, then one approval\n")

# An approval names the one step it opens, with a Start button in the same place.
gate_row <- function(v, type, status) data.frame(version_id = v, status = status, gate_type = type)
for (a in list(list(v = v2, id = "ev", type = "b2_protocol", op = "prepare_screening"), list(v = v3, id = "sc", type = "b2_screening", op = "finalize_screening"),
  list(v = v5, id = "ft", type = "b2_inclusion", op = "finalize_included_studies"),
  list(v = versions(list(id = "ex", version = 18, stage = "EXTRACTION")), id = "ex", type = "b2_extraction", op = "finalize_extraction"),
  list(v = versions(list(id = "rb", version = 19, stage = "ROB")), id = "rb", type = "b2_rob", op = "finalize_evidence"))) {
  at_gate <- function(status, j = jobs()) web_b2_ui_now(list(versions = a$v, jobs = j, gates = gate_row(a$id, a$type, status)), a$id, character(), labels)
  x <- at_gate("APPROVED"); y <- at_gate("REJECTED")
  stopifnot(x$kind == "run", x$operation == a$op, isTRUE(x$ready), !grepl("Record the human decisions", x$text),
    grepl("Start this step", as.character(web_b2_ui_start_next(x))), !grepl("<button[^>]* id=", as.character(web_b2_ui_start_next(x))),
    !isTRUE(at_gate("PENDING")$ready), is.null(web_b2_ui_start_next(at_gate("PENDING"))),
    y$kind == "human", !y$ready, grepl("You rejected", y$text),
    at_gate("APPROVED", jobs(list(v = a$id, op = a$op, state = "RUNNING")))$kind == "running")
}
stopifnot(!isTRUE(now(list(versions = v3, jobs = jobs(), gates = gates()), "sc", saved = c("recommend_screening", "recommend_study_design"))$ready))
# Extraction and risk of bias: the approval waits for the work of the stage,
# which is named step by step.
pdf <- list(Author_Final_Review = list(list(screening_id = "S1", study_id = "A 2024", .pdf_sha256 = "x", author_final_decision = "Include")))
ex <- function(...) utils::modifyList(list(stage = "EXTRACTION", tables = pdf), list(...))
num <- function(ok, group = "g", on = "Yes") list(human_include_in_planned_analysis = on, analysis_group = group, .web_harmonized_result = TRUE,
  .verified_by = if (ok) "u" else NULL, verification_status = if (ok) "Verified" else "Needs clarification")
sel <- list(final_study_selection = list(1), result_inventory_selection = list(1), human_outcome_harmonization = list(status = "HUMAN_CONFIRMED"),
  synthesis_plan = list(status = "HUMAN_CONFIRMED", decisions = list(list(mode = "QUANTITATIVE_CANDIDATE", analysis_group = "g"))))
with_rows <- function(...) c(sel, list(tables = c(pdf, list(Target_Outcome_Verification = list(...)))))
got_ai <- list(tables = c(pdf, list(AI_outcome_data = list(list(screening_id = "S1")))))
pend_of <- function(l) web_b2_ui_stage_pending(do.call(ex, l))
judged <- function(...) list(stage = "ROB", tables = list(Domain_Review = list(list(.actor = "u"), list(...)), Overall_Review = list(list(.actor = "u"))))
stopifnot(pend_of(list()) == "extract", pend_of(list(final_study_selection = list(1))) == "extract",
  pend_of(got_ai) == "studies", pend_of(c(got_ai, list(final_study_selection = list(1)))) == "advice",
  pend_of(c(got_ai, list(final_study_selection = list(1), advisory_source = "CANONICAL_R25A"))) == "prepare",
  pend_of(sel[1:2]) == "common", pend_of(sel[1:3]) == "plan", pend_of(sel) == "numbers", pend_of(with_rows(num(TRUE), num(FALSE))) == "numbers",
  pend_of(with_rows(num(TRUE), num(FALSE, on = "No"))) == "outputs", pend_of(c(with_rows(num(TRUE)), .synthesis_execution_fresh = TRUE)) == "",
  # numbers entered directly, without choosing PDF results
  pend_of(with_rows(num(TRUE))[c("final_study_selection", "tables")]) == "", pend_of(with_rows(num(FALSE))[c("final_study_selection", "tables")]) == "verify",
  web_b2_ui_stage_pending(judged()) == "rob", web_b2_ui_stage_pending(judged(.actor = "u")) == "", web_b2_ui_stage_pending(NULL) == "")
vx <- versions(list(id = "ex", version = 18, stage = "EXTRACTION"))
for (p in setdiff(names(web_b2_ui_stage_todo), c("rob", "prepare"))) {
  x <- web_b2_ui_now(list(versions = vx, jobs = jobs(), gates = gates(list(v = "ex", type = "b2_extraction"))), "ex", character(), labels, stage_pending = p)
  stopifnot(x$kind == "human", grepl("Approval comes at the end.", x$text, fixed = TRUE), is.null(web_b2_ui_start_next(x)))
}
stopifnot(grepl("Step B above: choose Extract", web_b2_ui_gate_waits(ex(), "b2_extraction")), !nzchar(web_b2_ui_gate_waits(judged(.actor = "u"), "b2_rob")),
  all(c(web_b2_ui_stage_todo, paste("It opens at the end of this stage. Now:", web_b2_ui_stage_todo)) %in% names(jsonlite::fromJSON("web/ui/i18n_ko.json", simplifyVector = FALSE)$exact)))
cat("PASS: extraction and risk-of-bias approvals open only when their work is done\n")
# A step without an approval is offered too, but never one that costs money.
v6 <- versions(list(id = "inc", version = 17, stage = "INCLUDED"))
x <- now(list(versions = v6, jobs = jobs(), gates = gates()), "inc"); stopifnot(x$operation == "prepare_extraction", isTRUE(x$ready))
x <- now(list(versions = v3, jobs = jobs(), gates = gates()), "sc"); stopifnot(x$operation == "recommend_screening", !x$ready, is.null(web_b2_ui_start_next(x)))
st <- new.env(); st$gate <- "PENDING"; st$jobs <- NULL; st$submitted <- character(); st$picked <- character()
fake <- function(action, args = list()) switch(action,
  view = list(versions = v5, jobs = if (is.null(st$jobs)) data.frame(id = character(), version_id = character(), operation = character(), state = character(),
    created_at = character(), message = character(), progress = integer()) else st$jobs,
    gates = data.frame(id = "g", version_id = "ft", status = st$gate, gate_type = "b2_inclusion")),
  evidence_view = ft(decided, absent), decide_gate = { st$gate <- args$decision; TRUE },
  submit = { st$submitted <- c(st$submitted, args$operation); st$jobs <- data.frame(id = "j", version_id = "ft", operation = args$operation, state = "RUNNING",
    created_at = "2027-01-02T00:00:00Z", message = "", progress = 1L); "j" }, NULL)
session <- shiny::MockShinySession$new()
session$sendInputMessage <- function(inputId, message) if (inputId == "evidence_operation" && !is.null(message$value)) st$picked <- c(st$picked, message$value)
shiny::testServer(function(input, output, session) {
  notice <- shiny::reactiveVal(""); refresh <- shiny::reactiveVal(0L)
  web_b2_server(input, output, session, fake, function(expr) tryCatch(expr, error = function(e) { notice(conditionMessage(e)); NULL }), notice, refresh)
  output$notice <- shiny::renderText(notice())
}, {
  session$setInputs(project = "p", version = "ft", evidence_operation = "recommend_eligibility"); session$setInputs(evidence_refresh = 1)
  stopifnot(grepl("evidence_gate_record", output$evidence_gate_ui$html), !grepl("Start this step", output$evidence_gate_ui$html))
  # A forged or early click starts nothing.
  session$setInputs(evidence_run_next = "finalize_included_studies"); stopifnot(!length(st$submitted))
  session$setInputs(evidence_gate = "g", evidence_gate_decision = "APPROVED", evidence_gate_rationale = "ok"); session$setInputs(evidence_gate_record = 1)
  stopifnot(grepl("Approved and saved", output$notice), grepl("Start this step", output$evidence_gate_ui$html),
    grepl("Start this step", output$evidence_next_step$html), identical(utils::tail(st$picked, 1L), "finalize_included_studies"))
  session$setInputs(evidence_run_next = "finalize_evidence"); stopifnot(!length(st$submitted))
  session$setInputs(evidence_run_next = "finalize_included_studies "); session$setInputs(evidence_run_next = "x")
  session$setInputs(evidence_run_next = "finalize_included_studies"); session$setInputs(evidence_run_next = NULL)
  session$setInputs(evidence_run_next = "finalize_included_studies")
  stopifnot(identical(st$submitted, "finalize_included_studies"), !grepl("Start this step", output$evidence_gate_ui$html), grepl("Running:", output$evidence_gate_ui$html))
}, session = session)
cat("PASS: an approval shows its next step with a Start button, which starts it once\n")

# Step 2: the PDF search saves itself; a result left unsaved is saved right there.
dj <- function(id, state, v = "ex", at = "2027-01-02T00:00:00Z") data.frame(id = id, version_id = v, operation = "discover_pdf_results", state = state,
  created_at = at, message = "", progress = 1L)
job <- web_b2_ui_discovery_job(rbind(dj("old", "FAILED", at = "2027-01-01T00:00:00Z"), dj("new", "COMPLETE"), dj("x", "RUNNING", "other", "2027-01-03T00:00:00Z")), "ex")
act <- function(state = NULL, done = 0L) as.character(web_b2_ui_discovery_action(if (length(state)) list(id = "j", state = state), done, 6L))
stopifnot(identical(job, list(id = "new", state = "COMPLETE")), is.null(web_b2_ui_discovery_job(dj("new", "COMPLETE"), "ex", "new")), is.null(web_b2_ui_discovery_job(NULL, "ex")),
  grepl("evidence_pdf_discover_save", act("COMPLETE", 3L)), !grepl("evidence_pdf_discover_run", act("COMPLETE", 3L)),
  grepl(" disabled", act("RUNNING")), !grepl(" disabled", act()), !grepl(" disabled", act("FAILED")), grepl("Retry PDF", act("FAILED")),
  grepl("3 / 6", act(NULL, 3L)), grepl("search the remaining", act(NULL, 3L)), !grepl("search the remaining", act("RUNNING", 3L)), !grepl("remaining", act()),
  pend_of(c(got_ai, list(final_study_selection = list(1), pdf_result_discovery = list(status = "PARTIAL", report_checksums = list(S1 = "x"))))) == "advice")
for (before in list(character(), "discover_pdf_results")) { # the first run and a later one, after a saved partial result
  unsaved <- web_b2_ui_now(list(versions = vx, jobs = dj("j", "COMPLETE"), gates = gates(list(v = "ex", type = "b2_extraction"))), "ex", before, labels, stage_pending = "advice")
  stopifnot(unsaved$kind == "save", grepl("in Step 2 below", unsaved$text))
}
for (left in c(FALSE, TRUE)) { # the page stayed open / was reopened after the search
  sx <- new.env(); sx$jobs <- if (left) dj("j", "COMPLETE") else dj("j", "COMPLETE")[0L, ]; sx$accepted <- character(); sx$fail <- left
  px <- do.call(ex, c(got_ai, list(final_study_selection = list(status = "HUMAN_CONFIRMED", study_ids = list("A 2024")), history = list())))
  fakex <- function(action, args = list()) switch(action,
    view = list(versions = vx, jobs = sx$jobs, gates = data.frame(id = "g", version_id = "ex", status = "PENDING", gate_type = "b2_extraction")),
    evidence_view = px, submit = { sx$jobs <- dj("j", "RUNNING"); "j" },
    evidence_accept = { if (sx$fail) { sx$fail <- FALSE; stop("busy") }; sx$accepted <- c(sx$accepted, args$job_id); list(project_id = "p", version_id = "ex") }, NULL)
  shiny::testServer(function(input, output, session) {
    notice <- shiny::reactiveVal(""); refresh <- shiny::reactiveVal(0L)
    web_b2_server(input, output, session, fakex, function(expr) tryCatch(expr, error = function(e) { notice(conditionMessage(e)); NULL }), notice, refresh)
  }, {
    tick <- function() { session$elapse(2100); session$flushReact() }
    session$setInputs(project = "p", version = "ex"); tick()
    if (left) {
      stopifnot(grepl("evidence_pdf_discover_save", output$evidence_pdf_discover_ui$html), grepl("in Step 2 below", output$evidence_gate_ui$html),
        !grepl("choose Propose", output$evidence_gate_ui$html), !length(sx$accepted))
      session$setInputs(evidence_pdf_discover_save = 1); tick(); stopifnot(!length(sx$accepted)) # refused once: can be pressed again
      session$setInputs(evidence_pdf_discover_save = 2); tick()
    } else {
      stopifnot(grepl("evidence_pdf_discover_run", output$evidence_pdf_discover_ui$html), grepl("choose Propose", output$evidence_gate_ui$html))
      session$setInputs(evidence_pdf_discover_run = 1); tick()
      stopifnot(grepl(" disabled", output$evidence_pdf_discover_ui$html), grepl("Running:", output$evidence_gate_ui$html), !length(sx$accepted))
      sx$jobs <- dj("j", "COMPLETE"); tick()
    }
    stopifnot(identical(sx$accepted, "j"))
  })
}
cat("PASS: the PDF search of Step 2 is saved by itself, or with the button shown there\n")

# The engine's order after extraction: proposal, checking table, verification.
prop <- ex(final_study_selection = list(status = "HUMAN_CONFIRMED", study_ids = list("A 2024", "B 2024", "C 2024")), advisory_source = "CANONICAL_R25A")
prop$tables <- list(
  Author_Final_Review = lapply(c("A", "B", "C"), function(i) list(screening_id = paste0("S", i), study_id = paste(i, "2024"), .pdf_sha256 = "x", author_final_decision = "Include")),
  AI_outcome_data = list(list(screening_id = "SA", outcome_priority = "Primary", effect_estimate = "2.5", adjusted = "No"), list(screening_id = "SA", outcome_priority = "Primary", effect_estimate = "2.1", adjusted = "Yes"),
    list(screening_id = "SC", outcome_priority = "Primary", effect_estimate = "1.2", adjusted = "No"), list(screening_id = "SB", outcome_priority = "Secondary", effect_estimate = "9", adjusted = "Yes")),
  Advisory_Meta_Analysis_Sets = list(list(role = "Primary", endpoint = "All-cause mortality", effect_measure = "HR", eligible_study_ids = "SA | SB", why_poolable = "Same question", important_caveats = "One | Two"),
    list(role = "Sensitivity", analysis_name = "All three", eligible_study_ids = "SA | SB | SC")),
  Advisory_Study_Roles = list(list(screening_id = "SC", reason = "Unadjusted <b>HR</b>")))
run <- web_b2_ui_now(list(versions = vx, jobs = jobs(), gates = gates(list(v = "ex", type = "b2_extraction"))), "ex", character(), labels, stage_pending = web_b2_ui_stage_pending(prop))
card <- as.character(web_b2_ui_proposal(prop, run)); cut <- regexpr("Show separately", card)
stopifnot(run$kind == "run", run$operation == "prepare_targeted_verification", isTRUE(run$ready), grepl("Start this step", card), cut > 0L,
  grepl("A 2024.*B 2024", substr(card, 1L, cut)), !grepl("C 2024", substr(card, 1L, cut)), grepl("C 2024", substring(card, cut)), grepl("Unadjusted &lt;b&gt;HR", card, fixed = TRUE),
  grepl("A 2024</strong>[^A-Za-z]*<span>Adjusted estimate", card), grepl("B 2024</strong>[^A-Za-z]*<span>No effect estimate", card), grepl("C 2024</strong>[^A-Za-z]*<span>Unadjusted estimate", card),
  !grepl("Start this step", as.character(web_b2_ui_proposal(prop))), is.null(web_b2_ui_proposal(ex())))
none <- prop; none$tables$Advisory_Meta_Analysis_Sets <- prop$tables$Advisory_Meta_Analysis_Sets[2L]
stopifnot(grepl("in this review", web_b2_ui_by_hand_note(prop)), grepl("now", web_b2_ui_by_hand_note(ex())), web_b2_ui_by_hand_note(none) == "")
row25 <- function(id, use = "", ok = FALSE) list(screening_id = id, human_include_in_planned_analysis = use, .verified_by = if (ok) "u" else NULL, verification_status = if (ok) "Verified" else "")
r25b <- function(studies, ...) { y <- prop; y$targeted_verification_source <- "CANONICAL_R25B"; y$tables$Target_Study_Verification <- list(studies); y$tables$Target_Outcome_Verification <- list(...); web_b2_ui_stage_pending(y) }
done25 <- row25("SA", ok = TRUE)
stopifnot(r25b(done25, row25("SA", "Yes", TRUE), row25("SA")) == "", r25b(done25, row25("SA", "Yes", TRUE), row25("SB")) == "verify", r25b(done25, row25("SA", "Yes", TRUE), row25("SB", "No")) == "",
  r25b(row25("SA"), row25("SA", "Yes", TRUE)) == "verify", r25b(done25, row25("SA", "Yes")) == "verify", r25b(done25, row25("SA", "No")) == "verify")
cat("PASS: the proposed main analysis is shown in the engine's order, with what is kept apart and why\n")

# The human decision box: plain words, no numbered policy codes.
rows <- function(d, actor) lapply(seq_along(d), function(i) c(list(screening_id = LETTERS[i], decision = d[i],
  title = paste("Title", i), abstract = "Abstract", .response_id = paste0("r", i)), if (actor) list(.actor = "AI_AGENT_REVIEWER_1")))
dec <- c("Include", "Unclear", "Exclude", "Include")
pk <- list(stage = "SCREENING", tables = list(Reviewer_1 = rows(dec, TRUE), Reviewer_2 = rows(rep("", 4), FALSE), AI_Screening = rows(dec, TRUE)),
  choices = list(reasons = list("Other")), history = list())
dg <- web_b2_design_source_digest(pk)
pk_design <- pk
pk_design$tables$AI_Study_Design <- lapply(c("A", "D"), function(id) list(screening_id = id, original_ai_decision = "Include",
  classification = if (id == "A") "NON_COMPARATIVE" else "COMPARATIVE", rationale = "x", .source = "AI RECOMMENDATION", .verification = "UNVERIFIED",
  .source_ai_sha256 = dg, .provider = "p", .model = "m", .response_id = "r"))
box <- function(packet, policy = "PASS") {
  html <- NULL
  fake <- function(action, args = list()) switch(action,
    view = list(versions = v3, jobs = data.frame(id = character(), version_id = character(), operation = character(), state = character(),
      created_at = character(), message = character(), progress = integer()), gates = data.frame(id = "g", version_id = "sc", status = "PENDING", gate_type = "b2_screening")),
    evidence_view = packet, NULL)
  shiny::testServer(function(input, output, session) {
    notice <- shiny::reactiveVal(""); refresh <- shiny::reactiveVal(0L)
    safe <- function(expr) tryCatch(expr, error = function(e) { notice(conditionMessage(e)); NULL })
    web_b2_server(input, output, session, fake, safe, notice, refresh)
  }, {
    session$setInputs(project = "p", version = "sc"); session$flushReact(); session$elapse(2100); session$flushReact()
    session$setInputs(evidence_comparative_option = policy); session$flushReact()
    html <<- list(box = output$evidence_selective_excel_ui$html, preview = output$evidence_comparative_preview$html,
      guide = output$evidence_guide$html, nxt = output$evidence_next_step$html)
  })
  html
}
b <- box(pk)
stopifnot(!grepl("[\u2460-\u2463]|Step [23]", b$box), grepl("You decide on 3: 2 the AI marked Include and 1 it marked Unclear.", b$box, fixed = TRUE),
  grepl("No extra exclusion (default)", b$box, fixed = TRUE), !grepl("SINGLE_ARM", b$box, fixed = TRUE), !grepl("BOTH", b$box, fixed = TRUE),
  grepl("is not in the list yet", b$box, fixed = TRUE), !grepl("<details open", b$box, fixed = TRUE),
  grepl("Human Reviewer 2, then import it", b$guide, fixed = TRUE), grepl("Human Reviewer 2, then import it", b$nxt, fixed = TRUE))
b <- box(pk_design, "SINGLE_ARM")
stopifnot(grepl("SINGLE_ARM", b$box, fixed = TRUE), grepl("BOTH", b$box, fixed = TRUE), !grepl("is not in the list yet", b$box, fixed = TRUE),
  grepl("1 with a comparison group, 1 without, 0 unclear", b$box, fixed = TRUE),
  grepl("With this choice: 2 records to review in Excel; 1 extra records excluded in bulk.", b$preview, fixed = TRUE))
cat("PASS: human screening decisions are explained in plain words and come before the approval\n")
