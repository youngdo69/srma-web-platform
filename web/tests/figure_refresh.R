# Figure refresh and publication forest helpers (UX-M #52).
`%||b2%` <- function(a, b) if (is.null(a)) b else a
e <- new.env(parent = globalenv())
for (expr in parse("web/R/manuscript_revision.R")) if (is.call(expr) && identical(expr[[1L]], as.name("<-")) &&
    identical(as.character(expr[[2L]]), "web_refresh_summary_equal")) eval(expr, e)
s <- list(studies = 4L, pooled_effect = 0.5970641460265247, lower_ci = 0.295, upper_ci = 1.208,
  i2 = 75.4186, tau2 = 0.1212, prediction_lower = NA_real_, effect_measure = "RR")
stopifnot(e$web_refresh_summary_equal(s, s))
t <- s; t$pooled_effect <- 0.598
stopifnot(!e$web_refresh_summary_equal(s, t))
t <- s; t$prediction_lower <- 0.16
stopifnot(!e$web_refresh_summary_equal(s, t))
t <- s; t$i2 <- NULL
stopifnot(!e$web_refresh_summary_equal(s, t))
stopifnot(!e$web_refresh_summary_equal(list(), s))
cat("figure_refresh: identical-results rule PASS\n")

source("R/utils/publication_forest.R")
arms <- function(i, c) unlist(srma_forest_arm_labels(list(research_question = list(intervention = i, comparator = c))))
stopifnot(identical(arms(list(description = "Preoperative or perioperative SGLT2 inhibitor therapy"),
  list(description = "Placebo, usual care, or no SGLT2 inhibitor exposure")), c(intervention = "SGLT2i", comparator = "Control")))
stopifnot(identical(arms(list(description = "Transcatheter aortic valve replacement (TAVR)"),
  list(description = "Sutureless and rapid-deployment aortic valve replacement (SUAVR)")), c(intervention = "TAVR", comparator = "SUAVR")))
stopifnot(identical(arms(list(description = "Dexmedetomidine"), list(description = "Placebo")),
  c(intervention = "Dexmedetomidine", comparator = "Placebo")))
stopifnot(identical(arms(list(short_name = "Levo", description = "Levosimendan infusion during surgery"),
  list(description = "Dobutamine or milrinone infusion as inotropic support")), c(intervention = "Levo", comparator = "Comparator")))
stopifnot(identical(arms("SGLT2 inhibitor", "No SGLT2 inhibitor use"),
  c(intervention = "SGLT2i", comparator = "No SGLT2 inhibitor use")))
stopifnot(identical(arms(NULL, NULL), c(intervention = "Intervention", comparator = "Comparator")))
cat("figure_refresh: short arm names PASS\n")

# Lineage: a figure refresh resolves to its parent's dossier origin; a refresh whose
# lineage cannot be verified resolves to nothing (callers then fail closed).
l <- new.env(parent = globalenv())
for (expr in parse("web/R/manuscript_revision.R")) if (is.call(expr) && identical(expr[[1L]], as.name("<-")) &&
    as.character(expr[[2L]]) %in% c("web_manuscript_lineage", "web_manuscript_lineage_build", "web_lineage_memo",
      "web_manuscript_derived")) eval(expr, l)
l$web_c2_hash <- function(x) paste(deparse(x), collapse = "")
packets <- list(
  orig = list(docx = list(job_id = "j0", version_id = "d0", artifact_id = "a0", docx_sha256 = "s0")),
  rev = list(revision = list(origin = list(version_id = "orig"))),
  ref = list(refresh = list(parent_version = "rev", parent_docx = list(version_id = "d1"))),
  ref0 = list(refresh = list(parent_version = "orig", parent_docx = list(version_id = "d0"))))
l$web_assert <- function(ok, message, ...) if (!isTRUE(ok)) stop(message, call. = FALSE)
l$web_c2_context <- function(con, settings, actor, pid, v) list(packet = packets[[v]])
l$web_revision_binding <- function(con, settings, actor, pid, x) list(origin_version = "orig",
  origin_docx = packets$orig$docx, revised_archive = list(manuscript.md = list(id = "m1", sha256 = "t1")))
l$web_refresh_binding <- function(con, settings, actor, pid, x) list(parent = packets[[x$refresh$parent_version]],
  archive = list(manuscript.md = list(id = "m2", sha256 = "t1")))
stopifnot(is.null(l$web_manuscript_lineage(NULL, NULL, NULL, "p", packets$orig)),
  !l$web_manuscript_derived(packets$orig), l$web_manuscript_derived(packets$ref))
a <- l$web_manuscript_lineage(NULL, NULL, NULL, "p", packets$ref)
stopifnot(identical(a$dossier_version, "orig"), identical(a$dossier_docx$job_id, "j0"),
  identical(a$revision$revised_archive$manuscript.md$id, "m2"), setequal(a$versions, c("orig", "d0", "rev", "d1")))
b <- l$web_manuscript_lineage(NULL, NULL, NULL, "p", packets$ref0)
stopifnot(identical(b$dossier_version, "orig"), identical(b$dossier_docx$job_id, "j0"), is.null(b$revision))
# The same manuscript reuses its verified lineage instead of rebuilding it.
calls <- 0L; real <- l$web_refresh_binding
l$web_refresh_binding <- function(...) { calls <<- calls + 1L; real(...) }
stopifnot(identical(l$web_manuscript_lineage(NULL, NULL, NULL, "p", packets$ref), a), calls == 0L,
  !identical(l$web_manuscript_lineage(NULL, NULL, "other", "p", packets$ref), NULL), calls == 1L)
# A lineage that cannot be verified fails and is not remembered.
rm(list = ls(l$web_lineage_memo), envir = l$web_lineage_memo)
l$web_refresh_binding <- function(...) stop("lineage differs")
stopifnot(inherits(tryCatch(l$web_manuscript_lineage(NULL, NULL, NULL, "p", packets$ref), error = function(e) e), "error"),
  length(ls(l$web_lineage_memo)) == 0L)
cat("figure_refresh: manuscript lineage PASS\n")

# Approved records (GRADE) name analysis versions; after a refresh they resolve
# through the refresh mapping, including earlier refreshes carried forward.
for (expr in parse("web/R/manuscript_revision.R")) if (is.call(expr) && identical(expr[[1L]], as.name("<-")) &&
    identical(as.character(expr[[2L]]), "web_manuscript_analysis")) eval(expr, l)
x <- list(source = list(analyses = list(n1 = list(plan = list(group = "g1")), n2 = list(plan = list(group = "g2")))),
  refresh = list(analyses = list(list(old = "m1", new = "n1"), list(old = "n2", new = "n2")),
    earlier = list(list(old = "o1", new = "n1"))))
stopifnot(identical(l$web_manuscript_analysis(x, "n2")$plan$group, "g2"),
  identical(l$web_manuscript_analysis(x, "m1")$plan$group, "g1"),
  identical(l$web_manuscript_analysis(x, "o1")$plan$group, "g1"),
  is.null(l$web_manuscript_analysis(x, "zz")),
  is.null(l$web_manuscript_analysis(list(source = x$source), "m1")))
cat("figure_refresh: analysis resolution PASS\n")

# The figure-refresh check is its own request, asked only by the screen that offers
# the update; the manuscript view (read many times by QC) no longer scans analyses.
local({
  src<-function(f)paste(readLines(f,warn=FALSE),collapse="\n")
  m<-src("web/R/manuscript.R"); id<-src("web/R/identity.R"); ui<-src("web/ui/manuscript.R")
  view<-regmatches(m,regexpr("web_c2_view <- function[\\s\\S]*?\n}\n",m,perl=TRUE))
  stopifnot(length(view)==1L,!grepl("web_refresh_mapping",view,fixed=TRUE),
    grepl("web_c2_figure_refresh <- function",m,fixed=TRUE),
    grepl('manuscript_figure_refresh=c("project_id","version_id")',id,fixed=TRUE),
    grepl("manuscript_figure_refresh=do.call(web_c2_figure_refresh",id,fixed=TRUE),
    grepl('request("manuscript_figure_refresh",args())',ui,fixed=TRUE),!grepl("x$figure_refresh",ui,fixed=TRUE),
    # Nothing to refresh (stale for another reason, e.g. references): no panel.
    grepl("require_change=FALSE",m,fixed=TRUE),grepl("if(!length(changed))return(NULL)",m,fixed=TRUE),
    # No analysis newer than the manuscript: answered without scanning.
    grepl("if(!nrow(newer))return(NULL)",m,fixed=TRUE))
})
cat("figure_refresh: separate check PASS\n")

