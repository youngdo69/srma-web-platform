# Network report tables (2026-12-20): the treatments table and the Methods
# only claim grouping or renaming when the plan records it; the league and
# heterogeneity tables carry reading notes; Figure 3 (study-level forest plot
# of the directly compared pairs) is referenced only when the run has it.
if (dir.exists("web/.library")) .libPaths(c(normalizePath("web/.library"), .libPaths()))
source("web/load.R")
sys.source("web/adapter/nma_report.R", envir = environment())
row <- function(a, t, why = "") list(arm_label = a, treatment = t, rationale = why)
same <- web_nma_grouping(list(dictionary = list(row("Placebo", "Placebo"), row("TCA", "TCA"))))
stopifnot(!same$any, same$reasons)
grouped <- web_nma_grouping(list(dictionary = list(row("Imipramine", "TCA", "Same drug class"),
  row("Amitriptyline", "TCA", "Same drug class"), row("Placebo", "Placebo"))))
stopifnot(grouped$any, identical(grouped$changed, "TCA"), grouped$reasons)
stopifnot(!web_nma_grouping(list(dictionary = list(row("Imipramine", "TCA"))))$reasons)
cat("PASS: grouping is claimed only when the plan records it\n")

note <- web_nma_league_note(list(effect_measure = "OR"))
stopifnot(grepl("Below the diagonal: network estimate", note), grepl("column treatment versus the row treatment", note),
  grepl("Above the diagonal: direct estimate of the row treatment", note), grepl("common-effect", web_nma_hetero_note()))
cat("PASS: league and heterogeneity tables carry reading notes\n")

stopifnot("Figure 3" %in% web_nma_report_labels(),
  web_nma_has_direct_figure(list(result = list(output_hashes = setNames(list("x"), web_nma_direct_figure)))),
  !web_nma_has_direct_figure(list(result = list(output_hashes = list()))))
cat("PASS: Figure 3 is referenced only when the run produced it\n")
cat("nma_report_tables: PASS\n")
