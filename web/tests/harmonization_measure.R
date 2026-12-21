# Step 3 analysis effect measure: a Human can choose the measure used for
# pooling, so binary results reported only as counts are not stuck "pending"
# and one outcome is not split by whatever measure each paper happened to report.
ui <- paste(readLines("web/ui/evidence.R", warn = FALSE), collapse = "\n")
be <- paste(readLines("web/R/evidence.R", warn = FALSE), collapse = "\n")
has <- function(txt, s) grepl(s, txt, fixed = TRUE)
# UI: selector exists per result, defaults to prior/auto measure, and is saved.
stopifnot(has(ui, 'shiny::selectInput(paste0("evidence_harm_measure_",key),'),
          has(ui, 'selected=measure_guess)'),
          has(ui, 'input[[paste0("evidence_harm_measure_",key)]]'),
          !has(ui, "no manual choice is required here"))
# Backend: measure must suit the result kind; source estimates cannot be relabelled.
stopifnot(has(be, 'A binary result needs RR, OR, RD or, for one group, the proportion.'),
          has(be, 'A continuous result needs MD, SMD or, for one group, the mean.'),
          has(be, 'a$effect_measure %in% c("MD","SMD","MEAN")'),
          has(be, 'web_assert(kind %in% c("single_mean","continuous"),'),
          has(be, 'A source effect estimate cannot be relabelled as another effect measure.'))
# Analysis identity still includes the measure, so mixed measures stay separate.
stopifnot(has(be, 'analysis<-paste(a$final_name,a$analysis_window,a$effect_measure,a$meta_analysis_role,sep=" | ")'))
# Rows verified before Step 3 are named, with the action that unblocks Step 3.
stopifnot(has(be, 'These outcome rows were verified before the common outcomes were saved: '),
          has(be, 'vapply(old_approved,web_b2_row_label,character(1))'))
ko <- jsonlite::fromJSON("web/ui/i18n_ko.json", simplifyVector = FALSE)
msg <- paste0("These outcome rows were verified before the common outcomes were saved: Chuc 2019 (Vitamin D). ",
  "In Step 5 set \"human include in planned analysis\" to No for them, save the common outcomes again, then verify the new rows.")
hit <- Filter(function(p) grepl(paste0("^", p[[1]], "$"), msg), ko$patterns)
stopifnot(length(hit) == 1L)
cat("harmonization_measure: PASS\n")
