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
cat("harmonization_measure: PASS\n")
