# Builds synthetic analysis-ready rows (the columns R/26 writes) for the NMA
# web-layer tests. One row = one intervention-vs-comparator comparison.
nma_row <- function(row, study, kind = "raw_dichotomous", ie = "", it = "", ce = "", ct = "",
  im = "", isd = "", inn = "", cm = "", csd = "", cn = "", measure = "", est = "", lo = "", hi = "",
  screening = paste0("rep-", study), loc = paste("Table 2, row", row)) {
  data.frame(outcome_row_id = row, study_id = study, screening_id = screening, meta_input_type = kind,
    final_effect_measure = measure, final_intervention_events = ie, final_intervention_total = it,
    final_comparator_events = ce, final_comparator_total = ct, final_intervention_mean = im,
    final_intervention_sd = isd, final_intervention_n = inn, final_comparator_mean = cm,
    final_comparator_sd = csd, final_comparator_n = cn, final_effect_estimate = est,
    final_lower_ci = lo, final_upper_ci = hi, final_source_location = loc, stringsAsFactors = FALSE)
}
nma_labels <- function(rows, intervention, comparator)
  data.frame(outcome_row_id = rows, intervention_label = intervention, comparator_label = comparator,
    stringsAsFactors = FALSE)
