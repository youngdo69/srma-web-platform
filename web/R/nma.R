# Network meta-analysis (NMA), web layer: data preparation only.
# Turns human-verified, analysis-ready two-arm rows into the arm-level and
# comparison-level inputs of the canonical engine R/27N. No numbers are
# computed, guessed or imputed here: values are copied as verified, and every
# problem is returned as a plain message for the researcher.
# Requires web_assert (web/R/core.R). Base R only (web runtime R 4.3.3).

# The analysis-ready columns this file reads (written by R/26).
web_nma_source_columns <- function() c("outcome_row_id", "study_id", "screening_id", "meta_input_type",
  "final_effect_measure", "final_intervention_events", "final_intervention_total",
  "final_comparator_events", "final_comparator_total", "final_intervention_mean",
  "final_intervention_sd", "final_intervention_n", "final_comparator_mean", "final_comparator_sd",
  "final_comparator_n", "final_effect_estimate", "final_lower_ci", "final_upper_ci",
  "final_source_location")

web_nma_outcome_type <- function(effect_measure) {
  web_assert(is.character(effect_measure) && length(effect_measure) == 1L &&
    effect_measure %in% c("OR", "RR", "MD", "SMD", "HR"), "Choose OR, RR, MD, SMD or HR for a network analysis.")
  switch(effect_measure, OR = , RR = "BINARY", MD = , SMD = "CONTINUOUS", HR = "TIME_TO_EVENT")
}

web_nma_text <- function(x) {
  x <- as.character(x); x[is.na(x)] <- ""
  gsub("[[:space:]]+", " ", trimws(x))
}
web_nma_num <- function(x) {
  x <- web_nma_text(x)
  v <- suppressWarnings(as.numeric(x))
  v[!nzchar(x)] <- NA_real_
  v
}

# Suggested arm names per row, from each report's study characteristics.
# Only a starting point: the researcher confirms or edits every name.
web_nma_label_suggestions <- function(d, study_characteristics = NULL) {
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  s <- if (is.null(study_characteristics)) NULL else as.data.frame(study_characteristics, stringsAsFactors = FALSE)
  pick <- function(col) {
    if (is.null(s) || !all(c("screening_id", col) %in% names(s))) return(rep("", nrow(d)))
    web_nma_text(s[[col]][match(d$screening_id, s$screening_id)])
  }
  out <- data.frame(outcome_row_id = as.character(d$outcome_row_id), study_id = web_nma_text(d$study_id),
    intervention_label = pick("intervention_or_exposure"), comparator_label = pick("comparator"),
    stringsAsFactors = FALSE)
  several <- out$study_id %in% out$study_id[duplicated(out$study_id)]
  out$note <- ifelse(several, "This study has several comparisons for this outcome. Check that each row names its own arms.", "")
  out
}

# Converts analysis-ready rows plus confirmed arm names into arms and
# comparisons. A shared arm (for example one placebo group compared with two
# drugs) appears in several rows; it is kept once only if its numbers are
# identical in every row.
web_nma_convert <- function(d, labels, effect_measure, ci_level = NULL) {
  type <- web_nma_outcome_type(effect_measure)
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  labels <- as.data.frame(labels, stringsAsFactors = FALSE)
  web_assert(all(web_nma_source_columns() %in% names(d)), "The analysis-ready data are missing expected columns.")
  web_assert(all(c("outcome_row_id", "intervention_label", "comparator_label") %in% names(labels)),
    "Arm names are missing.")
  web_assert(nrow(d) > 0L && !anyDuplicated(d$outcome_row_id), "Select each data row once.")
  web_assert(!anyDuplicated(labels$outcome_row_id) && setequal(labels$outcome_row_id, d$outcome_row_id),
    "Give arm names for exactly the selected rows.")
  if (!is.null(ci_level)) web_assert(is.numeric(ci_level) && length(ci_level) == 1L && is.finite(ci_level) &&
    ci_level > .5 && ci_level < 1, "The confidence level must be between 0.5 and 1, for example 0.95.")
  labels <- labels[match(d$outcome_row_id, labels$outcome_row_id), , drop = FALSE]

  issues <- data.frame(study_id = character(), outcome_row_id = character(), message = character(), stringsAsFactors = FALSE)
  issue <- function(study, row, msg) issues <<- rbind(issues,
    data.frame(study_id = study, outcome_row_id = row, message = msg, stringsAsFactors = FALSE))
  arms <- list(); contrasts <- list()
  value_cols <- switch(type, BINARY = c("n", "events"), CONTINUOUS = c("n", "mean", "sd"), TIME_TO_EVENT = character())
  src <- function(i, side, v) {
    col <- switch(v, n = if (type == "BINARY") paste0("final_", side, "_total") else paste0("final_", side, "_n"),
      events = paste0("final_", side, "_events"), mean = paste0("final_", side, "_mean"), sd = paste0("final_", side, "_sd"))
    web_nma_text(d[[col]][i])
  }

  for (i in seq_len(nrow(d))) {
    row <- as.character(d$outcome_row_id[i]); study <- web_nma_text(d$study_id[i])
    l1 <- web_nma_text(labels$intervention_label[i]); l2 <- web_nma_text(labels$comparator_label[i])
    kind <- web_nma_text(d$meta_input_type[i])
    if (!nzchar(study)) { issue("", row, "This row has no study ID."); next }
    if (!nzchar(l1) || !nzchar(l2)) { issue(study, row, "Name both arms of this row."); next }
    if (identical(tolower(l1), tolower(l2))) { issue(study, row, "Both arms of this row have the same name. Give each arm its own name."); next }
    if (grepl(":", paste(l1, l2), fixed = TRUE)) { issue(study, row, "Arm names cannot contain \":\"."); next }
    loc <- web_nma_text(d$final_source_location[i])
    if (kind %in% c("raw_dichotomous", "raw_continuous")) {
      want <- if (type == "BINARY") "raw_dichotomous" else if (type == "CONTINUOUS") "raw_continuous" else ""
      if (!identical(kind, want)) {
        issue(study, row, sprintf("This row holds %s data, which cannot be used for %s.",
          if (kind == "raw_dichotomous") "event count" else "mean and SD", effect_measure)); next }
      # Both arms of a row are used, or neither.
      sides <- list(intervention = l1, comparator = l2); found <- list(); complete <- TRUE
      for (side in names(sides)) {
        vals <- vapply(value_cols, function(v) src(i, side, v), character(1))
        num <- web_nma_num(vals)
        if (anyNA(num)) {
          complete <- FALSE
          issue(study, row, sprintf("The %s arm (%s) is missing %s. Add the verified values; nothing is filled in automatically.",
            side, sides[[side]], paste(value_cols[is.na(num)], collapse = ", ")))
        }
        found[[side]] <- data.frame(study_id = study, arm_label = sides[[side]], t(vals), outcome_row_id = row,
          screening_id = web_nma_text(d$screening_id[i]), source_location = loc,
          stringsAsFactors = FALSE, check.names = FALSE)
      }
      if (complete) arms <- c(arms, unname(found))
    } else if (identical(kind, "reported_effect")) {
      measure <- web_nma_text(d$final_effect_measure[i])
      if (!identical(measure, effect_measure)) {
        issue(study, row, sprintf("This row reports %s, not %s. Use one effect measure for the network.",
          if (nzchar(measure)) measure else "an unstated measure", effect_measure)); next }
      if (is.null(ci_level)) { issue(study, row, "State the confidence level of the reported intervals (for example 95%)."); next }
      e <- c(effect = web_nma_text(d$final_effect_estimate[i]), lower_ci = web_nma_text(d$final_lower_ci[i]),
        upper_ci = web_nma_text(d$final_upper_ci[i]))
      if (anyNA(web_nma_num(e))) { issue(study, row, "The reported effect or its confidence interval is missing."); next }
      contrasts[[length(contrasts) + 1L]] <- data.frame(study_id = study, label_1 = l1, label_2 = l2, t(e),
        ci_level = format(ci_level, digits = 15), outcome_row_id = row, screening_id = web_nma_text(d$screening_id[i]),
        source_location = loc, stringsAsFactors = FALSE, check.names = FALSE)
    } else {
      issue(study, row, "This row has no usable numbers (no counts, means or reported effect).")
    }
  }

  arms <- if (length(arms)) do.call(rbind, arms) else NULL
  contrasts <- if (length(contrasts)) do.call(rbind, contrasts) else NULL

  # One record per arm: a shared arm must carry the same numbers in every row.
  merged <- NULL
  if (!is.null(arms)) {
    key <- paste(arms$study_id, tolower(arms$arm_label), sep = "\r")
    for (k in unique(key)) {
      a <- arms[key == k, , drop = FALSE]
      num <- vapply(value_cols, function(v) web_nma_num(a[[v]]), numeric(nrow(a)))
      num <- matrix(num, nrow = nrow(a))
      if (nrow(a) > 1L && any(apply(num, 2L, function(z) length(unique(z)) > 1L))) {
        issue(a$study_id[1], paste(a$outcome_row_id, collapse = "; "), sprintf(
          "The arm \"%s\" has different numbers in different rows of this study. Correct the values, or give the arms different names if they are different groups.",
          a$arm_label[1])); next }
      if (nrow(a) > 1L && length(unique(a$arm_label)) > 1L) {
        issue(a$study_id[1], paste(a$outcome_row_id, collapse = "; "), sprintf(
          "The arm \"%s\" is spelled differently in different rows of this study. Use one spelling.", a$arm_label[1])); next }
      first <- a[1L, , drop = FALSE]
      for (p in c("outcome_row_id", "screening_id", "source_location"))
        first[[p]] <- paste(unique(a[[p]][nzchar(a[[p]])]), collapse = "; ")
      merged <- rbind(merged, first)
    }
    for (s in unique(merged$study_id)) if (sum(merged$study_id == s) < 2L)
      issue(s, paste(merged$outcome_row_id[merged$study_id == s], collapse = "; "), "This study has only one usable arm.")
  }
  if (!is.null(contrasts)) {
    pair <- paste(contrasts$study_id, pmin(tolower(contrasts$label_1), tolower(contrasts$label_2)),
      pmax(tolower(contrasts$label_1), tolower(contrasts$label_2)), sep = "\r")
    for (p in unique(pair[duplicated(pair)])) issue(contrasts$study_id[pair == p][1],
      paste(contrasts$outcome_row_id[pair == p], collapse = "; "), "This study reports the same comparison in more than one row. Keep one.")
    both <- intersect(contrasts$study_id, if (is.null(arms)) character() else arms$study_id)
    for (s in both) issue(s, "", "This study has both arm numbers and reported effects for this outcome. Use one kind per study.")
    for (s in unique(contrasts$study_id)) {
      r <- contrasts$study_id == s
      tr <- unique(tolower(c(contrasts$label_1[r], contrasts$label_2[r])))
      if (length(tr) > 2L && sum(r) != choose(length(tr), 2))
        issue(s, paste(contrasts$outcome_row_id[r], collapse = "; "), sprintf(
          "This study compares %d arms, so all %d comparisons between them are needed.", length(tr), choose(length(tr), 2)))
    }
  }
  rownames(issues) <- NULL
  if (!is.null(merged)) rownames(merged) <- NULL
  list(outcome_type = type, effect_measure = effect_measure, arms = merged, contrasts = contrasts, issues = issues)
}

# Every reported arm name, once (case and spacing ignored).
web_nma_arm_labels <- function(conv) {
  x <- c(conv$arms$arm_label, conv$contrasts$label_1, conv$contrasts$label_2)
  x[!duplicated(tolower(x))]
}

# Suggested treatment for each reported name: the name itself. Names that
# differ only in case or spacing share one suggestion. Merging different
# names (for example two doses) is always the researcher's decision.
web_nma_suggest_dictionary <- function(conv) {
  l <- web_nma_arm_labels(conv)
  data.frame(arm_label = l, treatment = l, rationale = "", stringsAsFactors = FALSE)
}

# Checks the researcher's treatment dictionary. Returns plain messages.
web_nma_check_dictionary <- function(dict, conv) {
  dict <- as.data.frame(dict, stringsAsFactors = FALSE)
  if (!all(c("arm_label", "treatment", "rationale") %in% names(dict)))
    return("The treatment list needs the reported name, the treatment and a reason.")
  msg <- character()
  l <- web_nma_arm_labels(conv)
  dl <- tolower(web_nma_text(dict$arm_label))
  miss <- l[!tolower(l) %in% dl]
  if (length(miss)) msg <- c(msg, paste0("Choose a treatment for: ", paste(miss, collapse = ", "), "."))
  extra <- dict$arm_label[!dl %in% tolower(l)]
  if (length(extra)) msg <- c(msg, paste0("These names are not in the data: ", paste(extra, collapse = ", "), "."))
  if (anyDuplicated(dl)) msg <- c(msg, paste0("Each reported name needs exactly one treatment: ",
    paste(unique(dict$arm_label[duplicated(dl)]), collapse = ", "), "."))
  t <- web_nma_text(dict$treatment)
  if (any(!nzchar(t))) msg <- c(msg, "Every reported name needs a treatment.")
  if (any(grepl(":", t, fixed = TRUE))) msg <- c(msg, "Treatment names cannot contain \":\".")
  if (any(nchar(t) > 100L)) msg <- c(msg, "Keep treatment names to 100 characters or fewer.")
  # Spelling variants of one treatment would silently split a node.
  tl <- tolower(t)
  variants <- unique(tl[vapply(tl, function(z) length(unique(t[tl == z])) > 1L, logical(1))])
  if (length(variants)) msg <- c(msg, paste0("Use one spelling for each treatment: ",
    paste(vapply(variants, function(z) paste(unique(t[tl == z]), collapse = " / "), character(1)), collapse = "; "), "."))
  # A reason is required whenever names are merged or renamed.
  why <- web_nma_text(dict$rationale)
  merged <- tl %in% tl[duplicated(tl)]
  renamed <- tolower(web_nma_text(dict$arm_label)) != tl
  need <- (merged | renamed) & !nzchar(why)
  if (any(need)) msg <- c(msg, paste0("Give a reason for grouping or renaming: ",
    paste(dict$arm_label[need], collapse = ", "), "."))
  unique(msg)
}

# Builds the R/27N inputs from the converted data and a checked dictionary.
web_nma_build_inputs <- function(conv, dict) {
  web_assert(!nrow(conv$issues), "Resolve the data problems before building the network.", "USER_ACTION_REQUIRED")
  problems <- web_nma_check_dictionary(dict, conv)
  web_assert(!length(problems), paste(problems, collapse = " "), "USER_ACTION_REQUIRED")
  dict <- as.data.frame(dict, stringsAsFactors = FALSE)
  node <- function(x) web_nma_text(dict$treatment)[match(tolower(web_nma_text(x)), tolower(web_nma_text(dict$arm_label)))]
  issues <- character()
  arm_data <- contrast_data <- NULL
  provenance <- NULL
  if (!is.null(conv$arms)) {
    a <- conv$arms; a$treatment <- node(a$arm_label)
    for (s in unique(a$study_id)) {
      t <- a$treatment[a$study_id == s]
      for (z in unique(t[duplicated(t)])) issues <- c(issues, sprintf(
        "Study %s: the arms %s are all \"%s\" now. Keep them as separate treatments, or leave one arm out of this analysis.",
        s, paste(sprintf("\"%s\"", a$arm_label[a$study_id == s & a$treatment == z]), collapse = " and "), z))
    }
    cols <- if (conv$outcome_type == "BINARY") c("n", "events") else c("n", "mean", "sd")
    arm_data <- data.frame(study_id = a$study_id, treatment = a$treatment, a[cols], stringsAsFactors = FALSE)
    provenance <- data.frame(study_id = a$study_id, treatment = a$treatment, reported_as = a$arm_label,
      source = "arm", outcome_row_id = a$outcome_row_id, screening_id = a$screening_id,
      source_location = a$source_location, stringsAsFactors = FALSE)
  }
  if (!is.null(conv$contrasts)) {
    k <- conv$contrasts; k$t1 <- node(k$label_1); k$t2 <- node(k$label_2)
    same <- k$t1 == k$t2
    for (i in which(same)) issues <- c(issues, sprintf(
      "Study %s: \"%s\" and \"%s\" are both \"%s\" now, so their comparison cannot be used. Keep them as separate treatments.",
      k$study_id[i], k$label_1[i], k$label_2[i], k$t1[i]))
    contrast_data <- data.frame(study_id = k$study_id, treatment_1 = k$t1, treatment_2 = k$t2,
      effect = k$effect, lower_ci = k$lower_ci, upper_ci = k$upper_ci, ci_level = k$ci_level, stringsAsFactors = FALSE)
    provenance <- rbind(provenance, data.frame(study_id = k$study_id, treatment = paste(k$t1, "vs", k$t2),
      reported_as = paste(k$label_1, "vs", k$label_2), source = "comparison", outcome_row_id = k$outcome_row_id,
      screening_id = k$screening_id, source_location = k$source_location, stringsAsFactors = FALSE))
  }
  web_assert(!length(issues), paste(issues, collapse = " "), "USER_ACTION_REQUIRED")
  treatments <- sort(unique(c(arm_data$treatment, contrast_data$treatment_1, contrast_data$treatment_2)))
  list(outcome_type = conv$outcome_type, effect_measure = conv$effect_measure, arm_data = arm_data,
    contrast_data = contrast_data, provenance = provenance, treatments = treatments,
    dictionary = dict[c("arm_label", "treatment", "rationale")])
}

# Writes the R/27N input folder inside a project root. The settings that
# R/27N needs are passed explicitly; R/27N checks them again.
web_nma_write_inputs <- function(root, inputs, spec) {
  dir <- file.path(root, "data/processed/network_meta_ready")
  unlink(dir, recursive = TRUE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  spec$outcome_type <- inputs$outcome_type
  spec$effect_measure <- inputs$effect_measure
  web_assert(is.character(spec$reference_treatment) && length(spec$reference_treatment) == 1L &&
    spec$reference_treatment %in% inputs$treatments, "Choose the reference treatment from the network.")
  jsonlite::write_json(spec, file.path(dir, "nma_spec.json"), auto_unbox = TRUE, null = "null", pretty = TRUE, digits = NA)
  w <- function(x, f) if (!is.null(x)) utils::write.csv(x, file.path(dir, f), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  w(inputs$arm_data, "nma_arm_data.csv")
  w(inputs$contrast_data, "nma_contrast_data.csv")
  w(inputs$provenance, "nma_provenance.csv")
  w(inputs$dictionary, "nma_treatment_dictionary.csv")
  files <- list.files(dir)
  invisible(stats::setNames(lapply(file.path(dir, files), function(p) digest::digest(file = p, algo = "sha256")), files))
}
