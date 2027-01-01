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

# ---------------------------------------------------------------------------
# Network structure, for the "Check the network" step. Counting only; the
# canonical engine R/27N repeats every check and does all the statistics.
web_nma_network <- function(inputs) {
  pairs <- NULL
  if (!is.null(inputs$arm_data)) for (s in unique(inputs$arm_data$study_id)) {
    t <- sort(unique(inputs$arm_data$treatment[inputs$arm_data$study_id == s]))
    if (length(t) >= 2L) { cb <- utils::combn(t, 2L)
      pairs <- rbind(pairs, data.frame(study_id = s, treatment_1 = cb[1, ], treatment_2 = cb[2, ], stringsAsFactors = FALSE)) }
  }
  if (!is.null(inputs$contrast_data)) { k <- inputs$contrast_data
    a <- pmin(k$treatment_1, k$treatment_2); b <- pmax(k$treatment_1, k$treatment_2)
    pairs <- rbind(pairs, data.frame(study_id = k$study_id, treatment_1 = a, treatment_2 = b, stringsAsFactors = FALSE)) }
  treatments <- inputs$treatments
  edges <- if (is.null(pairs)) data.frame(treatment_1 = character(), treatment_2 = character(), studies = integer()) else {
    key <- paste(pairs$treatment_1, pairs$treatment_2, sep = "\r")
    u <- unique(key)
    data.frame(treatment_1 = sub("\r.*", "", u), treatment_2 = sub(".*\r", "", u),
      studies = vapply(u, function(z) length(unique(pairs$study_id[key == z])), integer(1)),
      stringsAsFactors = FALSE, row.names = NULL)
  }
  # Connected parts (simple label spreading over the comparisons).
  part <- stats::setNames(seq_along(treatments), treatments)
  repeat { changed <- FALSE
    for (i in seq_len(nrow(edges))) { a <- edges$treatment_1[i]; b <- edges$treatment_2[i]; m <- min(part[[a]], part[[b]])
      if (part[[a]] != m || part[[b]] != m) { part[part %in% c(part[[a]], part[[b]])] <- m; changed <- TRUE } }
    if (!changed) break }
  parts <- unname(lapply(split(names(part), part), sort))
  studies <- unique(c(inputs$arm_data$study_id, inputs$contrast_data$study_id))
  list(treatments = treatments, edges = edges, parts = parts, connected = length(parts) == 1L,
    studies = length(studies), geometry = web_nma_geometry(web_nma_designs_from_inputs(inputs)))
}

# ---------------------------------------------------------------------------
# Network geometry (plan §18.1): does the network have closed loops that
# independent studies form? Computed from the treatments of each study (its
# design) only, so it works before the run (plan inputs) and after it (the
# R/27N studies table). Classes:
#   NO_CLOSED_LOOPS       a star or a chain: comparisons between treatments no
#                         study compares are indirect only; inconsistency
#                         cannot be assessed.
#   MULTI_ARM_LOOPS_ONLY  loops exist only inside multi-arm studies, which are
#                         consistent by construction: same consequence.
#   CLOSED_LOOPS          different designs form loops: direct and indirect
#                         evidence can be compared.
# loops: independent loops of the comparison graph (edges - nodes + parts).
# inconsistency_df: degrees of freedom of the design-by-treatment test, the sum
# over distinct designs of (treatments - 1) minus (treatments - parts).
web_nma_designs_from_inputs <- function(inputs) {
  d <- list()
  add <- function(s, t) d[[s]] <<- unique(c(d[[s]], t))
  if (!is.null(inputs$arm_data)) for (i in seq_len(nrow(inputs$arm_data))) add(as.character(inputs$arm_data$study_id[i]), inputs$arm_data$treatment[i])
  if (!is.null(inputs$contrast_data)) for (i in seq_len(nrow(inputs$contrast_data)))
    add(as.character(inputs$contrast_data$study_id[i]), c(inputs$contrast_data$treatment_1[i], inputs$contrast_data$treatment_2[i]))
  d
}
web_nma_designs_from_studies <- function(studies) {
  used <- toupper(as.character(studies$used)) == "TRUE"
  stats::setNames(strsplit(as.character(studies$treatments[used]), "; ", fixed = TRUE), as.character(studies$study_id[used]))
}
web_nma_geometry <- function(designs, split = NULL) {
  designs <- lapply(designs, function(d) sort(unique(as.character(d[!is.na(d) & nzchar(d)]))))
  designs <- Filter(function(d) length(d) >= 2L, designs)
  trts <- sort(unique(unlist(designs, use.names = FALSE)))
  pair_key <- function(a, b) paste(pmin(a, b), pmax(a, b), sep = "\r")
  study_pairs <- lapply(designs, function(d) { cb <- utils::combn(d, 2L); pair_key(cb[1, ], cb[2, ]) })
  keys <- sort(unique(unlist(study_pairs, use.names = FALSE)))
  ends <- function(k) strsplit(k, "\r", fixed = TRUE)[[1]]
  # Connected parts of the graph made by the given pair keys.
  parts_of <- function(k) {
    part <- stats::setNames(seq_along(trts), trts)
    repeat { changed <- FALSE
      for (z in k) { e <- ends(z); m <- min(part[e])
        if (any(part[e] != m)) { part[part %in% part[e]] <- m; changed <- TRUE } }
      if (!changed) break }
    part
  }
  part <- parts_of(keys); n_parts <- length(unique(part))
  loops <- length(keys) - length(trts) + n_parts
  distinct <- unique(vapply(designs, paste, "", collapse = "\r"))
  df <- sum(vapply(strsplit(distinct, "\r", fixed = TRUE), length, 1L) - 1L) - (length(trts) - n_parts)
  class <- if (loops == 0L) "NO_CLOSED_LOOPS" else if (df == 0L) "MULTI_ARM_LOOPS_ONLY" else "CLOSED_LOOPS"
  degree <- vapply(trts, function(t) sum(vapply(keys, function(z) t %in% ends(z), logical(1))), 1)
  shape <- if (loops > 0L) "LOOPS" else if (length(trts) >= 3L && any(degree == length(trts) - 1L)) "STAR" else "CHAIN"
  centre <- if (identical(shape, "STAR")) trts[degree == length(trts) - 1L][[1]] else NA_character_
  # Evidence for every pair: indirect only (no study compares them), direct
  # only, or direct and indirect (mixed). Without loops between different
  # designs every directly compared pair is direct only. With such loops the
  # split is read from the engine's direct/indirect table after the run
  # (`split`: comparison "A:B", proportion_direct), so the labels agree with
  # the reported split; before the run those pairs are NA (not known yet).
  all_pairs <- if (length(trts) >= 2L) utils::combn(trts, 2L) else matrix(character(), 2L, 0L)
  evidence <- data.frame(treatment_1 = all_pairs[1, ], treatment_2 = all_pairs[2, ], stringsAsFactors = FALSE)
  evidence$direct_studies <- vapply(seq_len(nrow(evidence)), function(i)
    sum(vapply(study_pairs, function(p) pair_key(evidence$treatment_1[i], evidence$treatment_2[i]) %in% p, logical(1))), 1)
  prop <- if (is.null(split) || !nrow(split)) NULL else {
    k <- vapply(strsplit(as.character(split$comparison), ":", fixed = TRUE), function(z) paste(sort(trimws(z)), collapse = "\r"), "")
    stats::setNames(suppressWarnings(as.numeric(split$proportion_direct)), k) }
  evidence$evidence <- vapply(seq_len(nrow(evidence)), function(i) {
    if (evidence$direct_studies[i] == 0) return("INDIRECT_ONLY")
    if (!identical(class, "CLOSED_LOOPS")) return("DIRECT_ONLY")
    v <- if (is.null(prop)) NA_real_ else unname(prop[pair_key(evidence$treatment_1[i], evidence$treatment_2[i])])
    if (is.na(v)) NA_character_ else if (v < 1 - 1e-8) "MIXED" else "DIRECT_ONLY"
  }, "")
  list(class = class, shape = shape, centre = centre, loops = as.integer(loops), inconsistency_df = as.integer(df),
    treatments = length(trts), designs = length(distinct), direct_pairs = length(keys), evidence = evidence)
}
web_nma_evidence_label <- function(x) { v <- unname(c(MIXED = "Direct and indirect", DIRECT_ONLY = "Direct only",
  INDIRECT_ONLY = "Indirect only")[x]); v[is.na(v)] <- ""; v }
# The evidence type of each comparison with the reference (in the given order).
web_nma_evidence_vs <- function(geometry, treatments, reference) {
  e <- geometry$evidence
  if (!is.data.frame(e) || !nrow(e)) return(rep(NA_character_, length(treatments)))
  vapply(treatments, function(t) { h <- which((e$treatment_1 == t & e$treatment_2 == reference) | (e$treatment_2 == t & e$treatment_1 == reference))
    if (length(h) == 1L) e$evidence[[h]] else NA_character_ }, "", USE.NAMES = FALSE)
}
# One plain sentence for the screens.
web_nma_geometry_sentence <- function(g, after_run = FALSE) {
  switch(g$class,
    NO_CLOSED_LOOPS = paste0(if (identical(g$shape, "STAR")) sprintf("Star-shaped network: every study compares a treatment with %s. ", g$centre)
      else "The network has no closed loops. ",
      "Treatments that no study compares are compared only indirectly, so agreement between direct and indirect evidence (consistency) cannot be checked. ",
      "The results rely on the studies being similar enough to compare (transitivity)."),
    MULTI_ARM_LOOPS_ONLY = paste0("The only closed loops are inside studies with more than two arms, which cannot disagree with themselves, ",
      "so consistency cannot be checked. The results rely on the studies being similar enough to compare (transitivity)."),
    CLOSED_LOOPS = paste0("The network has closed loops formed by different studies, so direct and indirect evidence can be compared",
      if (after_run) "." else " (consistency is checked after the run)."))
}

# ---------------------------------------------------------------------------
# Service layer. Mirrors the pairwise analysis lineage (web/R/analysis.R):
# an immutable PLAN version needs explicit Human approval before the worker
# runs R/27N; the finished run becomes a RESULT version; the researcher's
# approval makes an APPROVED version. Kept in nma_versions so pairwise
# consumers (manuscript, Final QC, release) are not changed by NMA work.
web_nma_operations <- function() c(run_network_meta_analysis = "PLAN", build_nma_report = "APPROVED")
web_nma_hash <- function(x) digest::digest(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null",
  na = "null", dataframe = "rows", digits = NA)), algo = "sha256", serialize = FALSE)
web_nma_packet_path <- function(root) file.path(root, "config/generated/web_nma.json")
web_nma_read <- function(root) jsonlite::read_json(web_nma_packet_path(root), simplifyVector = FALSE)
web_nma_write <- function(root, x) { dir.create(dirname(web_nma_packet_path(root)), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(x, web_nma_packet_path(root), auto_unbox = TRUE, null = "null", pretty = TRUE, digits = NA) }
web_nma_rows <- function(x, fields) {
  # List of records (from JSON or a data frame) -> character data frame with exactly these fields.
  if (is.data.frame(x)) x <- lapply(seq_len(nrow(x)), function(i) as.list(x[i, , drop = FALSE]))
  web_assert(is.list(x) && length(x) > 0L && all(vapply(x, function(r) is.list(r) && all(fields %in% names(r)), logical(1))),
    "Some entries are incomplete. Reload the page and try again.")
  out <- as.data.frame(stats::setNames(lapply(fields, function(f) vapply(x, function(r) {
    v <- r[[f]]; if (is.null(v) || length(v) != 1L || is.na(v)) "" else as.character(v) }, character(1))), fields),
    stringsAsFactors = FALSE)
  out
}
web_nma_records <- function(d) lapply(seq_len(nrow(d)), function(i) as.list(d[i, , drop = FALSE]))
web_nma_one <- function(x, what, max = 4000L) web_assert(is.character(x) && length(x) == 1L && !is.na(x) &&
  nzchar(trimws(x)) && nchar(x) <= max, paste0("Enter ", what, "."))
web_nma_dataset <- function(c, group) {
  root <- c$version$root
  m <- web_c1_csv(file.path(root, "data/processed/meta_analysis_ready/meta_analysis_manifest.csv"))
  m <- m[m$analysis_group == group, , drop = FALSE]
  web_assert(nrow(m) == 1L, "Choose a result group from the approved study data.")
  path <- file.path("data/processed/meta_analysis_ready", basename(m$dataset_file))
  web_assert(path %in% names(c$version$manifest), "This result group is not part of the approved study data.")
  list(manifest = m, path = path, data = web_c1_csv(web_inside(file.path(root, path), root)))
}
web_nma_characteristics <- function(root) {
  p <- file.path(root, "data/processed/extraction/study_characteristics_agent.csv")
  if (file.exists(p)) web_c1_csv(p) else NULL
}

# Geometry of an analysed network from the engine tables kept in the version
# (hash-checked against the saved result), with its direct/indirect split.
web_nma_result_geometry <- function(root, result) {
  read <- function(name) { rel <- paste0("results/network_meta_analysis/tables/nma_", name, ".csv"); f <- file.path(root, rel)
    h <- result$output_hashes[[rel]]
    web_assert(file.exists(f) && (is.null(h) || identical(web_sha(f), h)), "Network analysis output failed integrity verification.")
    utils::read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, na.strings = "") }
  web_nma_geometry(web_nma_designs_from_studies(read("studies")), read("direct_indirect"))
}
web_nma_context <- function(con, settings, actor, project_id, version_id, current = FALSE) {
  v <- web_version_root(con, settings, actor, project_id, version_id)
  a <- web_query(con, "SELECT * FROM nma_versions WHERE project_id=?p AND version_id=?v", p = project_id, v = version_id)
  web_assert(nrow(a) == 1L, "Select a network analysis version of this project.")
  web_assert(file.exists(web_nma_packet_path(v$root)), "Network analysis lineage failed integrity verification.")
  x <- web_nma_read(v$root)
  web_assert(identical(x$nma_id, a$nma_id) && identical(x$stage, a$stage) && identical(web_nma_hash(x$plan), a$plan_sha256) &&
    identical(x$evidence_version, a$evidence_version_id), "Network analysis lineage failed integrity verification.")
  if (current) web_c1_current(con, project_id, a$evidence_version_id)
  list(version = v, row = a, packet = x)
}

web_nma_save <- function(con, settings, actor, project_id, parent_version, root, x, job_id = NULL) {
  p <- web_authorize(con, actor, project_id); web_nma_write(root, x)
  web_tx(con, function() {
    web_exec(con, "UPDATE projects SET title=title WHERE id=?p", p = project_id)
    web_c1_current(con, project_id, x$evidence_version)
    if (identical(x$stage, "RESULT") && !is.null(job_id)) {
      previous <- web_query(con, paste0("SELECT version_id FROM nma_versions WHERE project_id=?p ",
        "AND parent_version_id=?v AND source_job_id=?j AND stage='RESULT'"), p = project_id, v = parent_version, j = job_id)
      if (nrow(previous) == 1L) return(list(project_id = project_id, version_id = previous$version_id))
    }
    v <- web_import_project(con, settings, actor, p$workspace_id, root, configuration_only = TRUE, transaction = function(con, f) f())
    web_assert(v$project_id == project_id, "Network analysis project changed.")
    web_exec(con, "INSERT INTO nma_versions VALUES(?v,?p,?a,?parent,?e,?related,?stage,?hash,?job,?actor,?now)",
      v = v$version_id, p = project_id, a = x$nma_id, parent = parent_version, e = x$evidence_version,
      related = NA_character_, stage = x$stage, hash = web_nma_hash(x$plan), job = job_id %||b2% NA_character_,
      actor = actor, now = web_now())
    if (x$stage %in% c("PLAN", "RESULT")) {
      kind <- if (x$stage == "PLAN") "nma_plan" else "nma_results"
      op <- if (x$stage == "PLAN") "run_network_meta_analysis" else "finalize_nma_results"
      web_exec(con, "INSERT INTO gates(id,project_id,workspace_id,version_id,gate_type,required_operation,status,created_at) VALUES(?g,?p,?w,?v,?k,?op,'PENDING',?now)",
        g = web_id(), p = project_id, w = p$workspace_id, v = v$version_id, k = kind, op = op, now = web_now())
    }
    web_audit(con, p, paste0("NMA_", x$stage, "_SAVED"), v$version_id, actor,
      list(nma_id = x$nma_id, evidence = x$evidence_version, plan_sha256 = web_nma_hash(x$plan), job = job_id))
    v
  })
}

# What the network screens need from an approved study data version.
web_nma_catalog <- function(con, settings, actor, project_id, version_id) {
  c <- web_c1_evidence(con, settings, actor, project_id, version_id); root <- c$version$root
  m <- web_c1_csv(file.path(root, "data/processed/meta_analysis_ready/meta_analysis_manifest.csv"))
  m <- m[m$effect_measure %in% c("OR", "RR", "MD", "SMD", "HR"), , drop = FALSE]
  sc <- web_nma_characteristics(root)
  groups <- lapply(m$analysis_group, function(g) {
    s <- web_nma_dataset(c, g); d <- s$data
    keep <- intersect(c("outcome_row_id", "study_id", "screening_id", "outcome_name", "final_timepoint",
      "harmonized_analysis_window", "design_class", "meta_input_type", "final_effect_measure"), names(d))
    list(rows = d[keep], suggestions = web_nma_label_suggestions(d, sc))
  })
  names(groups) <- m$analysis_group
  versions <- web_query(con, paste("SELECT n.version_id,n.stage,v.version FROM nma_versions n JOIN project_versions v",
    "ON v.id=n.version_id WHERE n.project_id=?p AND n.evidence_version_id=?e ORDER BY v.version DESC"), p = project_id, e = version_id)
  list(groups = m, data = groups, evidence_version = version_id, versions = versions,
    characteristics = if (is.null(sc)) NULL else sc[intersect(c("screening_id", "study_design", "country",
      "analysis_population", "total_sample_size", "follow_up", "exposure_timing", "year"), names(sc))])
}

# Builds and checks a plan without saving it. Returns plain messages so the
# screens can show "what to fix" before anything is recorded.
web_nma_prepare <- function(c, spec) {
  web_assert(is.list(spec), "Complete the network analysis plan.")
  s <- web_nma_dataset(c, spec$group %||b2% "")
  ids <- unlist(spec$row_ids, use.names = FALSE)
  web_assert(is.character(ids) && length(ids) >= 2L && !anyNA(ids) && !anyDuplicated(ids), "Choose at least two data rows, each once.")
  web_assert(all(ids %in% s$data$outcome_row_id), "Some chosen rows are not in this result group.")
  d <- s$data[match(ids, s$data$outcome_row_id), , drop = FALSE]
  measure <- unique(d$final_effect_measure)
  web_assert(length(measure) == 1L && identical(measure, s$manifest$effect_measure),
    "The chosen rows use different effect measures. Reconcile them in the study data first.", "USER_ACTION_REQUIRED")
  ci <- spec$reported_ci_level
  if (any(d$meta_input_type == "reported_effect")) web_assert(is.numeric(ci) && length(ci) == 1L,
    "Some rows give a reported effect. State the confidence level of the reported intervals.")
  conv <- web_nma_convert(d, web_nma_rows(spec$labels, c("outcome_row_id", "intervention_label", "comparator_label")),
    measure, if (is.numeric(ci)) ci else NULL)
  list(source = s, rows = d, measure = measure, conv = conv)
}

web_nma_check <- function(con, settings, actor, project_id, version_id, spec) {
  c <- web_c1_evidence(con, settings, actor, project_id, version_id)
  p <- web_nma_prepare(c, spec)
  out <- list(issues = p$conv$issues, names = web_nma_arm_labels(p$conv), dictionary_problems = character(),
    network = NULL, effect_measure = p$measure)
  if (nrow(p$conv$issues) || is.null(spec$dictionary)) return(out)
  dict <- web_nma_rows(spec$dictionary, c("arm_label", "treatment", "rationale"))
  out$dictionary_problems <- web_nma_check_dictionary(dict, p$conv)
  if (length(out$dictionary_problems)) return(out)
  inputs <- tryCatch(web_nma_build_inputs(p$conv, dict), error = function(e) e)
  if (inherits(inputs, "error")) { out$dictionary_problems <- conditionMessage(inputs); return(out) }
  out$network <- web_nma_network(inputs)
  sc <- web_nma_characteristics(c$version$root)
  prov <- inputs$provenance
  out$similarity <- if (is.null(sc)) NULL else {
    cols <- intersect(c("study_design", "country", "analysis_population", "total_sample_size", "follow_up", "exposure_timing"), names(sc))
    st <- unique(prov[c("study_id", "screening_id")])
    by <- vapply(st$study_id, function(z) paste(sort(unique(prov$treatment[prov$study_id == z & prov$source == "arm"])), collapse = " vs "), character(1))
    k <- prov$source == "comparison"; if (any(k)) by[st$study_id %in% prov$study_id[k] & !nzchar(by)] <-
      vapply(st$study_id[st$study_id %in% prov$study_id[k] & !nzchar(by)], function(z) paste(unique(prov$treatment[prov$study_id == z & k]), collapse = "; "), character(1))
    cbind(data.frame(Comparison = by, Study = st$study_id, stringsAsFactors = FALSE),
      sc[match(st$screening_id, sc$screening_id), cols, drop = FALSE], row.names = NULL)
  }
  out
}

web_nma_plan <- function(con, settings, actor, project_id, version_id, spec) {
  c <- web_c1_evidence(con, settings, actor, project_id, version_id); root0 <- c$version$root
  fields <- c("group", "row_ids", "labels", "dictionary", "reference_treatment", "small_values", "method_tau",
    "method_rationale", "reported_ci_level", "transitivity", "transitivity_note", "exclusions", "rationale", "time_window")
  web_assert(is.list(spec) && all(setdiff(fields, c("reported_ci_level", "method_rationale", "time_window")) %in% names(spec)) &&
    all(names(spec) %in% fields) && !anyDuplicated(names(spec)), "Complete the displayed network analysis plan; extra fields are not allowed.")
  p <- web_nma_prepare(c, spec)
  web_assert(!nrow(p$conv$issues), paste(unique(p$conv$issues$message), collapse = " "), "USER_ACTION_REQUIRED")
  dict <- web_nma_rows(spec$dictionary, c("arm_label", "treatment", "rationale"))
  inputs <- web_nma_build_inputs(p$conv, dict)
  net <- web_nma_network(inputs)
  web_assert(length(net$treatments) >= 3L, "A network needs at least three treatments. With two treatments, use Meta-analysis.", "USER_ACTION_REQUIRED")
  web_assert(net$connected, paste0("Some treatments are not connected to the rest: ",
    paste(vapply(seq_along(net$parts), function(i) sprintf("(%d) %s", i, paste(net$parts[[i]], collapse = ", ")), character(1)), collapse = "; "),
    ". Analyse the parts separately or add a linking study."), "USER_ACTION_REQUIRED")
  web_assert(is.character(spec$reference_treatment) && length(spec$reference_treatment) == 1L &&
    spec$reference_treatment %in% net$treatments, "Choose the reference treatment from the network.")
  web_assert(identical(spec$small_values, "GOOD") || identical(spec$small_values, "BAD"),
    "Say whether lower values of the outcome are better or worse.")
  web_assert(is.character(spec$method_tau) && length(spec$method_tau) == 1L && spec$method_tau %in% c("REML", "DL", "ML"),
    "Choose how the between-study variance is estimated.")
  if (!identical(spec$method_tau, "REML")) web_nma_one(spec$method_rationale, "a reason for not using the standard method (REML)")
  else spec$method_rationale <- ""
  web_assert(spec$transitivity %in% c("SIMILAR", "SOME_CONCERNS"), "Record whether the studies are similar enough to compare indirectly.")
  web_nma_one(spec$transitivity_note, "what you checked when judging whether the studies are similar")
  web_nma_one(spec$rationale, "the reason for this analysis (for example the protocol section)")
  # Rows must be verified, included and risk-of-bias assessed, as for pairwise analysis.
  web_study_overlap_assert(con, project_id, c$packet, p$rows$screening_id)
  verified <- c$packet$tables$Target_Outcome_Verification
  rows <- lapply(p$rows$outcome_row_id, function(id) { hit <- Filter(function(a) identical(a$outcome_row_id, id), verified)
    web_assert(length(hit) == 1L, "Unknown extraction row."); hit[[1]] })
  web_assert(all(vapply(rows, function(a) !is.null(a$.verified_by) && a$verification_status %in% c("Verified", "Corrected") &&
    identical(a$human_include_in_planned_analysis, "Yes") && a$screening_id %in% unlist(c$packet$included_reports), logical(1))),
    "Use only included, independently verified extraction rows.")
  rob <- web_c1_csv(file.path(root0, "results/risk_of_bias/rob_final_combined.csv"))
  web_assert(all(p$rows$screening_id %in% rob$screening_id), "Some selected reports lack Human-reviewed risk of bias.")
  d <- p$rows
  # Studies often report different time points inside one prespecified window
  # (for example week 6 and week 8 for "6 to 8 weeks"). The researcher may
  # then name that window; each row keeps its own reported time point.
  reported_tp <- web_c1_analysis_timepoints(d)
  window <- trimws(as.character(spec$time_window %||b2% ""))
  web_assert(length(window) == 1L && !is.na(window) && nchar(window) <= 200L, "Keep the time window to 200 characters or fewer.")
  several_tp <- length(unique(reported_tp[!is.na(reported_tp) & nzchar(reported_tp)])) > 1L
  if (several_tp) web_assert(nzchar(window), paste0("The chosen rows report different time points (",
    paste(unique(reported_tp), collapse = ", "), "). Give the time window that covers them (for example 6 to 8 weeks), or choose rows with one time point."),
    "USER_ACTION_REQUIRED")
  for (k in c("outcome", if (!several_tp) "time point", "study design")) {
    values <- switch(k, outcome = d$outcome_name, "time point" = web_c1_analysis_timepoints(d), "study design" = d$design_class)
    web_assert(length(values) > 0L && all(!is.na(values) & nzchar(values)) && length(unique(values)) == 1L,
      paste0("The chosen rows differ in ", k, ". Choose rows with one ", k, ", or reconcile them in the study data."), "USER_ACTION_REQUIRED")
  }
  omitted <- setdiff(p$source$data$outcome_row_id, d$outcome_row_id)
  ex <- spec$exclusions
  web_assert(is.list(ex) && setequal(names(ex) %||b2% character(), omitted) && all(vapply(ex, function(a)
    is.character(a) && length(a) == 1L && !is.na(a) && nzchar(trimws(a)), logical(1))), "Give a reason for leaving out the unselected rows.")
  binary <- inputs$outcome_type == "BINARY"
  lab <- web_nma_rows(spec$labels, c("outcome_row_id", "intervention_label", "comparator_label"))
  plan <- list(group = spec$group, row_ids = as.list(d$outcome_row_id),
    labels = web_nma_records(lab[match(d$outcome_row_id, lab$outcome_row_id), , drop = FALSE]),
    dictionary = web_nma_records(dict), reference_treatment = spec$reference_treatment, small_values = spec$small_values,
    method_tau = spec$method_tau, method_rationale = spec$method_rationale,
    reported_ci_level = if (is.numeric(spec$reported_ci_level)) spec$reported_ci_level else NULL,
    confidence_level = 0.95, zero_event_increment = if (binary) 0.5 else NULL,
    transitivity = spec$transitivity, transitivity_note = spec$transitivity_note, exclusions = ex, rationale = spec$rationale,
    outcome = unique(d$outcome_name), timepoint = if (several_tp) window else unique(reported_tp), design = unique(d$design_class),
    reported_timepoints = if (several_tp) as.list(stats::setNames(reported_tp, d$outcome_row_id)) else NULL,
    outcome_type = inputs$outcome_type, effect_measure = inputs$effect_measure, treatments = as.list(net$treatments),
    study_ids = as.list(unique(d$study_id)), report_ids = as.list(d$screening_id),
    dataset_path = p$source$path, dataset_sha256 = web_sha(file.path(root0, p$source$path)), inputs_sha256 = web_nma_hash(inputs))
  x <- list(nma_id = web_id(), evidence_version = version_id, evidence_manifest_sha256 = web_c1_hash(c$version$manifest),
    stage = "PLAN", plan = plan, created_at = web_now(), actor = actor)
  root <- tempfile("nma-plan-", settings$data_root); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  web_copy_version(con, settings, actor, project_id, version_id, root)
  web_nma_save(con, settings, actor, project_id, version_id, root, x)
}

web_nma_guard <- function(con, settings, actor, project_id, version_id, operation) {
  if (!operation %in% names(web_nma_operations())) return(invisible(TRUE))
  c <- web_nma_context(con, settings, actor, project_id, version_id, TRUE)
  if (identical(operation, "build_nma_report")) {
    web_assert(c$packet$stage == "APPROVED", "Build the report from approved network results.", "USER_ACTION_REQUIRED")
    web_c1_evidence(con, settings, actor, project_id, c$packet$evidence_version)
    web_science_settings(settings); return(invisible(TRUE))
  }
  web_assert(c$packet$stage == "PLAN", "Run an approved network analysis plan, not a result.")
  g <- web_query(con, "SELECT id FROM gates WHERE project_id=?p AND version_id=?v AND gate_type='nma_plan' AND status='APPROVED'",
    p = project_id, v = version_id)
  web_assert(nrow(g) == 1L, "Approve this network analysis plan before running it.", "USER_ACTION_REQUIRED")
  evidence <- web_c1_evidence(con, settings, actor, project_id, c$packet$evidence_version)
  web_study_overlap_assert(con, project_id, evidence$packet, c$packet$plan$report_ids)
  web_science_settings(settings); invisible(TRUE)
}

web_nma_accept <- function(con, settings, actor, project_id, version_id, job_id) {
  c <- web_nma_context(con, settings, actor, project_id, version_id, TRUE)
  j <- web_scoped_job(con, actor, project_id, version_id, job_id, names(web_nma_operations()))
  web_assert(c$packet$stage == "PLAN" && j$state == "COMPLETE", "Save only a finished run of this exact plan.")
  old <- web_query(con, "SELECT version_id FROM nma_versions WHERE project_id=?p AND source_job_id=?j AND stage='RESULT'", p = project_id, j = job_id)
  if (nrow(old)) return(list(project_id = project_id, version_id = old$version_id))
  root <- tempfile("nma-result-", settings$data_root); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  web_copy_version(con, settings, actor, project_id, version_id, root); web_overlay_job(con, settings, actor, project_id, version_id, job_id, root)
  reg <- jsonlite::read_json(file.path(root, "results/web_nma/result.json"), simplifyVector = FALSE)
  web_assert(identical(reg$plan_sha256, web_nma_hash(c$packet$plan)) && identical(reg$evidence_version, c$packet$evidence_version) &&
    identical(reg$nma_id, c$packet$nma_id) && identical(reg$job_id, job_id) && identical(reg$project_version, version_id),
    "The result does not belong to this plan, study data or run.")
  for (p in names(reg$output_hashes)) web_assert(identical(web_sha(web_inside(file.path(root, p), root)), reg$output_hashes[[p]]),
    "An analysis output changed after the run.")
  x <- c$packet; x$stage <- "RESULT"; x$result <- reg; x$source_job <- job_id; x$source_plan_version <- version_id
  x$job_provenance <- web_parse(j$result_json)$provenance
  web_nma_save(con, settings, actor, project_id, version_id, root, x, job_id)
}

web_nma_certainty_ratings <- function() c("High", "Moderate", "Low", "Very low")
# Certainty of evidence per comparison with the reference: the researcher's
# judgment (v1 records it; no automatic rating). A reason is needed below High.
web_nma_check_certainty <- function(certainty, treatments) {
  web_assert(is.list(certainty) && length(certainty) == length(treatments) && all(vapply(certainty, function(z)
    is.list(z) && all(c("treatment", "rating", "reason") %in% names(z)), logical(1))),
    "Rate the certainty of evidence for every comparison with the reference treatment.")
  cert <- web_nma_rows(certainty, c("treatment", "rating", "reason"))
  web_assert(setequal(cert$treatment, treatments) && !anyDuplicated(cert$treatment),
    "Rate the certainty of evidence for every comparison with the reference treatment.")
  web_assert(all(cert$rating %in% web_nma_certainty_ratings()), "Choose High, Moderate, Low or Very low for each comparison.")
  need <- cert$rating != "High" & !nzchar(trimws(cert$reason))
  web_assert(!any(need), paste0("Give a reason for the certainty rating of: ", paste(cert$treatment[need], collapse = ", "), "."))
  web_assert(all(nchar(cert$reason) <= 1000L), "Keep each certainty reason to 1000 characters or fewer.")
  web_nma_records(cert[match(treatments, cert$treatment), , drop = FALSE])
}

web_nma_approve <- function(con, settings, actor, project_id, version_id, confirmed, rationale, certainty = NULL) {
  web_assert(isTRUE(confirmed) && is.character(rationale) && length(rationale) == 1L && !is.na(rationale) && nzchar(trimws(rationale)),
    "Confirm that you checked the network, the warnings and the results, and give a reason.")
  c <- web_nma_context(con, settings, actor, project_id, version_id, TRUE)
  web_assert(c$packet$stage == "RESULT", "Review a finished network analysis result.")
  web_assert(identical(c$packet$result$status, "PASS"), "A run that did not finish cannot be approved.")
  others <- vapply(c$packet$result$tables$estimates_vs_reference, function(z) as.character(z$treatment), "")
  certainty <- web_nma_check_certainty(certainty, others)
  g <- web_query(con, "SELECT id,status FROM gates WHERE project_id=?p AND version_id=?v AND gate_type='nma_results'", p = project_id, v = version_id)
  web_assert(nrow(g) == 1L && g$status %in% c("PENDING", "APPROVED"), "This result review was rejected or is unavailable.")
  root <- tempfile("nma-approved-", settings$data_root); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  web_copy_version(con, settings, actor, project_id, version_id, root)
  if (g$status == "PENDING") web_decide_gate(con, actor, project_id, g$id, "APPROVED", rationale)
  x <- c$packet; x$stage <- "APPROVED"
  x$result_review <- list(gate_id = g$id, actor = actor, rationale = rationale, at = web_now(), warnings_reviewed = TRUE,
    certainty = certainty)
  web_nma_save(con, settings, actor, project_id, version_id, root, x, x$source_job)
}

# The latest approval of the same network plan on the same evidence: a new run
# whose estimates are identical carries its certainty ratings forward as the
# proposed answer (Minimal Human Decisions); the researcher still approves.
web_nma_prior_review <- function(con, settings, actor, project_id, x) {
  rows <- web_query(con, paste("SELECT n.version_id FROM nma_versions n JOIN project_versions v ON v.id=n.version_id",
    "WHERE n.project_id=?p AND n.evidence_version_id=?e AND n.stage='APPROVED' ORDER BY v.version DESC"),
    p = project_id, e = x$evidence_version)
  for (id in rows$version_id) {
    y <- web_nma_context(con, settings, actor, project_id, id)$packet
    if (!identical(y$nma_id, x$nma_id) || !is.list(y$result_review)) next
    same <- identical(web_nma_hash(y$result$tables$estimates_vs_reference), web_nma_hash(x$result$tables$estimates_vs_reference))
    return(list(version_id = id, same_estimates = same, certainty = y$result_review$certainty,
      rationale = as.character(y$result_review$rationale %||b2% "")))
  }
  NULL
}
web_nma_view <- function(con, settings, actor, project_id, version_id) {
  c <- web_nma_context(con, settings, actor, project_id, version_id); x <- c$packet
  x$current <- tryCatch({ web_c1_current(con, project_id, x$evidence_version); TRUE }, error = function(e) FALSE)
  x$artifacts <- web_query(con, "SELECT id,logical_name,checksum FROM artifacts WHERE project_id=?p AND job_id=?j AND status='AVAILABLE'",
    p = project_id, j = x$source_job %||b2% "")
  x$geometry <- if (identical(x$result$status, "PASS")) tryCatch(web_nma_result_geometry(c$version$root, x$result), error = function(e) NULL)
  if (identical(x$stage, "RESULT") && identical(x$result$status, "PASS"))
    x$prior_review <- tryCatch(web_nma_prior_review(con, settings, actor, project_id, x), error = function(e) NULL)
  # The latest finished report built from this approved version.
  x$report <- NULL
  if (identical(x$stage, "APPROVED")) {
    j <- web_query(con, paste("SELECT id,created_at FROM jobs WHERE project_id=?p AND version_id=?v AND operation='build_nma_report'",
      "AND state='COMPLETE' ORDER BY created_at DESC LIMIT 1"), p = project_id, v = version_id)
    if (nrow(j)) x$report <- list(job_id = j$id, created_at = j$created_at,
      artifacts = web_query(con, "SELECT id,logical_name,checksum FROM artifacts WHERE project_id=?p AND job_id=?j AND status='AVAILABLE'",
        p = project_id, j = j$id))
  }
  x
}

# ---------------------------------------------------------------------------
# Network results in the main manuscript (plan §18, Phase 7.2).
# The manuscript reuses the approved network report: its Methods and Results
# text is the number-traced text of the report (only the table and figure
# labels are renumbered for the manuscript), its tables are built from the
# same frozen engine tables, and its figures are the engine figures. The AI
# writes only the Introduction and Discussion, as for pairwise reviews.

web_nma_manuscript_tables <- function() c("estimates_vs_reference", "league_table", "league_table_display",
  "network_structure", "treatments_and_ranking", "heterogeneity_consistency", "direct_indirect", "studies")
web_nma_manuscript_figures <- function() c(network = "nma_network_graph.png", forest = "nma_forest_vs_reference.png",
  direct = "nma_forest_direct.png")
# "Outcome (time point)", without repeating a time point the outcome name already states.
web_nma_manuscript_what <- function(plan) {
  o <- as.character(plan$outcome); t <- trimws(as.character(plan$timepoint))
  if (!length(t) || !nzchar(t[1]) || grepl(tolower(t[1]), tolower(o[1]), fixed = TRUE)) return(o[1])
  paste0(o[1], " (", t[1], ")")
}
web_nma_manuscript_label <- function(plan) paste0("Network meta-analysis: ", web_nma_manuscript_what(plan))

# Approved network versions of one evidence version: the latest approval of
# each analysis set, with the newest finished report (needed for the text).
web_nma_manuscript_catalog <- function(con, settings, actor, project_id, evidence_version) {
  empty <- data.frame(version_id = character(), version = integer(), label = character(), report_job_id = character(),
    ready = logical(), stringsAsFactors = FALSE)
  rows <- web_query(con, paste("SELECT n.version_id, v.version FROM nma_versions n JOIN project_versions v ON v.id=n.version_id",
    "WHERE n.project_id=?p AND n.evidence_version_id=?e AND n.stage='APPROVED' ORDER BY v.version"), p = project_id, e = evidence_version)
  if (!nrow(rows)) return(empty)
  packets <- lapply(rows$version_id, function(v) web_nma_context(con, settings, actor, project_id, v)$packet)
  key <- vapply(packets, function(x) paste(x$plan$group, x$plan$outcome, x$plan$timepoint, sep = "\r"), "")
  keep <- !duplicated(key, fromLast = TRUE)
  rows <- rows[keep, , drop = FALSE]; packets <- packets[keep]
  report <- vapply(rows$version_id, function(v) { j <- web_query(con, paste("SELECT id FROM jobs WHERE project_id=?p AND version_id=?v",
    "AND operation='build_nma_report' AND state='COMPLETE' ORDER BY created_at DESC LIMIT 1"), p = project_id, v = v)
    if (nrow(j)) j$id[[1]] else NA_character_ }, "")
  data.frame(version_id = rows$version_id, version = rows$version, label = vapply(packets, function(x) web_nma_manuscript_label(x$plan), ""),
    report_job_id = unname(report), ready = !is.na(report), stringsAsFactors = FALSE)
}

# Freezes the chosen networks into a manuscript PLAN root: engine tables and
# figures (hash-checked against the approved result) and the report text and
# checks (checksum-checked artifacts of the report job). Returns the records
# stored in source$networks.
web_nma_manuscript_freeze <- function(con, settings, actor, project_id, evidence_version, ids, root) {
  catalog <- web_nma_manuscript_catalog(con, settings, actor, project_id, evidence_version)
  web_assert(all(ids %in% catalog$version_id) && !anyDuplicated(ids), "Choose approved network analyses of this study data version.")
  missing <- catalog$label[catalog$version_id %in% ids & !catalog$ready]
  web_assert(!length(missing), paste0("Prepare the network report first (Network analysis, step 6): ", paste(missing, collapse = "; "), "."),
    "USER_ACTION_REQUIRED")
  out <- list()
  for (id in ids) {
    c <- web_nma_context(con, settings, actor, project_id, id, current = TRUE); x <- c$packet
    web_assert(identical(x$stage, "APPROVED") && identical(x$result$status, "PASS"), "Use approved network results.")
    dir <- file.path("config/generated/manuscript_nma", id)
    dir.create(file.path(root, dir), recursive = TRUE, showWarnings = FALSE)
    files <- list()
    copy <- function(rel, name) {
      from <- web_inside(file.path(c$version$root, rel), c$version$root)
      web_assert(file.exists(from) && identical(web_sha(from), x$result$output_hashes[[rel]]),
        "A network analysis output changed after it was approved.", "ARTIFACT_INTEGRITY_FAILED")
      dest <- file.path(dir, name)
      web_assert(isTRUE(file.copy(from, file.path(root, dest), overwrite = TRUE)), "Could not copy a network analysis output.", "SYSTEM_FAILED")
      files[[name]] <<- list(path = dest, sha256 = web_sha(file.path(root, dest)))
    }
    for (t in web_nma_manuscript_tables()) copy(paste0("results/network_meta_analysis/tables/nma_", t, ".csv"), paste0("nma_", t, ".csv"))
    for (f in web_nma_manuscript_figures()) { rel <- paste0("results/network_meta_analysis/figures/", f)
      # The study-level forest plot is absent in runs approved before it existed.
      if (f == "nma_forest_direct.png" && is.null(x$result$output_hashes[[rel]])) next
      copy(rel, f) }
    job <- catalog$report_job_id[catalog$version_id == id]
    arts <- web_query(con, "SELECT id,logical_name,checksum FROM artifacts WHERE project_id=?p AND job_id=?j AND status='AVAILABLE'",
      p = project_id, j = job)
    for (name in c("nma_report_text.md", "nma_report_checks.json", "nma_supplement.xlsx")) {
      a <- arts[arts$logical_name == name, , drop = FALSE]
      web_assert(nrow(a) == 1L, "The network report is incomplete. Prepare it again (Network analysis, step 6).", "USER_ACTION_REQUIRED")
      dest <- file.path(dir, name)
      web_download(con, settings, actor, project_id, a$id[[1]], file.path(root, dest))
      web_assert(identical(web_sha(file.path(root, dest)), a$checksum[[1]]), "A network report file failed its checksum.", "ARTIFACT_INTEGRITY_FAILED")
      files[[name]] <- list(path = dest, sha256 = a$checksum[[1]])
    }
    checks <- jsonlite::read_json(file.path(root, files[["nma_report_checks.json"]]$path), simplifyVector = FALSE)
    web_assert(identical(checks$text_sha256, files[["nma_report_text.md"]]$sha256) && identical(checks$numbers$status, "PASS") &&
      identical(checks$nma_id, x$nma_id) && !any(vapply(checks$qc_section6, function(q) identical(q$status, "FAIL"), logical(1))),
      "The network report did not pass its own checks. Prepare it again (Network analysis, step 6).", "USER_ACTION_REQUIRED")
    # Geometry of the analysed studies, for the statistical methods register.
    g <- web_nma_geometry(web_nma_designs_from_studies(utils::read.csv(file.path(root, files[["nma_studies.csv"]]$path),
      check.names = FALSE, stringsAsFactors = FALSE, na.strings = "")))
    out[[id]] <- list(version_id = id, nma_id = x$nma_id, label = web_nma_manuscript_label(x$plan), plan = x$plan,
      result = x$result[c("status", "R", "packages", "warnings")], result_review = x$result_review,
      report_job_id = job, files = files, geometry = list(class = g$class, loops = g$loops, inconsistency_df = g$inconsistency_df))
  }
  out
}

# Worker side: reads one frozen network (checksums verified again).
web_nma_manuscript_read <- function(root, n) {
  for (f in n$files) web_assert(identical(web_sha(web_inside(file.path(root, f$path), root)), f$sha256),
    "A frozen network file changed after the manuscript plan was saved.", "SOURCE_INTEGRITY_FAILED")
  path <- function(name) file.path(root, n$files[[name]]$path)
  tables <- stats::setNames(lapply(web_nma_manuscript_tables(), function(t) utils::read.csv(path(paste0("nma_", t, ".csv")),
    check.names = FALSE, stringsAsFactors = FALSE, na.strings = "")), web_nma_manuscript_tables())
  checks <- jsonlite::read_json(path("nma_report_checks.json"), simplifyVector = FALSE)
  text <- paste(vapply(checks$segments, function(s) as.character(s$text), ""), collapse = "")
  stored <- paste(readLines(path("nma_report_text.md"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  web_assert(identical(sub("\n+$", "", text), sub("\n+$", "", stored)), "The network report text differs from its traced parts.",
    "NUMERIC_CONSISTENCY_FAILED")
  list(record = n, tables = tables, checks = checks, packet = list(plan = n$plan, result = n$result, result_review = n$result_review),
    figure = function(k) path(web_nma_manuscript_figures()[[k]]), supplement = path("nma_supplement.xlsx"),
    has_figure = function(k) !is.null(n$files[[web_nma_manuscript_figures()[[k]]]]))
}

# Adds each network's tables and figures to the publication assets, numbered
# after the existing ones, and records the label map for its text.
web_nma_manuscript_assets <- function(assets, x, root, out, engine) {
  nets <- x$source$networks
  if (!length(nets)) return(assets)
  env <- new.env(parent = globalenv()); sys.source(file.path(engine, "web/adapter/nma_report.R"), env)
  blank <- tempfile("nma-display-"); dir.create(blank); on.exit(unlink(blank, recursive = TRUE), add = TRUE)
  assets$nma <- list()
  for (i in seq_along(nets)) {
    n <- web_nma_manuscript_read(root, nets[[i]]); p <- n$packet$plan
    d <- env$web_nma_report_display(n$packet, n$tables, blank)
    what <- web_nma_manuscript_what(p)
    t0 <- length(assets$tables); f0 <- length(assets$figures)
    add_table <- function(k, title, data, note = "") { assets$tables[[length(assets$tables) + 1L]] <<- list(
      title = sprintf("Table %d. %s: %s", t0 + k, title, what), data = data, note = note,
      origin = "Approved network meta-analysis (R/27N engine tables, checksum matched); no Web recalculation") }
    add_table(1L, "Treatments in the network", d$nodes)
    add_table(2L, paste("Network estimates against", p$reference_treatment, "with evidence type and certainty"), d$estimates)
    add_table(3L, "League table of all treatment pairs", d$league, d$notes$league)
    add_table(4L, "Heterogeneity and consistency of the network", d$hetero, d$notes$hetero)
    add_table(5L, "Treatment ranking by P-score (read with the estimates)", d$ranking)
    figs <- c(network = "Network of treatments (line thickness: number of studies)", forest = paste("Network estimates against", p$reference_treatment),
      direct = paste("Study data and estimates for each directly compared pair, treatment (1) versus treatment (2): study rows,",
        "then the direct and network estimates of the pair from the network model; studies with more than two arms appear in each of their pairs"))
    if (!n$has_figure("direct")) figs <- figs[names(figs) != "direct"]
    for (k in seq_along(figs)) {
      dest <- file.path(out, sprintf("network_%d_%s.png", i, names(figs)[k]))
      web_assert(isTRUE(file.copy(n$figure(names(figs)[k]), dest, overwrite = TRUE)), "Could not stage a network figure.", "DOCUMENT_GENERATION_FAILED")
      assets$figures[[length(assets$figures) + 1L]] <- list(title = sprintf("Figure %d. %s: %s", f0 + k, figs[[k]], what), path = dest,
        origin = "Approved network meta-analysis figure (R/27N, checksum matched)", network_version = nets[[i]]$version_id)
    }
    supp <- if (length(nets) == 1L) "network_supplement.xlsx" else sprintf("network_supplement_%d.xlsx", i)
    web_assert(isTRUE(file.copy(n$supplement, file.path(out, supp), overwrite = TRUE)), "Could not stage the network supplement.",
      "DOCUMENT_GENERATION_FAILED")
    labels <- c(stats::setNames(paste("Table", t0 + 1:5), paste("Table", 1:5)),
      stats::setNames(paste("Figure", f0 + seq_along(figs)), paste("Figure", seq_along(figs))),
      stats::setNames(if (length(nets) == 1L) paste0("Supplementary Table S", 1:6) else sprintf("Supplementary Table N%d-S%d", i, 1:6),
        paste0("Supplementary Table S", 1:6)))
    assets$nma[[nets[[i]]$version_id]] <- list(labels = as.list(labels), supplement = supp)
  }
  assets
}

# The report's Methods or Results text for the manuscript: the traced
# segments with only the cross-reference labels renumbered.
web_nma_manuscript_text <- function(root, n, labels, part = c("Methods", "Results")) {
  part <- match.arg(part); r <- web_nma_manuscript_read(root, n)
  seg <- vapply(r$checks$segments, function(s) { t <- as.character(s$text)
    if (identical(s$type, "ref")) { web_assert(!is.null(labels[[t]]), "A network report reference has no manuscript label.",
      "SOURCE_INTEGRITY_FAILED"); labels[[t]] } else t }, "")
  text <- paste(seg, collapse = "")
  m <- regexpr("## Results\n\n", text, fixed = TRUE)
  web_assert(startsWith(text, "## Methods\n\n") && m > 0L, "The network report text has no Methods and Results parts.", "SOURCE_INTEGRITY_FAILED")
  body <- if (part == "Methods") substr(text, nchar("## Methods\n\n") + 1L, m - 1L) else substring(text, m + nchar("## Results\n\n"))
  trimws(body)
}

# Numbers the AI may repeat in its prose: every traced number of the reports
# and the fixed significance threshold they state.
web_nma_manuscript_numbers <- function(root, x) {
  unlist(lapply(x$source$networks, function(n) { r <- web_nma_manuscript_read(root, n)
    # Name segments (plan wording, software versions, the 0.05 threshold, the
    # review team's certainty reasons) were checked against their approved
    # source by the report writer, so the numbers inside them are traced too.
    vapply(Filter(function(s) identical(s$type, "number") || identical(s$type, "name") && grepl("[0-9]", s$text), r$checks$segments),
      function(s) as.character(s$text), "") }), use.names = FALSE)
}

# One abstract sentence per network, built from the same tables and format as
# the report: the estimate of every treatment against the reference.
web_nma_manuscript_abstract <- function(root, x, engine) {
  nets <- x$source$networks
  if (!length(nets)) return(list(results = "", conclusion = ""))
  env <- new.env(parent = globalenv()); sys.source(file.path(engine, "web/adapter/nma_report.R"), env)
  res <- character(); con <- character()
  for (n0 in nets) {
    n <- web_nma_manuscript_read(root, n0); p <- n$packet$plan; e <- n$tables$estimates_vs_reference
    D <- env$web_nma_report_derived(n$tables); f <- function(v) env$web_nma_fmt(v, "est")
    est <- vapply(seq_len(nrow(e)), function(i) sprintf("%s %s %s (95%% CI %s to %s)", e$treatment[i], p$effect_measure,
      f(e$effect[i]), f(e$lower_ci[i]), f(e$upper_ci[i])), "")
    res <- c(res, sprintf("In the network meta-analysis of %s (%s studies, %s treatments), compared with %s: %s.", web_nma_manuscript_what(p),
      env$web_nma_fmt(D$studies_used, "count"), env$web_nma_fmt(D$treatments, "count"), p$reference_treatment, paste(est, collapse = "; ")))
    null <- if (p$effect_measure %in% c("OR", "RR", "HR")) 1 else 0
    lo <- suppressWarnings(as.numeric(e$lower_ci)); hi <- suppressWarnings(as.numeric(e$upper_ci))
    sig <- e$treatment[!is.na(lo) & !is.na(hi) & (lo > null | hi < null)]
    con <- c(con, paste0("In the network meta-analysis of ", p$outcome, ", ",
      if (length(sig)) paste0(web_c2_join(sig), " differed from ", p$reference_treatment,
        " with confidence intervals excluding no difference, and the other comparisons were inconclusive") else
        paste0("no treatment differed from ", p$reference_treatment, " with a confidence interval excluding no difference"),
      "; treatment rankings were uncertain and do not by themselves support a recommendation."))
  }
  list(results = paste(res, collapse = " "), conclusion = paste(con, collapse = " "))
}

# Extra drafting rules for the AI when a manuscript reports a network.
web_nma_manuscript_rules <- function() paste(
  "This review includes a network meta-analysis.",
  "Describe network estimates as comparisons between treatments using direct and indirect evidence; say 'indirect' where no study compared two treatments head to head.",
  "Never describe a treatment as the best, or recommend one, on the basis of its rank or P-score alone; rankings are uncertain.",
  "Do not call a P-score a probability of being best.",
  "Never write that the network was consistent: write only that no clear evidence of inconsistency was found, and only if the supplied Results say so.",
  "If the supplied Results say inconsistency could not be assessed, say that the indirect comparisons rest on the transitivity assumption.")

# Everything the drafting step needs from the frozen networks (worker side,
# after web_nma_manuscript_assets numbered the tables and figures).
web_nma_manuscript_parts <- function(root, x, engine, assets) {
  nets <- x$source$networks
  if (!length(nets)) return(NULL)
  one <- length(nets) == 1L
  methods <- results <- character()
  for (n in nets) {
    labels <- assets$nma[[n$version_id]]$labels
    web_assert(is.list(labels), "The network tables and figures were not numbered.", "DOCUMENT_GENERATION_FAILED")
    methods <- c(methods, paste0("### Network meta-analysis", if (!one) paste0(": ", web_nma_manuscript_what(n$plan)), "\n",
      web_nma_manuscript_text(root, n, labels, "Methods")))
    results <- c(results, paste0("### Network meta-analysis results", if (!one) paste0(": ", web_nma_manuscript_what(n$plan)), "\n",
      web_nma_manuscript_text(root, n, labels, "Results")))
  }
  list(methods = paste(methods, collapse = "\n\n"), results = paste(results, collapse = "\n\n"),
    abstract = web_nma_manuscript_abstract(root, x, engine), numbers = web_nma_manuscript_numbers(root, x),
    pairwise = length(x$source$analyses) > 0L)
}

# ---- Network facts for the R/40 evidence package (plan §18, Phase 7.3) --------
# The frozen, hash-checked network records of a manuscript become (1) fact
# lines appended to the R/38 Results factual blocks, which the pinned R/40
# numeric check reads as its source lines, and (2) a fact table for the network
# rules. Numbers use the report's own format, so text and facts agree exactly.
web_nma_dossier_facts <- function(root, x, engine) {
  nets <- x$source$networks
  if (!length(nets)) return(NULL)
  env <- new.env(parent = globalenv()); sys.source(file.path(engine, "web/adapter/nma_report.R"), env)
  f <- function(v, k = "est") env$web_nma_fmt(v, k)
  rows <- list(); lines <- c("## Network meta-analysis — approved network facts", "",
    "> Frozen from the approved network meta-analyses of this manuscript (R/27N engine tables and the number-traced network report; every file checksum-verified). Added by the Web toolkit after R/38.", "")
  fact <- function(net, kind, item, metric, value, text) rows[[length(rows) + 1L]] <<- data.frame(network_version = net,
    kind = kind, item = item, metric = metric, value = as.character(value), text = text, stringsAsFactors = FALSE)
  for (vid in names(nets)) {
    n <- web_nma_manuscript_read(root, nets[[vid]]); p <- n$packet$plan; t <- n$tables
    what <- web_nma_manuscript_what(p); m <- p$effect_measure; ref <- p$reference_treatment
    D <- env$web_nma_report_derived(t); g <- env$web_nma_report_geometry(t)
    hc <- t$heterogeneity_consistency[1, , drop = FALSE]; est <- t$estimates_vs_reference
    ev <- web_nma_evidence_label(web_nma_evidence_vs(g, est$treatment, ref))
    cert <- web_nma_rows(n$packet$result_review$certainty %||b2% list(), c("treatment", "rating", "reason"))
    add <- function(kind, item, metric, value, text) { fact(vid, kind, item, metric, value, text); lines <<- c(lines, paste0("- ", text)) }
    lines <- c(lines, paste0("### ", n$record$label), "")
    add("network", "network", "size", D$studies_used, sprintf("%s: %s studies, %s treatments, %s directly compared pairs; multi-arm studies: %s; participants in studies with arm counts: %s.",
      what, f(D$studies_used, "count"), f(D$treatments, "count"), f(D$direct_comparisons, "count"), f(D$multi_arm, "count"), f(D$participants, "count")))
    add("geometry", "network", "class", g$class, paste0("Network geometry (computed): ", web_nma_geometry_sentence(g, after_run = TRUE),
      sprintf(" Independent closed loops: %s; inconsistency degrees of freedom: %s.", f(g$loops, "count"), f(g$inconsistency_df, "count"))))
    add("plan", "network", "model", p$method_tau, sprintf("Model: frequentist random-effects network meta-analysis, %s (%s), reference treatment %s, %s. Outcome direction (Human decision): lower values are %s.",
      env$web_nma_measure_name(m), m, ref, env$web_nma_method_name(p$method_tau),
      c(GOOD = "better", BAD = "worse")[[as.character(p$small_values)]]))
    add("transitivity", "network", "judgement", p$transitivity, sprintf("Transitivity judgement (Human decision): %s. Note: %s",
      c(SIMILAR = "studies similar enough to compare", SOME_CONCERNS = "some concerns")[[p$transitivity]], as.character(p$transitivity_note)))
    for (i in seq_len(nrow(est))) {
      k <- match(est$treatment[i], cert$treatment)
      add("estimate", paste(est$treatment[i], "vs", ref), m, est$effect[i], sprintf("%s versus %s: %s %s (95%% CI %s to %s); %s; evidence: %s; certainty: %s%s.",
        est$treatment[i], ref, m, f(est$effect[i]), f(est$lower_ci[i]), f(est$upper_ci[i]), f(est$p_value[i], "p"), ev[i] %||b2% "",
        if (is.na(k)) "not rated" else cert$rating[k], if (!is.na(k) && nzchar(cert$reason[k])) paste0(" (", cert$reason[k], ")") else ""))
    }
    lg <- t$league_table
    for (i in seq_len(nrow(lg))) add("league", paste(lg$treatment_1[i], "vs", lg$treatment_2[i]), m, lg$effect[i],
      sprintf("League: %s versus %s: %s %s (95%% CI %s to %s).", lg$treatment_1[i], lg$treatment_2[i], m, f(lg$effect[i]), f(lg$lower_ci[i]), f(lg$upper_ci[i])))
    rk <- t$treatments_and_ranking
    for (i in seq_len(nrow(rk))) add("ranking", rk$treatment[i], "p_score", rk$p_score[i],
      sprintf("Ranking: %s P-score %s (rank %s of %s; a P-score is not a probability of being best).", rk$treatment[i], f(rk$p_score[i], "pscore"),
        f(rk$p_score_rank[i], "count"), f(nrow(rk), "count")))
    # Counts behind the treatment, comparison and study tables.
    for (i in seq_len(nrow(rk))) add("treatment", rk$treatment[i], "participants", rk$participants_from_arm_data[i],
      sprintf("Treatment %s: %s studies; participants from arm data %s.", rk$treatment[i], f(rk$studies[i], "count"), f(rk$participants_from_arm_data[i], "count")))
    ns <- t$network_structure
    for (i in seq_len(nrow(ns))) add("pair", paste(ns$treatment_1[i], "vs", ns$treatment_2[i]), "participants", ns$participants_from_arm_data[i],
      sprintf("Directly compared pair %s versus %s: %s studies; participants from arm data %s; studies without arm counts %s.", ns$treatment_1[i], ns$treatment_2[i],
        f(ns$direct_studies[i], "count"), f(ns$participants_from_arm_data[i], "count"), f(ns$studies_without_arm_counts[i], "count")))
    st <- t$studies
    for (i in seq_len(nrow(st))) add("study", st$study_id[i], "used", st$used[i],
      sprintf("Study %s: treatments %s; data %s; used in the network: %s%s.", st$study_id[i], st$treatments[i], st$data_source[i],
        if (toupper(as.character(st$used[i])) == "TRUE") "yes" else "no", if (nzchar(as.character(st$reason[i] %||b2% "")) && !is.na(st$reason[i])) paste0(" (", st$reason[i], ")") else ""))
    add("heterogeneity", "network", "tau2", hc$tau2, sprintf("Heterogeneity: tau² %s, tau %s, I² %s (95%% CI %s to %s); total Q %s with %s df, %s.",
      f(hc$tau2, "tau2"), f(hc$tau, "stat"), f(hc$i2, "percent"), f(hc$i2_lower, "percent"), f(hc$i2_upper, "percent"),
      f(hc$q_total, "stat"), f(hc$q_total_df, "count"), f(hc$q_total_p, "p")))
    if (identical(g$class, "CLOSED_LOOPS")) {
      add("consistency", "network", "design_by_treatment", hc$design_by_treatment_q, sprintf("Inconsistency (design-by-treatment, random effects): Q %s with %s df, %s; common-effect decomposition: within designs Q %s with %s df, %s; between designs Q %s with %s df, %s.",
        f(hc$design_by_treatment_q, "stat"), f(hc$design_by_treatment_df, "count"), f(hc$design_by_treatment_p, "p"),
        f(hc$q_within_designs, "stat"), f(hc$q_within_designs_df, "count"), f(hc$q_within_designs_p, "p"),
        f(hc$q_between_designs, "stat"), f(hc$q_between_designs_df, "count"), f(hc$q_between_designs_p, "p")))
      di <- t$direct_indirect; split <- is.finite(suppressWarnings(as.numeric(di$indirect_effect)))
      add("consistency", "network", "split_disagree", D$split_disagree, sprintf("Direct and indirect estimates were compared for %s comparisons and differed (P < 0.05) for %s.",
        f(D$split_comparisons, "count"), f(D$split_disagree, "count")))
      for (i in which(split)) add("split", di$comparison[i], m, di$difference_p[i], sprintf("Split %s: direct %s (95%% CI %s to %s), indirect %s (95%% CI %s to %s); difference %s.",
        di$comparison[i], f(di$direct_effect[i]), f(di$direct_lower_ci[i]), f(di$direct_upper_ci[i]),
        f(di$indirect_effect[i]), f(di$indirect_lower_ci[i]), f(di$indirect_upper_ci[i]), f(di$difference_p[i], "p")))
    } else add("consistency", "network", "not_assessable", "NOT_APPLICABLE",
      "Inconsistency could not be assessed: the network has no closed loops formed by different studies; the indirect comparisons rest on transitivity.")
    add("evidence", "network", "vs_reference", D$vs_mixed, sprintf("Comparisons with %s by evidence: %s direct and indirect, %s direct only, %s indirect only.",
      ref, f(D$vs_mixed, "count"), f(D$vs_direct, "count"), f(D$vs_indirect, "count")))
    # The report's own traced text, without its table and figure references.
    text <- paste(vapply(n$checks$segments, function(s) as.character(s$text), ""), collapse = "")
    body <- sub("^[\\s\\S]*?## Methods\n", "", text, perl = TRUE)
    body <- gsub(" ?\\((Supplementary )?(Tables?|Figures?) [^)]*\\)", "", body)
    body <- gsub("(Supplementary )?(Table|Figure) S?[0-9]+", "the network report", body)
    para <- trimws(unlist(strsplit(body, "\n+"))); para <- para[nzchar(para) & !startsWith(para, "#") & grepl("[0-9]", para)]
    lines <- c(lines, "", "Approved network report text (number-traced):", "", paste0("- ", para), "")
  }
  list(lines = lines, facts = do.call(rbind, rows))
}
