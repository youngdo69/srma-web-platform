# NMA web layer (web/R/nma.R): two-arm analysis-ready rows become arms and
# comparisons without loss; problems are reported, never filled in; the
# treatment dictionary is checked. Synthetic data only.
test_library <- Sys.getenv("SRMA_WEB_LIBRARY", "web/.library")
if (dir.exists(test_library)) .libPaths(c(normalizePath(test_library), .libPaths()))
source("web/R/core.R")
source("web/R/nma.R")
source("web/tests/fixtures/nma_rows.R")
fails <- function(expr, pattern) {
  msg <- tryCatch({ force(expr); "" }, error = function(e) conditionMessage(e))
  if (!grepl(pattern, msg, fixed = TRUE)) stop("Expected \"", pattern, "\", got \"", msg, "\"")
}
has_issue <- function(conv, pattern) any(grepl(pattern, conv$issues$message, fixed = TRUE))

# 1. Two-arm study + three-arm study stored as two rows sharing its placebo arm.
d <- rbind(
  nma_row("r1", "s1", ie = "12", it = "100", ce = "20", ct = "101"),
  nma_row("r2", "s2", ie = "8", it = "50", ce = "15", ct = "0049"),
  nma_row("r3", "s2", ie = "9", it = "51", ce = "15", ct = "49"))
lab <- nma_labels(c("r1", "r2", "r3"), c("Drug A 10 mg", "Drug A 20 mg", "Drug B"), "Placebo")
conv <- web_nma_convert(d, lab, "OR")
stopifnot(!nrow(conv$issues), nrow(conv$arms) == 5, is.null(conv$contrasts), conv$outcome_type == "BINARY")
s2 <- conv$arms[conv$arms$study_id == "s2", ]
stopifnot(identical(sort(s2$arm_label), c("Drug A 20 mg", "Drug B", "Placebo")),
  s2$outcome_row_id[s2$arm_label == "Placebo"] == "r2; r3")
# Values are copied as verified (text kept), never recomputed.
stopifnot(identical(conv$arms$events[conv$arms$study_id == "s1"], c("12", "20")),
  identical(conv$arms$n[conv$arms$study_id == "s1"], c("100", "101")),
  conv$arms$source_location[conv$arms$study_id == "s1"][1] == "Table 2, row r1")

# 2. Problems are reported, not fixed.
x <- d; x$final_comparator_events[3] <- "16"
stopifnot(has_issue(web_nma_convert(x, lab, "OR"), "The arm \"Placebo\" has different numbers"))
x <- d; x$final_intervention_events[1] <- ""
cx <- web_nma_convert(x, lab, "OR")
stopifnot(has_issue(cx, "The intervention arm (Drug A 10 mg) is missing events"),
  !any(cx$arms$study_id == "s1"))   # neither arm of that row is used
stopifnot(has_issue(web_nma_convert(d, transform(lab, comparator_label = ifelse(outcome_row_id == "r1", "drug a 10 MG", comparator_label)), "OR"),
  "same name"))
stopifnot(has_issue(web_nma_convert(d, transform(lab, comparator_label = ifelse(outcome_row_id == "r3", "placebo", comparator_label)), "OR"),
  "spelled differently"))
stopifnot(has_issue(web_nma_convert(d, transform(lab, intervention_label = ifelse(outcome_row_id == "r1", "", intervention_label)), "OR"),
  "Name both arms"))
stopifnot(has_issue(web_nma_convert(d, lab, "MD"), "cannot be used for MD"))
fails(web_nma_convert(d, lab[1:2, ], "OR"), "Give arm names for exactly the selected rows")
fails(web_nma_convert(d, lab, "RD"), "Choose OR, RR, MD, SMD or HR")

# 3. Continuous rows use n, mean and SD.
dc <- rbind(nma_row("c1", "s1", "raw_continuous", im = "1.5", isd = "0.8", inn = "40", cm = "2.1", csd = "0.9", cn = "41"),
  nma_row("c2", "s2", "raw_continuous", im = "1.2", isd = "0.7", inn = "30", cm = "2.0", csd = "1.0", cn = "33"))
cc <- web_nma_convert(dc, nma_labels(c("c1", "c2"), c("A", "B"), "Placebo"), "MD")
stopifnot(!nrow(cc$issues), identical(names(cc$arms)[3:5], c("n", "mean", "sd")), identical(cc$arms$mean[1], "1.5"))

# 4. Reported effects: the measure must match and the interval level must be stated.
de <- rbind(nma_row("e1", "s7", "reported_effect", measure = "HR", est = "0.8", lo = "0.6", hi = "1.1"),
  nma_row("e2", "s8", "reported_effect", measure = "HR", est = "0.9", lo = "0.7", hi = "1.2"))
le <- nma_labels(c("e1", "e2"), c("A", "B"), "Placebo")
stopifnot(has_issue(web_nma_convert(de, le, "HR"), "State the confidence level"))
ce <- web_nma_convert(de, le, "HR", ci_level = 0.95)
stopifnot(!nrow(ce$issues), nrow(ce$contrasts) == 2, identical(ce$contrasts$effect, c("0.8", "0.9")))
stopifnot(has_issue(web_nma_convert(transform(de, final_effect_measure = "OR"), le, "HR", 0.95), "reports OR, not HR"))
mix <- rbind(d, nma_row("e3", "s1", "reported_effect", measure = "OR", est = "0.6", lo = "0.3", hi = "1.2"))
stopifnot(has_issue(web_nma_convert(mix, rbind(lab, nma_labels("e3", "Drug A 10 mg", "Placebo")), "OR", 0.95),
  "both arm numbers and reported effects"))

# 5. Suggested arm names come from study characteristics, with a note for multi-row studies.
sc <- data.frame(screening_id = c("rep-s1", "rep-s2"), intervention_or_exposure = c("Drug A", "Drug A or B"),
  comparator = c("Placebo", "Placebo"), stringsAsFactors = FALSE)
sg <- web_nma_label_suggestions(d, sc)
stopifnot(identical(sg$intervention_label, c("Drug A", "Drug A or B", "Drug A or B")),
  !nzchar(sg$note[1]), all(grepl("several comparisons", sg$note[2:3])))

# 6. Treatment dictionary: suggestions, checks and building the engine inputs.
dict <- web_nma_suggest_dictionary(conv)
stopifnot(identical(dict$arm_label, c("Drug A 10 mg", "Placebo", "Drug A 20 mg", "Drug B")), identical(dict$treatment, dict$arm_label))
stopifnot(!length(web_nma_check_dictionary(dict, conv)))
merge <- dict; merge$treatment[merge$arm_label %in% c("Drug A 10 mg", "Drug A 20 mg")] <- "Drug A"
stopifnot(any(grepl("Give a reason for grouping or renaming: Drug A 10 mg, Drug A 20 mg", web_nma_check_dictionary(merge, conv), fixed = TRUE)))
merge$rationale[merge$treatment == "Drug A"] <- "Doses judged similar (protocol section 4)."
stopifnot(!length(web_nma_check_dictionary(merge, conv)))
inp <- web_nma_build_inputs(conv, merge)
stopifnot(identical(inp$treatments, c("Drug A", "Drug B", "Placebo")), nrow(inp$arm_data) == 5,
  identical(names(inp$arm_data), c("study_id", "treatment", "n", "events")),
  identical(inp$provenance$reported_as[inp$provenance$study_id == "s1"], c("Drug A 10 mg", "Placebo")))
v <- merge; v$treatment[v$arm_label == "Drug B"] <- "drug a"; v$rationale[v$arm_label == "Drug B"] <- "x"
stopifnot(any(grepl("Use one spelling for each treatment", web_nma_check_dictionary(v, conv))))
stopifnot(any(grepl("Choose a treatment for: Drug B", web_nma_check_dictionary(merge[merge$arm_label != "Drug B", ], conv))))
same <- merge; same$treatment[same$arm_label == "Drug B"] <- "Drug A"; same$rationale[same$arm_label == "Drug B"] <- "Same class."
# A three-arm study whose arms collapse into one treatment is not silently pooled.
conv3 <- web_nma_convert(d[2:3, ], lab[2:3, ], "OR")
fails(web_nma_build_inputs(conv3, same[same$arm_label != "Drug A 10 mg", ]),
  "Study s2: the arms \"Drug A 20 mg\" and \"Drug B\" are all \"Drug A\" now")
fails(web_nma_build_inputs(cx, dict), "Resolve the data problems before building the network")

# 7. Writing the engine input folder.
root <- tempfile("nma-inputs-"); dir.create(root)
h <- web_nma_write_inputs(root, inp, list(analysis_id = "t", outcome = "Response", reference_treatment = "Placebo",
  small_values = "BAD", method_tau = "REML", confidence_level = .95, zero_event_increment = .5))
stopifnot(identical(sort(names(h)), sort(c("nma_spec.json", "nma_arm_data.csv", "nma_provenance.csv", "nma_treatment_dictionary.csv"))))
sp <- jsonlite::read_json(file.path(root, "data/processed/network_meta_ready/nma_spec.json"))
stopifnot(sp$outcome_type == "BINARY", sp$effect_measure == "OR")
fails(web_nma_write_inputs(root, inp, list(reference_treatment = "Drug C")), "Choose the reference treatment from the network")

cat("nma_arm_conversion: PASS\n")
