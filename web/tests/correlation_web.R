# Correlation coefficient (COR) in the Web evidence, analysis and manuscript
# steps: the PDF result kind, the suggested measure, the one-sample rules at
# harmonization, the verified-value summary, the GRADE start and the
# manuscript wording (no comparator, no P value, CI written with "to").
# Project-neutral fixtures; no scientific runtime.
source("web/load.R", encoding = "UTF-8")
env <- new.env(); sys.source("web/adapter/pdf_results.R", envir = env)
stopifnot("correlation" %in% env$web_pdf_result_kinds())

# The measure is suggested only when r and N exist.
row <- function(...) c(list(.row_id = "R1"), list(...))
g <- function(kind, src) list(result_kind = kind, reported_effect_measure = "", sources = list(src))
m <- web_b2_resolve_effect_measure(g("correlation", row(effect_estimate = "-0.32", intervention_n = "120")), "R1")
stopifnot(identical(m$measure, "COR"), identical(m$status, "ANALYSIS_CANDIDATE"))
none <- web_b2_resolve_effect_measure(g("correlation", row(effect_estimate = "-0.32")), "R1")
stopifnot(identical(none$measure, ""))

# Verified values read as r with the number of participants.
v <- function(...) c(list(verification_status = "Verified", .verified_by = "reviewer"), list(...))
stopifnot(identical(web_b2_verified_numerical_summary(v(human_verified_effect_measure = "COR",
  human_verified_effect_estimate = "-0.32", human_verified_intervention_n = "120")), "r = -0.32 (n=120)"))

# Harmonization keeps COR to correlation results and sets the data type.
ev <- paste(readLines("web/R/evidence.R", warn = FALSE), collapse = "\n")
stopifnot(grepl('if(identical(a$effect_measure,"COR"))row$data_type<-"correlation"', ev, fixed = TRUE),
  grepl('"PROP","MEAN","IR","COR"', ev, fixed = TRUE))
an <- paste(readLines("web/R/analysis.R", warn = FALSE), collapse = "\n")
stopifnot(grepl('"raw_incidence_rate","raw_correlation"', an, fixed = TRUE))
pc <- paste(readLines("web/R/protocol_certainty.R", warn = FALSE), collapse = "\n")
stopifnot(grepl('%in% c("PROP", "MEAN", "IR", "COR")', pc, fixed = TRUE))
d <- jsonlite::read_json("web/ui/i18n_ko.json")
stopifnot(!is.null(d$exact[["Correlation coefficient (r) between two measurements"]]),
  !is.null(d$exact[["Pooled correlation (r)"]]))

# Manuscript.
dash <- intToUtf8(8211L)
q <- list(population = "Adults with type 2 diabetes", intervention = "", comparator = "",
  outcomes = "correlation between serum vitamin D and HbA1c")
x <- list(source = list(route = "QUANTITATIVE", research_question = q,
  analyses = list(a1 = list(
    plan = list(role = "PRIMARY", outcome = "Correlation between serum vitamin D and HbA1c",
      timepoint = "Baseline", effect_measure = "COR"),
    result = list(summary = list(studies = 6L, effect_measure = "COR", pooled_effect = -0.2521,
      lower_ci = -0.3981, upper_ci = -0.0934, prediction_lower = -0.54, prediction_upper = 0.09,
      i2 = 61.9, tau2 = .0139, q = 13.2, q_df = 5L, effect_unit = "",
      model_name = "Random-effects", tau2_method = "REML", inference_test = "Knapp-Hartung"),
      study_effects = list(list(study_id = "S1"))))),
  certainty = list(entries = list(list(outcome = "Correlation between serum vitamin D and HbA1c",
    certainty = "Low")))))
stopifnot(web_c2_9b_single_group(x))
stopifnot(identical(web_c2_9b_quant_abstract(x), paste0(
  "For correlation between serum vitamin D and HbA1c (baseline; 6 studies), the pooled correlation coefficient was ",
  "-0.25 (95% CI -0.40 to -0.09); I", intToUtf8(178L), " 62%.")))
stopifnot(identical(web_c2_9b_quant_conclusion(x), paste0(
  "Conclusions: In the primary analysis, the pooled correlation coefficient between serum vitamin D and HbA1c was ",
  "-0.25 (95% CI -0.40 to -0.09) (low certainty of evidence).")))
stopifnot(identical(web_c2_9b_quant_methods_sentence(x), paste0(
  "Correlation coefficients were transformed to Fisher's z and pooled using random-effects models ",
  "(REML estimator; Knapp-Hartung confidence intervals) and back-transformed to r.")))
stopifnot(identical(web_c2_9b_rationale(x),
  "Among adults with type 2 diabetes, the review estimated the correlation between serum vitamin D and HbA1c."))
# An outcome that already names the coefficient takes no extra noun (pilot:
# "the correlation of within-study Pearson ... coefficient" read badly).
y <- x; y$source$research_question$outcomes <- "Within-study Pearson correlation coefficient (r) between salivary and serum ferritin"
stopifnot(identical(web_c2_9b_rationale(y), paste0("Among adults with type 2 diabetes, the review estimated the ",
  "within-study Pearson correlation coefficient (r) between salivary and serum ferritin.")))
# The Hoy tool is named as applied to each study's correlation estimate.
g <- list(analyses = x$source$analyses,
  evidence = list(tables = list(Overall_Review = list(list(rob_tool = "Hoy prevalence (2012)")))))
stopifnot(grepl("Hoy prevalence (2012), applied to the correlation estimate of each study;",
  web_c2_9b_rob_certainty_methods(g), fixed = TRUE))
ui <- paste(readLines("web/ui/protocol_certainty.R", warn = FALSE), collapse = "\n")
stopifnot(grepl("(prevalence, mean, incidence rate, correlation)", ui, fixed = TRUE))
# A bound inside (-1, 1) that rounds to +/-1 must not read as a perfect
# correlation (pilot: k=2 Knapp-Hartung upper limit 0.99986 printed "1.00").
stopifnot(identical(web_c2_cor_num(0.99986), "0.9999"), identical(web_c2_cor_num(-0.994576), "-0.99"),
  identical(web_c2_cor_num(0.9995), "0.9995"), identical(web_c2_cor_num(0.999996), ">0.9999"),
  identical(web_c2_cor_num(-0.999996), "<-0.9999"), identical(web_c2_cor_num(0.725378), "0.73"),
  identical(web_c2_cor_num(0.8423, digits = 3L), "0.842"), identical(web_c2_cor_num(1), "1.00"),
  identical(web_c2_cor_num(NA), "NR"))
w <- x$source$analyses$a1; w$result$summary[c("pooled_effect","lower_ci","upper_ci")] <- list(0.725378, -0.994576, 0.99986)
stopifnot(identical(web_c2_9b_single_est(w)[["value"]], "0.73 (95% CI -0.99 to 0.9999)"))
ui <- paste(readLines("web/ui/analysis.R", warn = FALSE), collapse = "\n")
stopifnot(grepl("web_c2_cor_num(x$result$summary[[k]],digits=3L)", ui, fixed = TRUE))
cat("correlation_web: PASS\n")
