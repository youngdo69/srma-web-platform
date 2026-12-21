# ============================================================
# Universal SR-MA Agent Toolkit
# R/utils/publication_forest.R
#
# Publication forest plot shared by R/27 (main analyses) and R/29
# (author-directed additional analyses).
#
# Layout (meta::forest):
#   - study columns: events/total per arm (raw dichotomous),
#     mean/SD/total per arm (raw continuous), or the log effect and its
#     SE (reported effects or mixed inputs);
#   - effect, 95% CI, common-effect weight and random-effects weight;
#   - common-effect and random-effects pooled rows, prediction interval;
#   - heterogeneity line (I^2, tau^2, p for Cochran's Q).
#
# Scientific rule: this file NEVER produces reported numbers. The figure is
# drawn from the SAME study yi/sei that fed the canonical metafor model. The
# random-effects estimate, CI, tau^2, Q p-value and prediction interval drawn
# by meta are checked against the canonical model before any file is
# written, and the heterogeneity line uses the canonical I^2. On any
# mismatch or error the function returns FALSE and the caller keeps its own
# fallback plot.
# ============================================================

srma_forest_text <- function(x) {
  x <- trimws(gsub("[[:space:]]+", " ", as.character(x)))
  x[is.na(x)] <- ""
  x
}

srma_forest_short_label <- function(x, max_chars = 24L) {
  x <- srma_forest_text(x)
  if (length(x) != 1L || !nzchar(x) || nchar(x) > max_chars) return("")
  x
}

srma_forest_unique_value <- function(data, candidates) {
  if (is.null(data)) return("")
  for (col in candidates) {
    if (col %in% names(data)) {
      values <- unique(srma_forest_text(data[[col]]))
      values <- values[nzchar(values)]
      if (length(values) == 1L) return(values[[1]])
    }
  }
  ""
}

# Arm texts from the project configuration: an explicit short name (used
# as given) and the descriptive texts the short name is derived from.
srma_forest_config_arm <- function(config, arm) {
  node <- tryCatch(config$research_question[[arm]], error = function(e) NULL)
  out <- list(explicit = "", texts = character())
  if (is.null(node)) return(out)
  if (is.character(node)) {
    out$texts <- srma_forest_text(node[1])
    return(out)
  }
  if (is.list(node)) {
    for (field in c("short_name", "short_label", "abbreviation")) {
      value <- node[[field]]
      if (is.character(value) && length(value) >= 1L && nzchar(srma_forest_text(value[[1]]))) {
        out$explicit <- srma_forest_text(value[[1]])
        break
      }
    }
    texts <- character()
    for (field in c("display_name", "label", "description")) {
      value <- node[[field]]
      if (is.character(value) && length(value) >= 1L) texts <- c(texts, srma_forest_text(value[[1]]))
    }
    values <- unique(srma_forest_text(unlist(node$values)))
    texts <- c(texts, values[nzchar(values)])
    out$texts <- unique(texts[nzchar(texts)])
  }
  out
}

srma_forest_capitalize <- function(x) {
  paste0(toupper(substr(x, 1L, 1L)), substr(x, 2L, nchar(x)))
}

# Abbreviation-like tokens (TAVR, SGLT2, SGLT-2, ACEi, DOACs): 2-10
# characters, at least two capitals, and mostly capitals/digits.
srma_forest_acronyms <- function(text) {
  tokens <- regmatches(text, gregexpr("[A-Za-z0-9][A-Za-z0-9-]*[A-Za-z0-9]", text))[[1]]
  if (!length(tokens)) return(character())
  upper <- nchar(gsub("[^A-Z]", "", tokens))
  strong <- nchar(gsub("[^A-Z0-9]", "", tokens))
  letters_n <- nchar(gsub("[^A-Za-z0-9]", "", tokens))
  keep <- nchar(tokens) >= 2L & nchar(tokens) <= 10L & upper >= 2L & strong >= letters_n - 1L
  tokens[keep]
}

# Derive a short, non-misleading arm name from descriptive text:
#   comparator with control wording -> the single short option ("Placebo")
#     or "Control" when several options are listed;
#   abbreviation followed by "inhibitor(s)" -> abbreviation + "i" (SGLT2i);
#   abbreviation in parentheses, then any abbreviation (TAVR, SUAVR);
#   the whole text when it is already short.
# Returns "" when nothing short and faithful can be derived.
srma_forest_derive_label <- function(text, arm, max_chars = 24L) {
  text <- srma_forest_text(text)
  if (!nzchar(text)) return("")

  if (identical(arm, "comparator") && grepl(
    "\\b(placebo|usual care|standard care|standard of care|routine care|best supportive care|conventional|sham|control|no|none|without)\\b",
    text, ignore.case = TRUE
  )) {
    options <- trimws(strsplit(text, ",|;|\\bor\\b|\\band/or\\b|/", perl = TRUE)[[1]])
    options <- options[nzchar(options)]
    if (length(options) == 1L && nchar(options) <= max_chars) return(srma_forest_capitalize(options))
    return("Control")
  }

  inhibitor <- regmatches(
    text,
    regexpr("[A-Za-z0-9][A-Za-z0-9-]*[A-Za-z0-9]\\)?[ -]+inhibitor", text, ignore.case = TRUE)
  )
  if (length(inhibitor)) {
    token <- sub("\\)?[ -]+inhibitor$", "", inhibitor, ignore.case = TRUE)
    if (length(srma_forest_acronyms(token)) == 1L && nchar(token) < max_chars) return(paste0(token, "i"))
  }

  parenthetical <- regmatches(text, gregexpr("\\(([^()]+)\\)", text))[[1]]
  parenthetical <- gsub("^\\(|\\)$", "", parenthetical)
  parenthetical <- parenthetical[vapply(parenthetical, function(x) {
    identical(srma_forest_acronyms(x), x)
  }, logical(1))]
  if (length(parenthetical)) return(parenthetical[[1]])

  if (nchar(text) <= max_chars) return(srma_forest_capitalize(text))

  acronyms <- srma_forest_acronyms(text)
  if (length(acronyms)) return(acronyms[[1]])
  ""
}

# Short arm names for column and direction labels. Long names are never
# truncated (a cut name could mislead): an explicit short name, a dataset
# label, or a name derived from the configured description is used, else
# the generic label.
srma_forest_arm_labels <- function(config, data = NULL) {
  pick <- function(arm, columns, fallback) {
    cfg <- srma_forest_config_arm(config, arm)
    explicit <- srma_forest_short_label(cfg$explicit)
    if (nzchar(explicit)) return(explicit)
    for (value in c(srma_forest_unique_value(data, columns), cfg$texts)) {
      value <- srma_forest_short_label(srma_forest_derive_label(value, arm))
      if (nzchar(value)) return(value)
    }
    fallback
  }
  labels <- list(
    intervention = pick(
      "intervention",
      c("experimental_label", "treatment_label", "intervention_label"),
      "Intervention"
    ),
    comparator = pick(
      "comparator",
      c("control_label", "comparator_label"),
      "Comparator"
    )
  )
  # Two identical arm names would make the figure ambiguous.
  if (identical(tolower(labels$intervention), tolower(labels$comparator))) {
    labels <- list(intervention = "Intervention", comparator = "Comparator")
  }
  labels
}

srma_forest_numeric <- function(data, candidates) {
  for (col in candidates) {
    if (col %in% names(data)) {
      return(suppressWarnings(as.numeric(as.character(data[[col]]))))
    }
  }
  rep(NA_real_, nrow(data))
}

srma_forest_input_type <- function(data) {
  if (!"meta_input_type" %in% names(data)) return(rep("", nrow(data)))
  srma_forest_text(data$meta_input_type)
}

# Study-level columns shown left of the plot. Returns the extra data frame,
# the column names, their labels, which columns carry the arm headers and
# optional arm totals for the pooled rows.
srma_forest_study_columns <- function(data, measure) {
  type <- srma_forest_input_type(data)
  ratio <- measure %in% c("RR", "OR", "HR")

  # Single-group proportion: events and total of the one analysed group.
  if (nrow(data) > 0L && identical(measure, "PROP") && all(type == "raw_proportion")) {
    columns <- data.frame(
      fp_ev = srma_forest_numeric(data, c("final_intervention_events", "intervention_events")),
      fp_n = srma_forest_numeric(data, c("final_intervention_total", "intervention_total"))
    )
    if (all(is.finite(as.matrix(columns)))) {
      return(list(
        data = columns,
        n.e = NULL,
        n.c = NULL,
        leftcols = c("studlab", "fp_ev", "fp_n"),
        leftlabs = c("Study", "Events", "Total"),
        attach = NULL
      ))
    }
  }

  # Single-group mean: mean, SD and N of the one analysed group.
  if (nrow(data) > 0L && identical(measure, "MEAN") && all(type == "raw_single_mean")) {
    columns <- data.frame(
      fp_m = srma_forest_numeric(data, c("final_intervention_mean", "intervention_mean")),
      fp_sd = srma_forest_numeric(data, c("final_intervention_sd", "intervention_sd")),
      fp_n = srma_forest_numeric(data, c(
        "final_intervention_n", "intervention_n", "final_intervention_total", "intervention_total"
      ))
    )
    if (all(is.finite(as.matrix(columns)))) {
      return(list(
        data = columns,
        n.e = NULL,
        n.c = NULL,
        leftcols = c("studlab", "fp_m", "fp_sd", "fp_n"),
        leftlabs = c("Study", "Mean", "SD", "Total"),
        attach = NULL
      ))
    }
  }

  # Incidence rate: events and person-time of the one analysed group.
  if (nrow(data) > 0L && identical(measure, "IR") && all(type == "raw_incidence_rate")) {
    columns <- data.frame(
      fp_ev = srma_forest_numeric(data, c("final_intervention_events", "intervention_events")),
      fp_t = srma_forest_numeric(data, c("final_intervention_person_time", "intervention_person_time"))
    )
    if (all(is.finite(as.matrix(columns)))) {
      return(list(
        data = columns,
        n.e = NULL,
        n.c = NULL,
        leftcols = c("studlab", "fp_ev", "fp_t"),
        leftlabs = c("Study", "Events", {
          unit_col <- intersect(c("final_unit", "unit"), names(data))
          unit <- if (length(unit_col)) unique(srma_forest_text(data[[unit_col[[1]]]])) else character()
          unit <- unit[!is.na(unit) & nzchar(unit)]
          if (length(unit) == 1L) paste0(toupper(substr(unit, 1, 1)), substring(unit, 2)) else "Person-time"
        }),
        attach = NULL
      ))
    }
  }

  # Correlation: the coefficient and number of participants of each study.
  if (nrow(data) > 0L && identical(measure, "COR") && all(type == "raw_correlation")) {
    columns <- data.frame(
      fp_r = srma_forest_numeric(data, c("final_effect_estimate", "effect_estimate")),
      fp_n = srma_forest_numeric(data, c(
        "final_intervention_n", "intervention_n", "final_intervention_total", "intervention_total"
      ))
    )
    if (all(is.finite(as.matrix(columns)))) {
      return(list(
        data = columns[, "fp_n", drop = FALSE],
        n.e = NULL,
        n.c = NULL,
        leftcols = c("studlab", "fp_n"),
        leftlabs = c("Study", "Total"),
        attach = NULL
      ))
    }
  }

  if (nrow(data) > 0L && all(type == "raw_dichotomous")) {
    columns <- data.frame(
      fp_ev_e = srma_forest_numeric(data, c("final_intervention_events", "intervention_events")),
      fp_n_e = srma_forest_numeric(data, c("final_intervention_total", "intervention_total")),
      fp_ev_c = srma_forest_numeric(data, c("final_comparator_events", "comparator_events")),
      fp_n_c = srma_forest_numeric(data, c("final_comparator_total", "comparator_total"))
    )
    if (all(is.finite(as.matrix(columns)))) {
      return(list(
        data = columns[, c("fp_ev_e", "fp_ev_c"), drop = FALSE],
        n.e = columns$fp_n_e,
        n.c = columns$fp_n_c,
        leftcols = c("studlab", "fp_ev_e", "n.e", "fp_ev_c", "n.c"),
        leftlabs = c("Study", "Events", "Total", "Events", "Total"),
        attach = c("fp_ev_e", "fp_ev_c")
      ))
    }
  }

  if (nrow(data) > 0L && all(type %in% c("continuous", "raw_continuous"))) {
    columns <- data.frame(
      fp_m_e = srma_forest_numeric(data, c("final_intervention_mean", "intervention_mean")),
      fp_sd_e = srma_forest_numeric(data, c("final_intervention_sd", "intervention_sd")),
      fp_n_e = srma_forest_numeric(data, c(
        "final_intervention_total", "intervention_total", "final_intervention_n", "intervention_n"
      )),
      fp_m_c = srma_forest_numeric(data, c("final_comparator_mean", "comparator_mean")),
      fp_sd_c = srma_forest_numeric(data, c("final_comparator_sd", "comparator_sd")),
      fp_n_c = srma_forest_numeric(data, c(
        "final_comparator_total", "comparator_total", "final_comparator_n", "comparator_n"
      ))
    )
    if (all(is.finite(as.matrix(columns)))) {
      return(list(
        data = columns[, c("fp_m_e", "fp_sd_e", "fp_m_c", "fp_sd_c"), drop = FALSE],
        n.e = columns$fp_n_e,
        n.c = columns$fp_n_c,
        leftcols = c("studlab", "fp_m_e", "fp_sd_e", "n.e", "fp_m_c", "fp_sd_c", "n.c"),
        leftlabs = c("Study", "Mean", "SD", "Total", "Mean", "SD", "Total"),
        attach = c("fp_m_e", "fp_m_c")
      ))
    }
  }

  # Reported effects, mixed inputs or incomplete arm data: the analysed
  # (log) effect and its standard error.
  te_label <- if (ratio) paste0("log", measure) else if (identical(measure, "PROP")) "logit" else
    if (identical(measure, "IR")) "log rate" else if (identical(measure, "COR")) "Fisher's z" else measure
  list(
    data = NULL,
    n.e = NULL,
    n.c = NULL,
    leftcols = c("studlab", "TE", "seTE"),
    leftlabs = c("Study", te_label, paste0("SE(", te_label, ")")),
    attach = NULL
  )
}

srma_forest_close_enough <- function(a, b, tol = 1e-6) {
  a <- as.numeric(a)
  b <- as.numeric(b)
  length(a) == length(b) &&
    all((is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) <= tol * pmax(1, abs(b))))
}

# Draw the publication forest plot into every file in `files` (.pdf/.png).
# `model` is the canonical metafor::rma.uni fit (REML, Knapp-Hartung).
# Returns TRUE when every file was written, otherwise FALSE (nothing usable
# was written; the caller draws its fallback over the same paths).
srma_publication_forest <- function(
  yi,
  sei,
  study_labels,
  measure,
  data,
  model,
  files,
  title = "",
  arm_labels = list(intervention = "Intervention", comparator = "Comparator"),
  prediction = TRUE,
  effect_unit = ""
) {
  if (!requireNamespace("meta", quietly = TRUE)) return(FALSE)
  if (!measure %in% c("RR", "OR", "HR", "RD", "MD", "SMD", "PROP", "MEAN", "IR", "COR")) return(FALSE)
  proportion <- identical(measure, "PROP")
  # One group's proportion, mean, incidence rate or correlation: no
  # comparator and no common-effect row.
  single <- measure %in% c("PROP", "MEAN", "IR", "COR")
  correlation <- identical(measure, "COR")
  effect_unit <- trimws(as.character(if (is.null(effect_unit)) "" else effect_unit))
  if (length(effect_unit) != 1L || is.na(effect_unit)) effect_unit <- ""

  ok <- tryCatch({
    cols <- srma_forest_study_columns(data, measure)
    meta_data <- data.frame(fp_row = seq_along(yi))
    if (!is.null(cols$data)) meta_data <- cbind(meta_data, cols$data)

    m <- suppressWarnings(meta::metagen(
      TE = as.numeric(yi),
      seTE = as.numeric(sei),
      studlab = as.character(study_labels),
      n.e = cols$n.e,
      n.c = cols$n.c,
      data = meta_data,
      # PLOGIT / IRLN: meta back-transforms the logit or log rate for
      # display; MRAW is a single-group mean on its own scale; ZCOR
      # back-transforms Fisher's z to r.
      sm = switch(measure, PROP = "PLOGIT", MEAN = "MRAW", IR = "IRLN", COR = "ZCOR", measure),
      common = !single,
      random = TRUE,
      method.tau = "REML",
      method.random.ci = "HK",
      prediction = isTRUE(prediction),
      method.predict = "HK",
      label.e = if (single) "" else arm_labels$intervention,
      label.c = if (single) "" else arm_labels$comparator,
      label.left = if (single) "" else paste("Lower with", arm_labels$intervention),
      label.right = if (single) "" else paste("Higher with", arm_labels$intervention)
    ))

    canonical_pred <- if (isTRUE(prediction)) {
      tryCatch(stats::predict(model), error = function(e) NULL)
    } else {
      NULL
    }

    agree <- srma_forest_close_enough(m$TE.random, model$b[1]) &&
      srma_forest_close_enough(m$lower.random, model$ci.lb[1]) &&
      srma_forest_close_enough(m$upper.random, model$ci.ub[1]) &&
      srma_forest_close_enough(m$tau2, model$tau2, tol = 1e-5) &&
      srma_forest_close_enough(m$pval.Q, model$QEp) &&
      (!isTRUE(prediction) || (
        !is.null(canonical_pred) &&
          srma_forest_close_enough(m$lower.predict, canonical_pred$pi.lb[1]) &&
          srma_forest_close_enough(m$upper.predict, canonical_pred$pi.ub[1])
      ))
    if (!agree) stop("Publication forest values differ from the canonical model.", call. = FALSE)

    # meta derives I^2 from Q; the reported (canonical) I^2 is metafor's
    # tau^2-based value. Show the reported value.
    m$I2 <- as.numeric(model$I2) / 100
    m$lower.I2 <- NA_real_
    m$upper.I2 <- NA_real_

    k <- length(yi)
    measure_label <- c(
      RR = "Risk Ratio", OR = "Odds Ratio", HR = "Hazard Ratio",
      RD = "Risk Difference", MD = "Mean Difference", SMD = "Std. Mean Difference",
      PROP = "Proportion (%)",
      MEAN = trimws(paste0("Mean", if (nzchar(effect_unit)) paste0(" (", effect_unit, ")") else "")),
      IR = trimws(paste("Incidence rate", effect_unit)),
      COR = "Correlation coefficient (r)"
    )[[measure]]
    label_width <- max(nchar(c(as.character(study_labels), "Random effects model")))
    width_in <- min(16, max(10, 7.2 + 0.075 * label_width + 0.45 * (length(cols$leftcols) - 1L)))
    height_in <- 0.7 + 0.18 * (k + 11L) + if (nzchar(title)) 0.35 else 0

    title_space <- if (nzchar(title)) 0.35 else 0

    draw <- function() {
      grid::grid.newpage()
      # The forest body sits below a reserved title band.
      grid::pushViewport(grid::viewport(
        y = 0,
        height = grid::unit(1, "npc") - grid::unit(title_space, "inches"),
        just = "bottom"
      ))
      if (proportion) {
        meta::forest(
          m,
          leftcols = cols$leftcols,
          leftlabs = cols$leftlabs,
          rightcols = c("effect", "ci", "w.random"),
          rightlabs = c("Proportion (%)", "95%-CI", "Weight"),
          smlab = measure_label,
          pscale = 100,
          ref = NA,
          # Proportions start at 0%; the upper limit covers every interval.
          xlim = c(0, min(100, 10 * ceiling(100 * max(
            stats::plogis(c(m$upper, m$upper.predict)), na.rm = TRUE
          ) / 10))),
          addrows.below.overall = 2,
          text.random = "Random effects model",
          text.predict = "Prediction interval",
          col.square = "#F4A6B4",
          col.square.lines = "#E07A8E",
          col.diamond.random = "#2BB34A",
          col.diamond.lines = "black",
          col.predict = "#D62728",
          digits = 1,
          digits.tau2 = 4,
          digits.pval.Q = 4,
          print.I2 = TRUE,
          print.tau2 = TRUE,
          print.pval.Q = TRUE,
          print.I2.ci = FALSE,
          fontsize = 10,
          new = FALSE
        )
      } else if (single) {
        # Single-group mean, incidence rate (already per the reported
        # number of person-time units) or correlation. The axis covers
        # every interval on the reported scale; a rate axis starts at 0 and
        # a correlation axis includes r = 0 and stays within -1 to 1.
        back <- if (identical(measure, "IR")) exp else if (correlation) tanh else identity
        shown <- back(c(m$lower, m$upper, m$lower.random, m$upper.random,
          if (isTRUE(prediction)) c(m$lower.predict, m$upper.predict)))
        shown <- shown[is.finite(shown)]
        ticks <- if (correlation) {
          tk <- pretty(c(0, shown))
          tk[tk >= -1 & tk <= 1]
        } else {
          pretty(c(if (identical(measure, "IR")) 0 else min(shown), max(shown)))
        }
        meta::forest(
          m,
          leftcols = cols$leftcols,
          leftlabs = cols$leftlabs,
          rightcols = c("effect", "ci", "w.random"),
          rightlabs = c(if (identical(measure, "IR")) "Rate" else if (correlation) "r" else "Mean", "95%-CI", "Weight"),
          smlab = "",
          xlab = measure_label,
          xlim = range(ticks),
          at = ticks,
          ref = if (correlation) 0 else NA,
          addrows.below.overall = 3,
          text.random = "Random effects model",
          text.predict = "Prediction interval",
          col.square = "#F4A6B4",
          col.square.lines = "#E07A8E",
          col.diamond.random = "#2BB34A",
          col.diamond.lines = "black",
          col.predict = "#D62728",
          digits = 2,
          digits.tau2 = 4,
          digits.pval.Q = 4,
          print.I2 = TRUE,
          print.tau2 = TRUE,
          print.pval.Q = TRUE,
          print.I2.ci = FALSE,
          fontsize = 10,
          new = FALSE
        )
      } else meta::forest(
        m,
        leftcols = cols$leftcols,
        leftlabs = cols$leftlabs,
        label.e.attach = if (is.null(cols$attach)) NULL else cols$attach[[1]],
        label.c.attach = if (is.null(cols$attach)) NULL else cols$attach[[2]],
        rightcols = c("effect", "ci", "w.common", "w.random"),
        rightlabs = c(measure, "95%-CI", "Weight\n(common)", "Weight\n(random)"),
        smlab = measure_label,
        text.common = "Common effect model",
        text.random = "Random effects model",
        text.predict = "Prediction interval",
        col.square = "#F4A6B4",
        col.square.lines = "#E07A8E",
        col.diamond.common = "grey75",
        col.diamond.random = "#2BB34A",
        col.diamond.lines = "black",
        col.predict = "#D62728",
        digits = 3,
        digits.se = 3,
        digits.tau2 = 4,
        digits.pval.Q = 4,
        print.I2 = TRUE,
        print.tau2 = TRUE,
        print.pval.Q = TRUE,
        print.I2.ci = FALSE,
        fontsize = 10,
        new = FALSE
      )
      grid::popViewport()
      if (nzchar(title)) {
        grid::grid.text(
          title,
          y = grid::unit(1, "npc") - grid::unit(0.12, "inches"),
          just = c("center", "top"),
          gp = grid::gpar(fontsize = 12, fontface = "bold")
        )
      }
    }

    for (path in files) {
      if (grepl("[.]png$", path, ignore.case = TRUE)) {
        grDevices::png(path, width = width_in, height = height_in, units = "in", res = 300)
      } else {
        grDevices::pdf(path, width = width_in, height = height_in)
      }
      tryCatch(draw(), finally = grDevices::dev.off())
    }
    all(file.exists(files) & file.info(files)$size > 0)
  }, error = function(e) {
    message("Publication forest plot not drawn (fallback used): ", conditionMessage(e))
    FALSE
  })

  isTRUE(ok)
}
