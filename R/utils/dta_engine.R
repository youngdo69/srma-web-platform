# ============================================================
# Diagnostic test accuracy (DTA) meta-analysis engine
# ============================================================
#
# One index test against one reference standard at one threshold.
# Each study gives a 2x2 table (TP, FP, FN, TN) settled by R/26.
#
# Primary model (Cochrane DTA Handbook 2.0, 2023): bivariate random-
# effects model with exact binomial within-study likelihood (GLMM; Chu
# and Cole 2006), logit sensitivity and logit specificity, correlated
# study random effects; lme4::glmer, Laplace approximation. No continuity
# correction is needed for zero cells.
#
# Sensitivity analysis: Reitsma et al. 2005 bivariate normal-
# approximation model (logit sensitivity and logit false-positive rate,
# unstructured random effects, REML; metafor::rma.mv). 0.5 is added to
# every cell of a study only when that study has a zero cell (as mada).
#
# Fallback, applied to each model separately: with 2 or 3 studies, or
# when the full model does not converge or reaches a boundary (|rho| of
# 0.99 or more, or a between-study variance of 0), the reduced model
# with uncorrelated random effects (rho fixed at 0) is used and the
# reason is reported.
#
# Intervals: 95% Wald confidence intervals on the logit scale; 95%
# prediction intervals for each margin as mu +/- 1.96 x sqrt(tau2 + SE2);
# DOR, LR+ and LR- with 95% CIs by the delta method from the joint model.
# Study-level sensitivity and specificity use exact (Clopper-Pearson)
# 95% CIs. I2 and P values are not reported.
# ============================================================

dta_z <- stats::qnorm(0.975)

dta_count_columns <- list(
  tp = c("final_true_positive", "true_positive"),
  fp = c("final_false_positive", "false_positive"),
  fn = c("final_false_negative", "false_negative"),
  tn = c("final_true_negative", "true_negative")
)

# Reads the settled 2x2 counts. Returns list(ok, data, reason).
dta_counts <- function(data, labels) {
  pick <- function(candidates) {
    col <- intersect(candidates, names(data))
    if (!length(col)) return(rep(NA_real_, nrow(data)))
    suppressWarnings(as.numeric(as.character(data[[col[[1]]]])))
  }
  d <- data.frame(
    study = as.character(labels),
    tp = pick(dta_count_columns$tp),
    fp = pick(dta_count_columns$fp),
    fn = pick(dta_count_columns$fn),
    tn = pick(dta_count_columns$tn),
    table_source = if ("dta_table_source" %in% names(data))
      as.character(data$dta_table_source) else NA_character_,
    stringsAsFactors = FALSE
  )
  counts <- as.matrix(d[, c("tp", "fp", "fn", "tn")])
  if (anyNA(counts)) {
    return(list(ok = FALSE, reason = "Every study needs all four 2x2 counts (TP, FP, FN, TN)."))
  }
  if (any(counts < 0) || any(abs(counts - round(counts)) > 1e-9)) {
    return(list(ok = FALSE, reason = "2x2 counts must be whole numbers of people (0 or more)."))
  }
  if (any(d$tp + d$fn == 0) || any(d$fp + d$tn == 0)) {
    return(list(ok = FALSE, reason = "Every study needs people with and people without the condition."))
  }
  list(ok = TRUE, data = d)
}

# Common result shape: mu = c(logit sensitivity, logit specificity),
# V = their covariance, tau2 = c(sensitivity, specificity), rho.
dta_result <- function(mu, V, tau2, rho, structure, label) {
  list(ok = TRUE, mu = unname(mu), V = unname(as.matrix(V)), tau2 = unname(tau2),
       rho = unname(rho), structure = structure, label = label)
}

dta_boundary <- function(tau2, rho) {
  any(!is.finite(tau2)) || min(tau2) < 1e-6 || (is.finite(rho) && abs(rho) >= 0.99)
}

dta_fit_glmm <- function(d, correlated = TRUE) {
  long <- rbind(
    data.frame(study = d$study, sens = 1, spec = 0, pos = d$tp, n = d$tp + d$fn),
    data.frame(study = d$study, sens = 0, spec = 1, pos = d$tn, n = d$tn + d$fp)
  )
  form <- if (correlated) {
    cbind(pos, n - pos) ~ 0 + sens + spec + (0 + sens + spec | study)
  } else {
    cbind(pos, n - pos) ~ 0 + sens + spec + (0 + sens + spec || study)
  }
  notes <- character()
  m <- tryCatch(
    withCallingHandlers(
      lme4::glmer(form, family = stats::binomial, data = long,
                  control = lme4::glmerControl(optimizer = "bobyqa")),
      warning = function(w) {
        notes <<- c(notes, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) {
        notes <<- c(notes, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    ),
    error = function(e) e
  )
  if (inherits(m, "error")) return(list(ok = FALSE, reason = conditionMessage(m)))
  conv <- m@optinfo$conv$lme4$messages
  vc <- lme4::VarCorr(m)
  if (correlated) {
    s <- vc$study
    tau2 <- c(s[1, 1], s[2, 2])
    rho <- attr(s, "correlation")[1, 2]
  } else {
    tau2 <- c(vc[[1]][1, 1], vc[[2]][1, 1])
    names(tau2) <- NULL
    rho <- 0
  }
  r <- dta_result(lme4::fixef(m)[c("sens", "spec")],
                  as.matrix(stats::vcov(m))[c("sens", "spec"), c("sens", "spec")],
                  tau2, rho, if (correlated) "full" else "reduced",
                  "Bivariate binomial GLMM")
  r$singular <- lme4::isSingular(m)
  r$converged <- !length(setdiff(conv, grep("singular", conv, value = TRUE)))
  r$notes <- unique(notes)
  r$model <- m
  r
}

dta_fit_reitsma <- function(d, correlated = TRUE) {
  zero <- d$tp == 0 | d$fp == 0 | d$fn == 0 | d$tn == 0
  cc <- ifelse(zero, 0.5, 0)
  tp <- d$tp + cc; fp <- d$fp + cc; fn <- d$fn + cc; tn <- d$tn + cc
  long <- rbind(
    data.frame(study = d$study, outcome = "fpr", yi = log(fp / tn), vi = 1 / fp + 1 / tn),
    data.frame(study = d$study, outcome = "sens", yi = log(tp / fn), vi = 1 / tp + 1 / fn)
  )
  m <- tryCatch(
    suppressWarnings(metafor::rma.mv(yi, vi, mods = ~ outcome - 1,
      random = ~ outcome | study, struct = if (correlated) "UN" else "DIAG",
      data = long, method = "REML")),
    error = function(e) e
  )
  if (inherits(m, "error")) return(list(ok = FALSE, reason = conditionMessage(m)))
  b <- stats::coef(m)
  V <- stats::vcov(m)
  # (logit sens, logit spec) = (b_sens, -b_fpr).
  A <- matrix(c(0, 1, -1, 0), 2, 2, byrow = TRUE)
  mu <- as.vector(A %*% b[c("outcomefpr", "outcomesens")])
  Vs <- A %*% V[c("outcomefpr", "outcomesens"), c("outcomefpr", "outcomesens")] %*% t(A)
  tau2 <- c(m$tau2[[2]], m$tau2[[1]])
  rho <- if (correlated) -m$rho else 0
  r <- dta_result(mu, Vs, tau2, rho, if (correlated) "full" else "reduced",
                  "Reitsma bivariate normal-approximation model")
  r$converged <- TRUE
  r$singular <- FALSE
  r$zero_cell_studies <- sum(zero)
  r$model <- m
  r
}

# Applies the fallback rule to one model family.
dta_fit_with_fallback <- function(d, fitter) {
  k <- nrow(d)
  if (k < 4L) {
    r <- fitter(d, correlated = FALSE)
    if (isTRUE(r$ok)) r$fallback_reason <- paste0(
      "Fewer than 4 studies (k = ", k, "): reduced model with uncorrelated random effects.")
    return(r)
  }
  full <- fitter(d, correlated = TRUE)
  why <- if (!isTRUE(full$ok)) {
    paste0("The full model could not be fitted (", full$reason, ")")
  } else if (!isTRUE(full$converged)) {
    "The full model did not converge"
  } else if (isTRUE(full$singular) || dta_boundary(full$tau2, full$rho)) {
    paste0("The full model reached a boundary (rho ", sprintf("%.2f", full$rho),
           ", between-study variances ", paste(sprintf("%.3f", full$tau2), collapse = " and "), ")")
  } else {
    NA_character_
  }
  if (is.na(why)) {
    full$fallback_reason <- NA_character_
    return(full)
  }
  r <- fitter(d, correlated = FALSE)
  if (isTRUE(r$ok)) r$fallback_reason <- paste0(why, ": reduced model with uncorrelated random effects.")
  r
}

# Pooled values, intervals and derived measures from one fit.
dta_summaries <- function(r) {
  a <- r$mu[[1]]; b <- r$mu[[2]]; V <- r$V
  se <- sqrt(diag(V))
  inv <- stats::plogis
  sens <- inv(a); spec <- inv(b)
  delta <- function(est, grad) {
    s <- sqrt(as.numeric(t(grad) %*% V %*% grad))
    c(est = exp(est), lower = exp(est - dta_z * s), upper = exp(est + dta_z * s))
  }
  list(
    sensitivity = c(est = sens, lower = inv(a - dta_z * se[[1]]), upper = inv(a + dta_z * se[[1]]),
      pred_lower = inv(a - dta_z * sqrt(r$tau2[[1]] + se[[1]]^2)),
      pred_upper = inv(a + dta_z * sqrt(r$tau2[[1]] + se[[1]]^2))),
    specificity = c(est = spec, lower = inv(b - dta_z * se[[2]]), upper = inv(b + dta_z * se[[2]]),
      pred_lower = inv(b - dta_z * sqrt(r$tau2[[2]] + se[[2]]^2)),
      pred_upper = inv(b + dta_z * sqrt(r$tau2[[2]] + se[[2]]^2))),
    dor = delta(a + b, c(1, 1)),
    lr_positive = delta(log(sens) - log(1 - spec), c(1 - sens, spec)),
    lr_negative = delta(log(1 - sens) - log(spec), c(-sens, -(1 - spec)))
  )
}

dta_study_table <- function(d) {
  cp <- function(x, n) {
    ci <- stats::binom.test(x, n)$conf.int
    c(x / n, ci[[1]], ci[[2]])
  }
  s <- t(mapply(cp, d$tp, d$tp + d$fn))
  p <- t(mapply(cp, d$tn, d$tn + d$fp))
  data.frame(
    study = d$study, tp = d$tp, fp = d$fp, fn = d$fn, tn = d$tn,
    diseased_n = d$tp + d$fn, non_diseased_n = d$fp + d$tn,
    sensitivity = s[, 1], sensitivity_lower = s[, 2], sensitivity_upper = s[, 3],
    specificity = p[, 1], specificity_lower = p[, 2], specificity_upper = p[, 3],
    table_source = d$table_source,
    stringsAsFactors = FALSE
  )
}

dta_model_name <- function(r) {
  paste0(r$label, if (identical(r$structure, "full"))
    " (correlated random effects)" else " (uncorrelated random effects)")
}

# Runs one DTA analysis group. Writes, in out_dir:
#   meta_analysis_summary.csv  two rows: sensitivity and specificity
#   dta_joint_summary.csv      one row: the joint model and derived measures
#   study_effects_used.csv     one row per study (2x2, study estimates)
#   model_output.txt           both fitted models
# Returns the two summary rows for the execution summary.
dta_run_group <- function(data, labels, group_name, role, dataset_file, out_dir) {
  base <- function(status, reason, k) tibble::tibble(
    analysis_group = group_name, meta_analysis_role = role, status = status,
    reason = reason, studies = k, effect_measure = "DTA",
    pooled_effect = NA_real_, lower_ci = NA_real_, upper_ci = NA_real_,
    p_value = NA_real_, tau2 = NA_real_, i2 = NA_real_, q = NA_real_,
    q_p_value = NA_real_, prediction_lower = NA_real_, prediction_upper = NA_real_,
    forest_plot = NA_character_)
  counts <- dta_counts(data, labels)
  if (!isTRUE(counts$ok)) return(base("FAIL", counts$reason, nrow(data)))
  d <- counts$data
  primary <- dta_fit_with_fallback(d, dta_fit_glmm)
  if (!isTRUE(primary$ok)) {
    return(base("FAIL", paste0("The bivariate model could not be fitted: ", primary$reason), nrow(d)))
  }
  sa_fit <- dta_fit_with_fallback(d, dta_fit_reitsma)
  p <- dta_summaries(primary)
  q <- if (isTRUE(sa_fit$ok)) dta_summaries(sa_fit) else NULL
  k <- nrow(d)
  component <- function(name, measure, est, tau2) tibble::tibble(
    analysis_group = group_name, meta_analysis_role = role, status = "PASS",
    reason = primary$fallback_reason, studies = k, effect_measure = measure,
    dta_pair = group_name, dta_component = name,
    model_name = dta_model_name(primary), tau2_method = "Maximum likelihood (Laplace)",
    inference_test = "Wald z", pooled_effect = est[["est"]],
    lower_ci = est[["lower"]], upper_ci = est[["upper"]], p_value = NA_real_,
    tau2 = tau2, i2 = NA_real_, q = NA_real_, q_df = NA_real_, q_p_value = NA_real_,
    prediction_lower = est[["pred_lower"]], prediction_upper = est[["pred_upper"]],
    effect_unit = "Proportion", dataset_file = dataset_file, forest_plot = NA_character_)
  rows <- dplyr::bind_rows(
    component("sensitivity", "SENS", p$sensitivity, primary$tau2[[1]]),
    component("specificity", "SPEC", p$specificity, primary$tau2[[2]]))
  readr::write_csv(rows, file.path(out_dir, "meta_analysis_summary.csv"), na = "")
  num <- function(x, name) if (is.null(x)) NA_real_ else unname(x[[name]])
  joint <- tibble::tibble(
    analysis_group = group_name, meta_analysis_role = role, studies = k,
    total_n = sum(d$tp + d$fp + d$fn + d$tn), diseased_n = sum(d$tp + d$fn),
    non_diseased_n = sum(d$fp + d$tn),
    rebuilt_tables = sum(d$table_source %in% "rebuilt_from_sensitivity_specificity"),
    completed_tables = sum(d$table_source %in% "completed_from_group_sizes"),
    zero_cell_studies = sum(d$tp == 0 | d$fp == 0 | d$fn == 0 | d$tn == 0),
    model_name = dta_model_name(primary), model_structure = primary$structure,
    fallback_reason = primary$fallback_reason,
    logit_sensitivity = primary$mu[[1]], logit_specificity = primary$mu[[2]],
    var_logit_sensitivity = primary$V[1, 1], var_logit_specificity = primary$V[2, 2],
    cov_logit = primary$V[1, 2],
    tau2_logit_sensitivity = primary$tau2[[1]], tau2_logit_specificity = primary$tau2[[2]],
    rho = primary$rho,
    sensitivity = p$sensitivity[["est"]], sensitivity_lower = p$sensitivity[["lower"]],
    sensitivity_upper = p$sensitivity[["upper"]],
    sensitivity_pred_lower = p$sensitivity[["pred_lower"]], sensitivity_pred_upper = p$sensitivity[["pred_upper"]],
    specificity = p$specificity[["est"]], specificity_lower = p$specificity[["lower"]],
    specificity_upper = p$specificity[["upper"]],
    specificity_pred_lower = p$specificity[["pred_lower"]], specificity_pred_upper = p$specificity[["pred_upper"]],
    dor = p$dor[["est"]], dor_lower = p$dor[["lower"]], dor_upper = p$dor[["upper"]],
    lr_positive = p$lr_positive[["est"]], lr_positive_lower = p$lr_positive[["lower"]],
    lr_positive_upper = p$lr_positive[["upper"]],
    lr_negative = p$lr_negative[["est"]], lr_negative_lower = p$lr_negative[["lower"]],
    lr_negative_upper = p$lr_negative[["upper"]],
    sa_model_name = if (isTRUE(sa_fit$ok)) dta_model_name(sa_fit) else NA_character_,
    sa_fallback_reason = if (isTRUE(sa_fit$ok)) sa_fit$fallback_reason else
      paste0("Not fitted: ", sa_fit$reason),
    sa_sensitivity = num(q$sensitivity, "est"), sa_sensitivity_lower = num(q$sensitivity, "lower"),
    sa_sensitivity_upper = num(q$sensitivity, "upper"),
    sa_specificity = num(q$specificity, "est"), sa_specificity_lower = num(q$specificity, "lower"),
    sa_specificity_upper = num(q$specificity, "upper"),
    sa_dor = num(q$dor, "est"), sa_dor_lower = num(q$dor, "lower"), sa_dor_upper = num(q$dor, "upper"),
    sa_tau2_logit_sensitivity = if (isTRUE(sa_fit$ok)) sa_fit$tau2[[1]] else NA_real_,
    sa_tau2_logit_specificity = if (isTRUE(sa_fit$ok)) sa_fit$tau2[[2]] else NA_real_,
    sa_rho = if (isTRUE(sa_fit$ok)) sa_fit$rho else NA_real_,
    sa_zero_cell_correction = if (isTRUE(sa_fit$ok))
      paste0("0.5 added to every cell of ", sa_fit$zero_cell_studies, " stud",
             if (sa_fit$zero_cell_studies == 1L) "y" else "ies", " with a zero cell") else NA_character_,
    dataset_file = dataset_file)
  readr::write_csv(joint, file.path(out_dir, "dta_joint_summary.csv"), na = "")
  readr::write_csv(dta_study_table(d), file.path(out_dir, "study_effects_used.csv"), na = "")
  utils::capture.output({
    cat("R/27 Diagnostic test accuracy model output\n\nAnalysis group: ", group_name,
        "\nPrimary model: ", dta_model_name(primary), "\n", sep = "")
    if (!is.na(primary$fallback_reason)) cat("Fallback: ", primary$fallback_reason, "\n", sep = "")
    if (length(primary$notes)) cat("Fitting notes: ", paste(primary$notes, collapse = "; "), "\n", sep = "")
    print(summary(primary$model))
    cat("\nSensitivity analysis: ", if (isTRUE(sa_fit$ok)) dta_model_name(sa_fit) else
      sa_fit$reason, "\n", sep = "")
    if (isTRUE(sa_fit$ok)) print(sa_fit$model)
  }, file = file.path(out_dir, "model_output.txt"))
  rows
}
