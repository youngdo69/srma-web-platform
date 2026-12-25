# ============================================================
# Kaplan-Meier reconstruction (KM-IPD)
# ============================================================
#
# Rebuilds approximate individual participant data from a published
# Kaplan-Meier curve and its numbers-at-risk table, then estimates the
# hazard ratio between two groups. Called by R/26 after the researcher has
# verified the source-extracted inputs; never at extraction time.
#
# Method (PM decisions D1-D4, docs/KM_RECONSTRUCTION_PLAN.md):
# - Guyot P, Ades AE, Ouwens MJ, Welton NJ. Enhanced secondary analysis of
#   survival data: reconstructing the data from published Kaplan-Meier
#   survival curves. BMC Med Res Methodol 2012;12:9. Own implementation of
#   the published algorithm: censoring is spread evenly within each
#   numbers-at-risk interval and the events at each read point follow the
#   drop of the curve; the censoring is corrected until the reconstructed
#   number at risk matches the printed one. When the total number of events
#   is reported, the last interval is adjusted to match it.
# - Effect: Cox proportional hazards model (Efron ties) on the two
#   reconstructed groups; hazard ratio with Wald 95% CI. The Grambsch-
#   Therneau test of proportional hazards is reported as a note only.
# - Checks: largest gap between the rebuilt curve and the read points (the
#   left or right limit of the step, whichever is closer), the largest
#   difference in numbers at risk, and reconstructed vs reported events.
#   PASS: gap <= 0.03, numbers at risk within 1 and events within 1.
#   WARN: gap <= 0.06 (otherwise PASS limits not met). FAIL: gap > 0.06.
# - Deterministic: no random numbers are used.
#
# Input preparation (recorded in the notes):
# - y values given as percentages or as cumulative incidence are converted
#   to survival probabilities;
# - read points must lie within [0, 1] (a reading margin of 0.01 is
#   clipped); small reading noise that makes the curve rise is removed by
#   isotonic (pool-adjacent-violators) regression; a rise of more than 0.05
#   is refused as a reading error;
# - a curve that starts below 1 at time 0 (landmark curve) is rescaled to
#   start at 1 (conditional survival from the landmark);
# - a point is added at every printed risk-table time, carrying the curve
#   forward, so each risk-table interval holds at least one point;
# - risk-table times after the last read point, and times where nobody is
#   left at risk, are not used.
# ============================================================

km_pass_gap <- 0.03
km_warn_gap <- 0.06
km_max_rise <- 0.05
km_read_margin <- 0.01

km_input_error <- function(message) {
  stop(structure(class = c("km_input_error", "error", "condition"),
    list(message = message, call = NULL)))
}

km_y_scales <- c("survival_probability", "survival_percent",
  "cumulative_incidence_probability", "cumulative_incidence_percent")

# Read points -> survival probabilities, as printed (before any cleaning).
km_to_survival <- function(value, y_scale) {
  y_scale <- match.arg(y_scale, km_y_scales)
  value <- as.numeric(value)
  if (grepl("percent$", y_scale)) value <- value / 100
  if (grepl("^cumulative", y_scale)) value <- 1 - value
  value
}

km_check_points <- function(points, label) {
  if (!is.data.frame(points) || !all(c("time", "value") %in% names(points)))
    km_input_error(sprintf("%s: the read points need a time and a value column.", label))
  time <- suppressWarnings(as.numeric(points$time))
  value <- suppressWarnings(as.numeric(points$value))
  if (length(time) < 2L) km_input_error(sprintf("%s: at least two read points are needed.", label))
  if (anyNA(time) || anyNA(value)) km_input_error(sprintf("%s: every read point needs a number for time and value.", label))
  if (any(time < 0)) km_input_error(sprintf("%s: a read point has a negative time.", label))
  list(time = time, value = value)
}

km_check_risk <- function(risk, label) {
  if (!is.data.frame(risk) || !all(c("time", "n") %in% names(risk)))
    km_input_error(sprintf("%s: the numbers-at-risk table needs a time and an n column.", label))
  time <- suppressWarnings(as.numeric(risk$time))
  n <- suppressWarnings(as.numeric(risk$n))
  if (!length(time) || anyNA(time) || anyNA(n))
    km_input_error(sprintf("%s: every numbers-at-risk entry needs a time and a count.", label))
  if (any(n < 0) || any(abs(n - round(n)) > 1e-8))
    km_input_error(sprintf("%s: numbers at risk must be whole numbers of 0 or more.", label))
  ord <- order(time)
  time <- time[ord]
  n <- round(n[ord])
  if (anyDuplicated(time)) km_input_error(sprintf("%s: a time appears twice in the numbers-at-risk table.", label))
  if (abs(time[1]) > 1e-8) km_input_error(sprintf("%s: the numbers-at-risk table must start at time 0.", label))
  if (any(diff(n) > 0)) km_input_error(sprintf("%s: the numbers at risk increase over time.", label))
  if (n[1] < 1) km_input_error(sprintf("%s: nobody is at risk at time 0.", label))
  list(time = time, n = n)
}

# Pool-adjacent-violators for a non-increasing fit (equal weights).
km_nonincreasing <- function(y) {
  if (length(y) < 2L) return(y)
  -stats::isoreg(seq_along(y), -y)$yf
}

km_prepare_group <- function(points, risk, y_scale, label) {
  p <- km_check_points(points, label)
  r <- km_check_risk(risk, label)
  notes <- character()
  survival <- km_to_survival(p$value, y_scale)
  if (any(survival < -km_read_margin | survival > 1 + km_read_margin))
    km_input_error(sprintf("%s: a read point lies outside the 0 to 1 range of the curve.", label))
  survival <- pmin(1, pmax(0, survival))
  ord <- order(p$time, -survival)
  time <- p$time[ord]
  survival <- survival[ord]
  printed <- data.frame(time = time, survival = survival)
  fitted <- km_nonincreasing(survival)
  rise <- max(abs(fitted - survival))
  if (rise > km_max_rise)
    km_input_error(sprintf("%s: the curve rises by %.2f between read points; check the points.", label, rise))
  if (rise > 1e-12) {
    notes <- c(notes, sprintf("%s: %d read point(s) adjusted by up to %.3f so that the curve does not rise.",
      label, sum(abs(fitted - survival) > 1e-12), rise))
    survival <- fitted
  }
  if (time[1] > 1e-8) {
    time <- c(0, time)
    survival <- c(1, survival)
    notes <- c(notes, sprintf("%s: the curve was started at 1 at time 0.", label))
  } else if (survival[1] < 1 - 1e-8) {
    if (survival[1] <= 0) km_input_error(sprintf("%s: the curve starts at 0.", label))
    notes <- c(notes, sprintf("%s: the curve starts at %.3f; it was rescaled to start at 1 (landmark).", label, survival[1]))
    printed$survival <- printed$survival / survival[1]
    survival <- survival / survival[1]
  }
  keep <- r$n > 0 & r$time <= max(time)
  if (!keep[1]) km_input_error(sprintf("%s: nobody is at risk at time 0.", label))
  first_zero <- which(r$n == 0)
  if (length(first_zero)) keep <- keep & seq_along(keep) < first_zero[1]
  if (!all(keep)) notes <- c(notes, sprintf("%s: numbers-at-risk time(s) %s not used (after the last read point or nobody at risk).",
    label, paste(format(r$time[!keep]), collapse = ", ")))
  risk_time <- r$time[keep]
  risk_n <- r$n[keep]
  # A point at every risk-table time, carrying the curve forward.
  for (t in risk_time) {
    if (!any(abs(time - t) < 1e-10)) {
      before <- which(time < t)
      s <- if (length(before)) survival[max(before)] else 1
      at <- if (length(before)) max(before) else 0
      time <- append(time, t, after = at)
      survival <- append(survival, s, after = at)
    }
  }
  list(time = time, survival = survival, risk_time = risk_time, risk_n = risk_n,
    printed = printed, notes = notes, risk_all = r)
}

# Even spread of n censorings over (from, to), counted per read-point bin.
km_spread_censoring <- function(n, t_points, from, to) {
  bins <- length(t_points) - 1L
  counts <- integer(max(bins, 1L))
  if (n <= 0 || bins < 1L) return(counts[seq_len(max(bins, 0L))])
  cen_t <- from + seq_len(n) * (to - from) / (n + 1)
  idx <- findInterval(cen_t, t_points, rightmost.closed = TRUE, left.open = TRUE)
  idx <- pmin(pmax(idx, 1L), bins)
  tabulate(idx, nbins = bins)
}

km_guyot <- function(prep, total_events = NA_real_) {
  t_s <- prep$time
  s <- prep$survival
  n_t <- length(t_s)
  t_risk <- prep$risk_time
  n_risk <- prep$risk_n
  nint <- length(t_risk)
  lower <- vapply(t_risk, function(t) min(which(t_s >= t - 1e-10)), integer(1))
  upper <- c(if (nint > 1) lower[-1] - 1L, n_t)
  n_censor <- numeric(nint)
  n_hat <- rep(n_risk[1] + 1, n_t + 1)
  cen <- d <- numeric(n_t)
  km_hat <- rep(1, n_t)
  last_i <- rep(1L, nint)
  step <- function(k, last) {
    if (n_hat[k] > 0 && km_hat[last] > 0) {
      d[k] <<- max(0, round(n_hat[k] * (1 - s[k] / km_hat[last])))
      d[k] <<- min(d[k], n_hat[k])
      km_hat[k] <<- km_hat[last] * (1 - d[k] / n_hat[k])
    } else {
      d[k] <<- 0
      km_hat[k] <<- km_hat[last]
    }
    n_hat[k + 1] <<- n_hat[k] - d[k] - cen[k]
    if (n_hat[k + 1] < 0) {
      n_hat[k + 1] <<- 0
      cen[k] <<- n_hat[k] - d[k]
    }
    if (d[k] != 0) k else last
  }
  last <- 1L
  if (nint > 1) {
    for (i in seq_len(nint - 1)) {
      ratio <- if (s[lower[i]] > 0) s[lower[i + 1]] / s[lower[i]] else 0
      n_censor[i] <- round(n_risk[i] * ratio - n_risk[i + 1])
      guard <- 0L
      repeat {
        guard <- guard + 1L
        if (n_censor[i] <= 0) {
          cen[lower[i]:upper[i]] <- 0
          n_censor[i] <- 0
        } else {
          cen[lower[i]:upper[i]] <- km_spread_censoring(n_censor[i], t_s[lower[i]:lower[i + 1]],
            t_s[lower[i]], t_s[lower[i + 1]])
        }
        n_hat[lower[i]] <- n_risk[i]
        last <- last_i[i]
        for (k in lower[i]:upper[i]) {
          if (i == 1 && k == lower[i]) {
            d[k] <- 0
            km_hat[k] <- 1
            n_hat[k + 1] <- n_hat[k] - d[k] - cen[k]
          } else {
            last <- step(k, last)
          }
        }
        gap <- n_hat[lower[i + 1]] - n_risk[i + 1]
        if (!(gap > 0 || (gap < 0 && n_censor[i] > 0)) || guard > 1000L) break
        n_censor[i] <- n_censor[i] + gap
      }
      if (n_hat[lower[i + 1]] < n_risk[i + 1]) n_risk[i + 1] <- n_hat[lower[i + 1]]
      last_i[i + 1] <- last
    }
  }
  last_interval <- function(nc) {
    from <- lower[nint]
    to <- upper[nint]
    if (to > from) {
      cen[from:(to - 1)] <<- 0
      if (nc > 0) cen[from:(to - 1)] <<- km_spread_censoring(nc, t_s[from:to], t_s[from], t_s[to])
    }
    n_hat[from] <<- n_risk[nint]
    last <- last_i[nint]
    for (k in from:to) {
      if (nint == 1 && k == from) {
        d[k] <<- 0
        km_hat[k] <<- 1
        n_hat[k + 1] <<- n_hat[k] - cen[k]
      } else {
        last <- step(k, last)
      }
    }
  }
  if (nint > 1) {
    span <- t_s[upper[nint - 1]] - t_s[lower[1]]
    n_censor[nint] <- if (span > 0) min(round(sum(n_censor[seq_len(nint - 1)]) *
      (t_s[upper[nint]] - t_s[lower[nint]]) / span), n_risk[nint]) else 0
  }
  n_censor[nint] <- max(0, n_censor[nint])
  last_interval(n_censor[nint])
  if (!is.na(total_events)) {
    sum_before <- if (nint > 1) sum(d[seq_len(upper[nint - 1])]) else 0
    if (nint > 1 && sum_before >= total_events) {
      from <- lower[nint]
      to <- upper[nint]
      d[from:to] <- 0
      if (to > from) cen[from:(to - 1)] <- 0
      n_hat[(from + 1):(to + 1)] <- n_risk[nint]
    } else {
      guard <- 0L
      repeat {
        sum_d <- sum(d)
        if (!(sum_d > total_events || (sum_d < total_events && n_censor[nint] > 0)) || guard > 1000L) break
        guard <- guard + 1L
        n_censor[nint] <- max(0, min(n_censor[nint] + (sum_d - total_events), n_risk[nint]))
        last_interval(n_censor[nint])
      }
    }
  }
  # Individual data: events at the read times, censorings between them, the rest at the end.
  n0 <- prep$risk_n[1]
  times <- rep(t_s, d)
  events <- rep(1L, length(times))
  if (n_t > 1) {
    mid <- (t_s[-n_t] + t_s[-1]) / 2
    times <- c(times, rep(mid, cen[-n_t]))
    events <- c(events, rep(0L, sum(cen[-n_t])))
  }
  rest <- n0 - length(times)
  if (rest > 0) {
    times <- c(times, rep(t_s[n_t], rest))
    events <- c(events, rep(0L, rest))
  } else if (rest < 0) {
    keep <- seq_len(n0)
    times <- times[keep]
    events <- events[keep]
  }
  data.frame(time = times, event = events)
}

# Step function of a KM fit, right-continuous value and left limit at t.
km_step_values <- function(ipd, t) {
  fit <- survival::survfit(survival::Surv(time, event) ~ 1, data = ipd)
  ft <- fit$time
  fs <- fit$surv
  right <- vapply(t, function(x) { i <- which(ft <= x + 1e-10); if (length(i)) fs[max(i)] else 1 }, numeric(1))
  left <- vapply(t, function(x) { i <- which(ft < x - 1e-10); if (length(i)) fs[max(i)] else 1 }, numeric(1))
  list(right = right, left = left)
}

km_group_checks <- function(ipd, prep, total_events) {
  pts <- prep$printed
  sv <- km_step_values(ipd, pts$time)
  gap <- pmin(abs(pts$survival - sv$right), abs(pts$survival - sv$left))
  rt <- prep$risk_time
  at_risk <- vapply(rt, function(t) sum(ipd$time >= t - 1e-10), numeric(1))
  risk_diff <- at_risk - prep$risk_n
  events <- sum(ipd$event)
  list(max_gap = max(gap), gap_time = pts$time[which.max(gap)],
    risk = data.frame(time = rt, printed = prep$risk_n, rebuilt = at_risk),
    max_risk_diff = max(abs(risk_diff)), events = events,
    events_diff = if (is.na(total_events)) NA_real_ else events - total_events)
}

km_reconstruct_group <- function(points, risk, y_scale = "survival_probability", total_events = NA_real_, label = "Group") {
  total_events <- suppressWarnings(as.numeric(total_events))
  if (length(total_events) != 1L) total_events <- NA_real_
  prep <- km_prepare_group(points, risk, y_scale, label)
  if (!is.na(total_events) && (total_events < 0 || total_events > prep$risk_n[1]))
    km_input_error(sprintf("%s: the reported number of events is not between 0 and the number at risk at time 0.", label))
  ipd <- km_guyot(prep, total_events)
  checks <- km_group_checks(ipd, prep, total_events)
  list(label = label, ipd = ipd, checks = checks, notes = prep$notes, prep = prep)
}

km_status <- function(groups) {
  gap <- max(vapply(groups, function(g) g$checks$max_gap, numeric(1)))
  risk <- max(vapply(groups, function(g) g$checks$max_risk_diff, numeric(1)))
  ev <- vapply(groups, function(g) g$checks$events_diff, numeric(1))
  ev <- if (all(is.na(ev))) 0 else max(abs(ev), na.rm = TRUE)
  if (gap > km_warn_gap) "FAIL" else if (gap <= km_pass_gap && risk <= 1 && ev <= 1) "PASS" else "WARN"
}

# Two-group reconstruction and hazard ratio (experimental or factor-present vs comparator).
# Each group: list(points = data.frame(time, value), risk = data.frame(time, n), total_events = NA).
km_reconstruct_hr <- function(experimental, comparator, y_scale = "survival_probability",
                              labels = c("Experimental", "Comparator")) {
  if (!requireNamespace("survival", quietly = TRUE)) stop("The survival package is needed for KM reconstruction.")
  ge <- km_reconstruct_group(experimental$points, experimental$risk, y_scale, experimental$total_events %||% NA, labels[1])
  gc <- km_reconstruct_group(comparator$points, comparator$risk, y_scale, comparator$total_events %||% NA, labels[2])
  ipd <- rbind(cbind(ge$ipd, group = 1L), cbind(gc$ipd, group = 0L))
  if (sum(ipd$event) < 1L) km_input_error("No events were rebuilt from the curves, so a hazard ratio cannot be estimated.")
  fit <- survival::coxph(survival::Surv(time, event) ~ group, data = ipd, ties = "efron")
  beta <- unname(stats::coef(fit))
  se <- unname(sqrt(diag(stats::vcov(fit))))
  z <- stats::qnorm(0.975)
  ph <- tryCatch(survival::cox.zph(fit)$table["group", "p"], error = function(e) NA_real_)
  groups <- list(ge, gc)
  status <- km_status(groups)
  notes <- c(ge$notes, gc$notes)
  for (g in groups) {
    notes <- c(notes, sprintf("%s: largest gap between the rebuilt curve and the read points %.3f (time %s); numbers at risk differ by up to %d; %d events rebuilt%s.",
      g$label, g$checks$max_gap, format(g$checks$gap_time), as.integer(g$checks$max_risk_diff), as.integer(g$checks$events),
      if (is.na(g$checks$events_diff)) "" else sprintf(" (reported %d)", as.integer(g$checks$events - g$checks$events_diff))))
  }
  if (!is.na(ph)) notes <- c(notes, sprintf("Proportional hazards test (Grambsch-Therneau) P = %.3f%s.", ph,
    if (ph < 0.05) "; the hazards may not be proportional" else ""))
  list(status = status, hr = exp(beta), lower = exp(beta - z * se), upper = exp(beta + z * se),
    log_hr = beta, se = se, ph_p = unname(ph), method = "Guyot 2012 reconstruction; Cox model (Efron ties), Wald 95% CI",
    groups = list(experimental = ge, comparator = gc), ipd = ipd, notes = notes)
}

# ------------------------------------------------------------
# Text formats used by extraction, verification and R/26.
# Pairs are written "time,value; time,value; ..." (a semicolon or a line
# break between pairs; a comma, colon or space inside a pair), for example
# "0,1; 3,0.92; 6,0.85" for read points or "0,120; 6,98" for numbers at risk.
# ------------------------------------------------------------
km_parse_pairs <- function(text, label, what = "read points", value_name = "value") {
  raw <- trimws(paste(as.character(text), collapse = ";"))
  if (is.na(raw) || !nzchar(raw) || identical(raw, "NA"))
    km_input_error(sprintf("%s: the %s are missing.", label, what))
  parts <- trimws(unlist(strsplit(raw, "[;\n\r]+")))
  parts <- parts[nzchar(parts)]
  cells <- lapply(parts, function(x) {
    y <- trimws(unlist(strsplit(gsub("^[[(]+|[])]+$", "", x), "[,:[:space:]]+")))
    y[nzchar(y)]
  })
  bad <- which(vapply(cells, function(y) length(y) != 2L ||
    anyNA(suppressWarnings(as.numeric(sub("%$", "", y)))), logical(1)))
  if (length(bad))
    km_input_error(sprintf("%s: the %s could not be read at \"%s\"; write them as time,value; time,value.",
      label, what, parts[bad[1]]))
  out <- data.frame(time = vapply(cells, function(y) as.numeric(y[1]), numeric(1)),
    value = vapply(cells, function(y) as.numeric(sub("%$", "", y[2])), numeric(1)))
  names(out)[2] <- value_name
  out
}

km_format_pairs <- function(time, value) {
  paste(paste0(format(time, trim = TRUE, scientific = FALSE), ",",
    format(value, trim = TRUE, scientific = FALSE)), collapse = "; ")
}

# Free-text y-axis description -> one of km_y_scales. The values decide
# between a probability and a percentage when the text does not say.
km_normalize_y_scale <- function(text, values = numeric()) {
  y <- tolower(paste(as.character(text), collapse = " "))
  y[is.na(y)] <- ""
  cumulative <- grepl("cumulative|incidence|failure|event|mortality|death|1 ?- ?s", y)
  percent <- grepl("%|percent", y) || (!grepl("prob|proportion|fraction", y) &&
    length(values) && max(values, na.rm = TRUE) > 1.5)
  paste0(if (cumulative) "cumulative_incidence_" else "survival_", if (percent) "percent" else "probability")
}

# One verified outcome row -> hazard ratio. Fields are text as verified.
km_row_hr <- function(intervention_points, comparator_points, intervention_at_risk, comparator_at_risk,
                      y_scale = "", intervention_events = NA, comparator_events = NA,
                      labels = c("Intervention", "Comparator")) {
  pe <- km_parse_pairs(intervention_points, labels[1])
  pc <- km_parse_pairs(comparator_points, labels[2])
  re <- km_parse_pairs(intervention_at_risk, labels[1], "numbers at risk", "n")
  rc <- km_parse_pairs(comparator_at_risk, labels[2], "numbers at risk", "n")
  scale <- km_normalize_y_scale(y_scale, c(pe$value, pc$value))
  num <- function(x) { v <- suppressWarnings(as.numeric(gsub("[[:space:],]", "", as.character(x)))); if (length(v) == 1L) v else NA_real_ }
  out <- km_reconstruct_hr(list(points = pe, risk = re, total_events = num(intervention_events)),
    list(points = pc, risk = rc, total_events = num(comparator_events)), scale, labels)
  out$y_scale <- scale
  out
}

if (!exists("%||%", mode = "function")) `%||%` <- function(a, b) if (is.null(a)) b else a
