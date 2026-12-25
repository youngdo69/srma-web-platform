# Kaplan-Meier reconstruction engine (R/utils/km_reconstruction.R). Run with
# the scientific runtime. All data are simulated in this file; no published
# data are used. What is checked (docs/KM_RECONSTRUCTION_PLAN.md section 5):
# 1. Two exponential groups with a known hazard ratio: the curve corners and
#    the risk table are taken from the true Kaplan-Meier fit and rebuilt. The
#    log hazard ratio is within 0.05 of the one from the true data, the
#    numbers at risk match within 1, the curve gap is below 0.02 and the
#    status is PASS.
# 2. Robustness: readings rounded to 2 decimals, sparse points (one per axis
#    tick), cumulative incidence in %, a landmark curve that starts below 1,
#    and a reported total of events.
# 3. Refusals: a rising curve, a rising risk table, a risk table that does
#    not start at 0, and points outside the 0 to 1 range.
# 4. Determinism: two runs give identical results.
# 5. The status rule: a misread curve that the risk table contradicts is WARN or FAIL.
.libPaths(c(file.path(getwd(), "renv/library/windows/R-4.6/x86_64-w64-mingw32"), .libPaths()))
source("R/utils/km_reconstruction.R")
stopifnot(requireNamespace("survival", quietly = TRUE))
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
refused <- function(expr, pattern, msg) {
  m <- tryCatch({ force(expr); NA_character_ }, km_input_error = function(e) conditionMessage(e))
  ok(!is.na(m) && grepl(pattern, m), paste0(msg, " [", m, "]"))
}

simulate_group <- function(n, rate, seed) {
  set.seed(seed)
  t_event <- stats::rexp(n, rate)
  t_cens <- pmin(stats::runif(n, 4, 24), 15)
  data.frame(time = round(pmin(t_event, t_cens), 3), event = as.integer(t_event <= t_cens))
}
corners <- function(ipd) {
  fit <- survival::survfit(survival::Surv(time, event) ~ 1, data = ipd)
  ev <- fit$n.event > 0
  t <- fit$time[ev]
  s <- fit$surv[ev]
  before <- c(1, s[-length(s)])
  data.frame(time = c(0, rep(t, each = 2), max(ipd$time)), value = c(1, as.vector(rbind(before, s)), utils::tail(fit$surv, 1)))
}
risk_table <- function(ipd, times) data.frame(time = times, n = vapply(times, function(t) sum(ipd$time >= t), numeric(1)))
true_log_hr <- function(e, c) {
  d <- rbind(cbind(e, group = 1L), cbind(c, group = 0L))
  unname(stats::coef(survival::coxph(survival::Surv(time, event) ~ group, data = d, ties = "efron")))
}
ticks <- seq(0, 15, by = 3)

# 1. Main simulation
exp_ipd <- simulate_group(200, 0.06, 101)
com_ipd <- simulate_group(200, 0.10, 202)
truth <- true_log_hr(exp_ipd, com_ipd)
grp <- function(ipd, pts = corners(ipd), total = NA) list(points = pts, risk = risk_table(ipd, ticks), total_events = total)
res <- km_reconstruct_hr(grp(exp_ipd), grp(com_ipd))
cat(sprintf("true log HR %.4f, rebuilt %.4f (HR %.3f, %.3f-%.3f), status %s\n", truth, res$log_hr, res$hr, res$lower, res$upper, res$status))
ok(abs(res$log_hr - truth) < 0.05, "main: log HR within 0.05 of the true data")
ok(res$groups$experimental$checks$max_risk_diff <= 1 && res$groups$comparator$checks$max_risk_diff <= 1, "main: numbers at risk match within 1")
ok(max(res$groups$experimental$checks$max_gap, res$groups$comparator$checks$max_gap) < 0.02, "main: curve gap below 0.02")
ok(identical(res$status, "PASS"), "main: status PASS")
ok(nrow(res$groups$experimental$ipd) == 200 && nrow(res$groups$comparator$ipd) == 200, "main: group sizes kept")
ok(res$lower < res$hr && res$hr < res$upper && is.finite(res$se), "main: Wald interval around the estimate")
ok(any(grepl("Proportional hazards test", res$notes)), "main: proportional hazards note")

# 2. Robustness
rounded <- function(ipd) { p <- corners(ipd); p$value <- round(p$value, 2); p$time <- round(p$time, 1); p }
r2 <- km_reconstruct_hr(grp(exp_ipd, rounded(exp_ipd)), grp(com_ipd, rounded(com_ipd)))
cat(sprintf("rounded: %.4f status %s\n", r2$log_hr, r2$status))
ok(abs(r2$log_hr - truth) < 0.05 && r2$status != "FAIL", "rounded readings: log HR within 0.05, not FAIL")

sparse <- function(ipd) {
  fit <- survival::survfit(survival::Surv(time, event) ~ 1, data = ipd)
  t <- seq(0, 15, by = 1)
  data.frame(time = t, value = summary(fit, times = t, extend = TRUE)$surv)
}
r3 <- km_reconstruct_hr(grp(exp_ipd, sparse(exp_ipd)), grp(com_ipd, sparse(com_ipd)))
cat(sprintf("sparse: %.4f status %s\n", r3$log_hr, r3$status))
ok(abs(r3$log_hr - truth) < 0.1 && r3$status != "FAIL", "sparse points: log HR within 0.1, not FAIL")

cuminc <- function(ipd) { p <- corners(ipd); p$value <- 100 * (1 - p$value); p }
r4 <- km_reconstruct_hr(grp(exp_ipd, cuminc(exp_ipd)), grp(com_ipd, cuminc(com_ipd)), y_scale = "cumulative_incidence_percent")
ok(abs(r4$log_hr - res$log_hr) < 1e-9, "cumulative incidence in %: same result as the survival input")

landmark <- function(ipd) { p <- corners(ipd); p$value <- 0.9 * p$value; p }
r5 <- km_reconstruct_hr(grp(exp_ipd, landmark(exp_ipd)), grp(com_ipd, landmark(com_ipd)))
ok(abs(r5$log_hr - truth) < 0.05 && any(grepl("landmark", r5$notes)), "landmark curve starting at 0.9: rescaled and noted")

r6 <- km_reconstruct_hr(grp(exp_ipd, total = sum(exp_ipd$event)), grp(com_ipd, total = sum(com_ipd$event)))
ok(abs(r6$groups$experimental$checks$events_diff) <= 1 && abs(r6$groups$comparator$checks$events_diff) <= 1, "reported total events: matched within 1")
ok(abs(r6$log_hr - truth) < 0.05, "reported total events: log HR within 0.05")

noisy <- corners(exp_ipd)
noisy$value[10] <- noisy$value[10] + 0.01
r7 <- km_reconstruct_group(noisy, risk_table(exp_ipd, ticks), label = "Noisy")
ok(any(grepl("adjusted by up to", r7$notes)), "small rise from reading noise: smoothed and noted")

# 3. Refusals
bad <- corners(exp_ipd); mid <- which.min(abs(bad$value - 0.6)); bad$value[mid] <- bad$value[mid] + 0.2
refused(km_reconstruct_group(bad, risk_table(exp_ipd, ticks)), "rises", "a rising curve is refused")
rt <- risk_table(exp_ipd, ticks); rt$n[3] <- rt$n[2] + 5
refused(km_reconstruct_group(corners(exp_ipd), rt), "increase", "a rising risk table is refused")
rt0 <- risk_table(exp_ipd, ticks)[-1, ]
refused(km_reconstruct_group(corners(exp_ipd), rt0), "start at time 0", "a risk table without time 0 is refused")
out <- corners(exp_ipd); out$value[5] <- 1.2
refused(km_reconstruct_group(out, risk_table(exp_ipd, ticks)), "outside", "a point above 1 is refused")
refused(km_reconstruct_group(corners(exp_ipd), risk_table(exp_ipd, ticks), total_events = 500), "events", "impossible total events are refused")
refused(km_reconstruct_group(data.frame(time = 0, value = 1), risk_table(exp_ipd, ticks)), "two read points", "a single point is refused")

# 4. Determinism
again <- km_reconstruct_hr(grp(exp_ipd), grp(com_ipd))
ok(identical(again$ipd, res$ipd) && identical(again$log_hr, res$log_hr), "two runs give identical results")

# 5. Status rule on a misread curve that the risk table contradicts: the
# experimental read points are lowered by 0.25 after time 6 while the risk
# table stays as printed, so more events are read than the censoring can
# absorb. (A small misreading that the censoring can absorb is not detectable
# from the numbers; the overlay with the PDF figure is the guard for that.)
mis <- corners(exp_ipd)
mis$value[mis$time > 6] <- pmax(0, mis$value[mis$time > 6] - 0.25)
r8 <- km_reconstruct_hr(grp(exp_ipd, mis), grp(com_ipd))
cat(sprintf("misread: status %s, gap %.3f, risk diff %d\n", r8$status, r8$groups$experimental$checks$max_gap, as.integer(r8$groups$experimental$checks$max_risk_diff)))
ok(r8$status %in% c("WARN", "FAIL"), "a misread curve is not PASS")
cat("km_engine: all checks passed\n")
