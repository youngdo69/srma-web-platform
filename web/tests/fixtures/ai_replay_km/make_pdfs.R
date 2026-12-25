# Writes the four synthetic PDFs of the Kaplan-Meier replay fixture and the
# simulated individual data behind the SYN_K1 figure.
#   Rscript web/tests/fixtures/ai_replay_km/make_pdfs.R web/tests/fixtures/ai_replay_km
# SYN_K1 shows overall survival only as a Kaplan-Meier curve with numbers at
# risk (no hazard ratio): R/26 rebuilds it. SYN_K2 reports an unadjusted
# hazard ratio in the text. SYN_K3 (cross-sectional) and SYN_K4 (randomised
# trial without SYN-1) are not eligible. All data are simulated here; the
# true individual data of SYN_K1 are saved as k1_truth.csv for the test.
# Regenerating changes the PDF bytes, so the AI recordings must then be
# re-recorded (b2_ai_replay_km --live --update).
out <- commandArgs(TRUE)[[1]]
dir.create(file.path(out, "pdfs"), recursive = TRUE, showWarnings = FALSE)
note <- "SYNTHETIC TEST DOCUMENT - fictional study created to test review software; not real data."
text_page <- function(lines) {
  graphics::plot.new(); graphics::par(mar = c(0, 0, 0, 0)); graphics::plot.window(c(0, 1), c(0, 1))
  y <- 0.97
  for (l in lines) {
    graphics::text(0.04, y, l, adj = c(0, 1), cex = if (startsWith(l, "#")) 1.15 else 0.82,
                   font = if (startsWith(l, "#")) 2 else 1)
    y <- y - 0.028
  }
}
one_page <- function(file, lines) {
  grDevices::pdf(file, width = 8.27, height = 11.69, title = "Synthetic test report")
  text_page(lines); grDevices::dev.off()
}

# SYN_K1: simulated cohort, months of follow-up, high versus low SYN-1.
set.seed(20261225)
sim <- function(n, rate) {
  te <- stats::rexp(n, rate); tc <- pmin(stats::runif(n, 12, 48), 36)
  data.frame(time = round(pmin(te, tc), 2), event = as.integer(te <= tc))
}
high <- sim(150, 0.030); low <- sim(150, 0.017)
truth <- rbind(cbind(high, group = "high"), cbind(low, group = "low"))
utils::write.csv(truth, file.path(out, "k1_truth.csv"), row.names = FALSE)
fit_h <- survival::survfit(survival::Surv(time, event) ~ 1, data = high)
fit_l <- survival::survfit(survival::Surv(time, event) ~ 1, data = low)
ticks <- seq(0, 36, 6)
at_risk <- function(d) vapply(ticks, function(t) sum(d$time >= t), numeric(1))

grDevices::pdf(file.path(out, "pdfs", "SYN_K1.pdf"), width = 8.27, height = 11.69, title = "Synthetic test report")
text_page(c(note, "",
 "# Preoperative plasma SYN-1 and long-term survival",
 "# after major abdominal surgery",
 "F. Curvewright. Journal of Synthetic Surgery 2021; 9: 101-109.",
 "", "# Methods",
 "Design: retrospective cohort of 300 consecutive adults who had major abdominal surgery.",
 "Plasma SYN-1 was measured the day before surgery; 150 patients had a high level (above the",
 "median) and 150 a low level. Patients were followed for up to 36 months after surgery.",
 "The outcome was death from any cause. Survival was estimated with the Kaplan-Meier method.",
 "", "# Results",
 sprintf("During follow-up, %d patients with high SYN-1 and %d with low SYN-1 died.", sum(high$event), sum(low$event)),
 "Overall survival by SYN-1 group is shown in Figure 1, with the numbers at risk.",
 "Survival was lower in patients with a high SYN-1 level. No hazard ratio was calculated.",
 "", "# Conclusion",
 "A high preoperative plasma SYN-1 level was associated with lower long-term survival.",
 "", "Figure 1 is on the next page."))
graphics::layout(matrix(1:2, ncol = 1), heights = c(3.2, 1))
graphics::par(mar = c(4.5, 7, 4, 2))
graphics::plot(fit_l, conf.int = FALSE, mark.time = FALSE, lwd = 2, lty = 1, col = "black", xlim = c(0, 36),
  xaxt = "n", yaxt = "n", xlab = "Months after surgery", ylab = "Overall survival (probability)",
  main = "Figure 1. Overall survival by preoperative plasma SYN-1")
graphics::abline(h = seq(0, 1, 0.1), col = "grey90", lwd = 0.5)
graphics::lines(fit_l, conf.int = FALSE, mark.time = FALSE, lwd = 2, lty = 1, col = "black")
graphics::lines(fit_h, conf.int = FALSE, mark.time = FALSE, lwd = 2, lty = 2, col = "black")
graphics::axis(1, at = ticks); graphics::axis(2, at = seq(0, 1, 0.1), las = 1)
graphics::legend("bottomleft", bty = "n", lty = c(1, 2), lwd = 2, legend = c("Low SYN-1 (n = 150)", "High SYN-1 (n = 150)"))
graphics::par(mar = c(2, 7, 1.5, 2))
graphics::plot(NA, xlim = c(0, 36), ylim = c(0.5, 2.8), axes = FALSE, xlab = "", ylab = "")
graphics::mtext("Number at risk", side = 3, adj = 0, line = 0, font = 2, cex = 0.9)
graphics::axis(2, at = c(2, 1), labels = c("Low SYN-1", "High SYN-1"), las = 1, tick = FALSE)
graphics::text(ticks, 2, at_risk(low)); graphics::text(ticks, 1, at_risk(high))
grDevices::dev.off()

one_page(file.path(out, "pdfs", "SYN_K2.pdf"), c(note, "",
 "# Plasma SYN-1 as a prognostic marker after major vascular surgery",
 "G. Hazardson. Synthetic Vascular Reports 2022; 5: 12-18.",
 "", "# Methods",
 "Design: prospective cohort of 240 adults who had major vascular surgery. Preoperative plasma",
 "SYN-1 was classified as high (120 patients) or low (120 patients). Follow-up lasted 36 months.",
 "Hazard ratios were estimated with a Cox proportional hazards model without adjustment.",
 "", "# Results",
 "51 patients with high SYN-1 and 34 with low SYN-1 died during follow-up.",
 "High SYN-1 was associated with worse overall survival: unadjusted hazard ratio 1.62",
 "(95% CI 1.05 to 2.49) for high versus low SYN-1.",
 "", "# Conclusion",
 "High preoperative SYN-1 identified patients at higher risk of death after vascular surgery."))
one_page(file.path(out, "pdfs", "SYN_K3.pdf"), c(note, "",
 "# Plasma SYN-1 levels and frailty in older surgical outpatients",
 "H. Crossley. Synthetic Geriatric Medicine 2020; 3: 40-44.",
 "", "# Methods",
 "Design: cross-sectional study of 150 older outpatients awaiting surgery. Plasma SYN-1 and a",
 "frailty score were measured at one visit. There was no follow-up.",
 "", "# Results",
 "Higher plasma SYN-1 was correlated with higher frailty scores (r = 0.31).",
 "", "# Conclusion", "SYN-1 was related to frailty before surgery."))
one_page(file.path(out, "pdfs", "SYN_K4.pdf"), c(note, "",
 "# Early mobilisation versus usual care after hip surgery:",
 "# a randomised trial",
 "J. Notreal. Synthetic Rehabilitation Trials 2023; 2: 5-11.",
 "", "# Methods",
 "Design: randomised trial of early mobilisation versus usual care in 200 adults after hip surgery.",
 "The outcome was walking distance at 6 weeks. SYN-1 was not measured.",
 "", "# Results",
 "Walking distance was longer with early mobilisation (mean difference 48 m).",
 "", "# Conclusion", "Early mobilisation improved walking distance."))
d <- rbind(cbind(high, g = 1L), cbind(low, g = 0L))
cat(sprintf("SYN_K1 true Cox HR (high vs low) %.3f; events %d / %d\n",
  exp(stats::coef(survival::coxph(survival::Surv(time, event) ~ g, data = d))), sum(high$event), sum(low$event)))
cat("risk table high:", at_risk(high), "\nrisk table low:", at_risk(low), "\n")
