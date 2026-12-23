# Writes the three synthetic diagnostic accuracy PDFs of this fixture.
#   Rscript web/tests/fixtures/ai_replay_dta/make_pdfs.R web/tests/fixtures/ai_replay_dta/pdfs
# SYN_D reports the 2x2 table; SYN_E reports only sensitivity and specificity
# with the group sizes (R/26 rebuilds its table); SYN_F has no reference
# standard. Regenerating changes the PDF bytes, so the AI recordings must then
# be re-recorded (b2_ai_replay_dta --live --update).
out <- commandArgs(TRUE)[[1]]
note <- "SYNTHETIC TEST DOCUMENT - fictional study created to test review software; not real data."
page <- function(file, lines) {
  grDevices::pdf(file, width = 8.27, height = 11.69, title = "Synthetic test report")
  graphics::plot.new(); graphics::par(mar = c(0, 0, 0, 0)); graphics::plot.window(c(0, 1), c(0, 1))
  y <- 0.97
  for (l in lines) {
    graphics::text(0.04, y, l, adj = c(0, 1), cex = if (startsWith(l, "#")) 1.15 else 0.82,
                   font = if (startsWith(l, "#")) 2 else 1)
    y <- y - 0.028
  }
  grDevices::dev.off()
}
page(file.path(out, "SYN_D.pdf"), c(note, "",
 "# Accuracy of a point-of-care HbA1c test for type 2 diabetes",
 "# in adults attending primary care",
 "A. Testwell, B. Mockford. Journal of Synthetic Diagnostics 2021; 4: 1-9.",
 "", "# Methods",
 "Design: cross-sectional diagnostic accuracy study. 250 consecutive adults without known diabetes",
 "attending primary care were enrolled. Index test: point-of-care HbA1c (capillary sample);",
 "a result of 6.5% (48 mmol/mol) or higher was positive. Reference standard: 75 g oral glucose",
 "tolerance test (WHO criteria), done within one week by staff unaware of the HbA1c result.",
 "", "# Results",
 "By the reference standard, 50 participants had type 2 diabetes and 200 did not.",
 "# Table 2. Point-of-care HbA1c (threshold 6.5%) against the OGTT",
 "HbA1c positive: diabetes 45; no diabetes 20.",
 "HbA1c negative: diabetes 5; no diabetes 180.",
 "Sensitivity 90.0% (45/50); specificity 90.0% (180/200). Area under the ROC curve 0.93.",
 "", "# Conclusion",
 "The point-of-care HbA1c test detected most cases of type 2 diabetes in primary care."))
page(file.path(out, "SYN_E.pdf"), c(note, "",
 "# Point-of-care HbA1c screening for type 2 diabetes in community pharmacies",
 "C. Samplewood. Synthetic Pharmacy Practice 2022; 7: 33-38.",
 "", "# Methods",
 "Design: cross-sectional diagnostic accuracy study of 200 adults without known diabetes",
 "screened in four community pharmacies. Index test: point-of-care HbA1c, positive at 6.5% or",
 "higher. Every participant had a 75 g oral glucose tolerance test as the reference standard.",
 "", "# Results",
 "The oral glucose tolerance test identified type 2 diabetes in 60 participants; 140 did not",
 "have diabetes. At the 6.5% threshold the point-of-care HbA1c test had a sensitivity of 80.0%",
 "and a specificity of 75.0%. The positive predictive value was 57.8%.",
 "", "# Conclusion",
 "Pharmacy point-of-care HbA1c testing may help find undiagnosed diabetes."))
page(file.path(out, "SYN_F.pdf"), c(note, "",
 "# HbA1c and lifestyle in adults without known diabetes",
 "D. Fakeham. Synthetic Metabolic Reports 2020; 2: 50-54.",
 "", "# Methods",
 "Design: cross-sectional survey of 300 adults without known diabetes. HbA1c was measured with",
 "a point-of-care device. No oral glucose tolerance test or other reference standard was done.",
 "", "# Results",
 "Mean HbA1c was 5.6 +/- 0.5%. HbA1c was lower in participants who were physically active.",
 "", "# Conclusion", "Physical activity was associated with lower HbA1c."))
