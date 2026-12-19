# Analysis timepoint of a harmonized set = Human Step 3 analysis window;
# per-paper reported timepoints may differ. Legacy sets keep final_timepoint.
src <- readLines("web/R/analysis.R", warn = FALSE)
s <- grep("^web_c1_analysis_timepoints <- function", src); e <- s + which(src[(s+1):length(src)] == "}")[1]
eval(parse(text = src[s:e]))
d1 <- data.frame(final_timepoint = c("First 7 days", "Perioperative"), harmonized_analysis_window = c("Up to 7 days", "Up to 7 days"))
stopifnot(identical(unique(web_c1_analysis_timepoints(d1)), "Up to 7 days"))
d2 <- data.frame(final_timepoint = c("Day 7", "Day 7"), harmonized_analysis_window = c("Up to 7 days", ""))
stopifnot(identical(web_c1_analysis_timepoints(d2), c("Day 7", "Day 7")))      # incomplete window -> legacy rule
d3 <- data.frame(final_timepoint = c("Day 7", "Day 30"))
stopifnot(length(unique(web_c1_analysis_timepoints(d3))) == 2L)                 # legacy still blocks mixed timepoints
a <- paste(src, collapse = "\n")
stopifnot(grepl("timepoint=web_c1_analysis_timepoints(d)", a, fixed = TRUE))
cat("analysis_timepoint: PASS\n")
