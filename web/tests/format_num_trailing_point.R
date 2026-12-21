# Three-significant-digit number formatting must not leave a trailing decimal
# point or padding ("   307." for tau-squared 306.746 in a manuscript table).
grab <- function(file, name) {
  for (e in parse(file, keep.source = FALSE))
    if (is.call(e) && identical(as.character(e[[1]]), "<-") && identical(as.character(e[[2]]), name)) return(eval(e[[3]]))
  stop("not found: ", name, " in ", file)
}
safe_num <- function(x) suppressWarnings(as.numeric(x))
targets <- c("R/38_prepare_manuscript_evidence_package.R" = "format_num",
  "R/33_generate_forest_plots_and_editable_tables.R" = "format_number",
  "R/28B_generate_universal_exploratory_diagnostics.R" = "format_num")
for (f in names(targets)) {
  fn <- grab(f, targets[[f]])
  environment(fn) <- environment()
  stopifnot(identical(fn(306.746), "307"), identical(fn(12.3456), "12.3"), identical(fn(5), "5.00"),
    identical(fn(0.0123), "0.0123"), identical(fn(-89.2514), "-89.3"))
}
cat("format_num_trailing_point: PASS\n")
