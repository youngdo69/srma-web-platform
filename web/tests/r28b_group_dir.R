# R/28B writes one folder per analysis group. A long group label made the
# path longer than Windows allows (260 characters) and the analysis failed.
# The folder name now follows the same cap as R/26-R/28.
exprs <- parse("R/28B_generate_universal_exploratory_diagnostics.R", keep.source = FALSE)
env <- new.env()
for (e in exprs) {
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && is.name(e[[2]]) &&
      as.character(e[[2]]) %in% c("slugify", "group_dir_component", "group_dir_budget"))
    eval(e, env)
}
stopifnot(is.function(env$group_dir_component))
long_a <- "PRIMARY | Any diabetic retinopathy | At study examination (cross-sectional) | PROP | Primary"
long_b <- "PRIMARY | Any diabetic retinopathy | At study examination (cross-sectional) | PROP | Sensitivity"
a <- env$group_dir_component(long_a)
b <- env$group_dir_component(long_b)
stopifnot(nchar(a) <= 48L, nchar(b) <= 48L, a != b,
          startsWith(a, "primary_any_diabetic_retinopathy"),
          identical(env$group_dir_component("Short group"), "short_group"))
# A deep output folder (a job folder of a real run) leaves less room: the name
# shrinks so the longest file still fits in 259 characters; at worst the hash.
deep <- paste0("C:/", strrep("d", 190L))
budget <- env$group_dir_budget(deep)
short <- env$group_dir_component(long_a, budget)
stopifnot(budget < 48L, nchar(short) <= max(8L, budget),
  nchar(file.path(deep, short, "study_effects_for_exploratory_diagnostics.csv")) <= 259L,
  nchar(env$group_dir_component(long_a, 5L)) == 8L,
  env$group_dir_component(long_a, 20L) != env$group_dir_component(long_b, 20L))
# The loop uses the capped name, not the raw slug.
src <- paste(readLines("R/28B_generate_universal_exploratory_diagnostics.R", warn = FALSE), collapse = "\n")
stopifnot(grepl("file.path(output_root, group_dir_component(analysis_group, group_dir_budget(output_root)))", src, fixed = TRUE))
cat("r28b_group_dir: PASS\n")
