# Windows: R/33 writes absolute manifest paths with "/" while the job root uses
# "\". The analysis adapter must not re-root an already absolute path.
src <- readLines("web/adapter/analysis.R", warn = FALSE)
i <- grep("^web_c1_rooted <- function", src)
stopifnot(length(i) == 1L)
web_inside <- function(p, root) p          # identity stub: we test the join only
root <- "C:\\jobs\\abc\\project"
eval(parse(text = src[i:(i + 4L)]))
path <- web_c1_rooted(root)
abs_fwd <- "C:/jobs/abc/project/results/meta_analysis/g/forest_plot.pdf"
stopifnot(identical(path(abs_fwd), abs_fwd))                                     # not re-rooted
stopifnot(identical(path("results/tables/x.csv"), file.path(root, "results/tables/x.csv")))  # relative joined
stopifnot(identical(path(paste0(root, "\\results\\y.pdf")), paste0(root, "\\results\\y.pdf")))
cat("analysis_artifact_paths: PASS\n")
