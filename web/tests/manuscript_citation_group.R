# Word citations (2026-12-20): adjacent numbered citations are one sorted group
# with ranges ("[8] [7] [6]" -> "[6-8]"); confidence intervals are untouched.
if (dir.exists("web/.library")) .libPaths(c(normalizePath("web/.library"), .libPaths()))
source("web/load.R")
g <- web_c2_cite_group
stopifnot(identical(g("as shown [8] [7] [6]."), "as shown [6-8]."), identical(g("a [3][1] b"), "a [1, 3] b"),
  identical(g("x [2] [4] [5] [6], y [9]"), "x [2, 4-6], y [9]"), identical(g("one [5] only"), "one [5] only"),
  identical(g("[7]; [8]"), "[7, 8]"), identical(g("CI [0.76; 3.24] (2.15)"), "CI [0.76; 3.24] (2.15)"),
  identical(g(c("[2] [1]", "none")), c("[1, 2]", "none")))
e <- web_c2_defs(getwd(), 41)
b <- web_c2_word_blocks(e, "# T\n\n## Introduction\n\nTrials [8] [7] [6] differ.")
stopifnot(any(vapply(b, function(x) identical(x$text, "Trials [6-8] differ."), logical(1))))
r <- web_c2_word_blocks(e, "# T\n\n## References\n\n1. Linde K, et al.. Effectiveness of treatments.. Ann Fam Med. 2015. Wait...")
stopifnot(any(vapply(r, function(x) identical(x$text, "1. Linde K, et al. Effectiveness of treatments. Ann Fam Med. 2015. Wait...") ||
  identical(x$text, "Linde K, et al. Effectiveness of treatments. Ann Fam Med. 2015. Wait..."), logical(1))))
cat("manuscript_citation_group: PASS\n")
