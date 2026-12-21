# Search terms with characters other than letters, digits and hyphens must be
# quoted, or PubMed and CENTRAL read parentheses as grouping.
src <- parse("R/11_generate_search_strategies.R", keep.source = FALSE)
env <- new.env()
for (e in src) {
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && is.name(e[[2]]) &&
      as.character(e[[2]]) %in% c("escape_quotes", "quote_term", "is_single_word",
        "is_plain_search_word", "format_pubmed_free_text", "sanitize_central_free_text",
        "format_central_free_text")) eval(e, env)
}
f <- env$format_pubmed_free_text
stopifnot(identical(f("25(OH)D"), '"25(OH)D"[Title/Abstract]'),
  identical(f("25OHD"), "25OHD[Title/Abstract]"),
  identical(f("calcifediol"), "calcifediol[Title/Abstract]"),
  identical(f("COVID-19"), "COVID-19[Title/Abstract]"),
  identical(f("vitamin*"), "vitamin*[Title/Abstract]"),
  identical(f("vitamin D status"), '"vitamin D status"[Title/Abstract]'),
  identical(f("Na+/K+"), '"Na+/K+"[Title/Abstract]'))
g <- env$format_central_free_text
stopifnot(identical(g("25(OH)D"), '"25(OH)D"'), identical(g("calcidiol"), "calcidiol"))
cat("search_term_quoting: PASS\n")
