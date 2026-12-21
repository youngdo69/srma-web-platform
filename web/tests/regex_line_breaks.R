# Line-break regexes. In base R regular expressions (without perl = TRUE) a
# backslash inside [...] is a literal character, so "[\\r\\n]" matches the
# letters r and n, not line breaks: option labels lost every r and n
# ("Du i g ART") and organization sign-in refused any subject with an r or n.
source("web/load.R")

# 1. No base-R regex in the Web or engine sources writes a line-break class
#    with doubled backslashes unless the call uses perl = TRUE.
files <- c(list.files("web", pattern = "[.]R$", recursive = TRUE, full.names = TRUE),
  list.files("R", pattern = "[.]R$", recursive = TRUE, full.names = TRUE))
files <- files[!grepl("^web/tests/", files)]
bad <- character()
for (f in files) {
  lines <- readLines(f, warn = FALSE)
  hit <- grep("\"[[]\\\\\\\\[rn]", lines)
  hit <- hit[!grepl("perl *= *TRUE|stringr::|str_", lines[hit])]
  if (length(hit)) bad <- c(bad, paste0(f, ":", hit))
}
if (length(bad)) stop("Line-break class written as a literal backslash class: ", paste(bad, collapse = ", "))

# 2. Organization sign-in accepts ordinary subjects and still refuses line breaks.
settings <- list(trusted_auth_proxy = TRUE, auth_header = "X-Subject")
stopifnot(identical(web_proxy_subject(settings, list(`X-Subject` = "researcher@hospital.org")), "researcher@hospital.org"))
refused <- tryCatch({ web_proxy_subject(settings, list(`X-Subject` = "a\nb")); FALSE }, error = function(e) TRUE)
stopifnot(refused)

# 3. The AI outcome-choice label keeps every letter and joins lines.
src <- paste(readLines("web/ui/evidence.R", warn = FALSE), collapse = "\n")
stopifnot(identical(gsub("[\r\n]+", " ", "During ART\r\nperiod"), "During ART period"),
  grepl("gsub(\"[\\r\\n]+\",\" \",v)", src, fixed = TRUE))
cat("regex_line_breaks: PASS\n")
