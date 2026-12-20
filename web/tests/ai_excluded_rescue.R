# Optional Human check of AI exclusions in the screening workbook: the
# AI_Excluded sheet lists AI Exclude records; Include brings one back.
source("web/load.R")
reject <- function(expr) { e <- tryCatch({ force(expr); NULL }, error = identity); stopifnot(inherits(e, "error")); invisible(e) }
row <- function(id, dec, title) list(screening_id = id, decision = dec, title = title, exclusion_reason = if (dec == "Exclude") "Ineligible intervention" else "",
  notes = paste("Synthetic rationale", id), pmid = sub("S", "9", id), abstract = "Synthetic abstract")
ai <- list(row("S1", "Include", "Synthetic A"), row("S2", "Exclude", "Synthetic B"), row("S3", "Exclude", "Synthetic C"), row("S4", "Unclear", "Synthetic D"))
z <- list(ai = ai, ids = c("S1", "S2", "S3", "S4"), groups = c("INCLUDE", "EXCLUDE", "EXCLUDE", "UNCERTAIN"))

frame <- web_b2_ai_excluded_frame(z)
stopifnot(identical(frame$`Screening ID`, c("S2", "S3")), identical(frame$`AI Exclusion Reason`, rep("Ineligible intervention", 2)),
  all(frame$`Include instead?` == ""))
cat("PASS: the AI_Excluded sheet lists only the AI Exclude records\n")

book <- function(include, ids = frame$`Screening ID`) {
  f <- tempfile(fileext = ".xlsx"); wb <- openxlsx::createWorkbook(); openxlsx::addWorksheet(wb, "AI_Excluded")
  d <- frame[match(ids, frame$`Screening ID`), ]; d$`Screening ID` <- ids; d$`Include instead?` <- include
  d$`Human Notes` <- ifelse(include == "Include", "Eligible drug class", "")
  openxlsx::writeData(wb, "AI_Excluded", "header line", startRow = 1); openxlsx::writeData(wb, "AI_Excluded", d, startRow = 3)
  openxlsx::saveWorkbook(wb, f); f
}
r <- web_b2_read_ai_excluded_rescues(book(c("", "")), z); stopifnot(nrow(r) == 0L)
r <- web_b2_read_ai_excluded_rescues(book(c("Include", "")), z)
stopifnot(identical(r$screening_id, "S2"), identical(r$notes, "Eligible drug class"))
f <- tempfile(fileext = ".xlsx"); wb <- openxlsx::createWorkbook(); openxlsx::addWorksheet(wb, "Human_Review"); openxlsx::saveWorkbook(wb, f)
stopifnot(nrow(web_b2_read_ai_excluded_rescues(f, z)) == 0L)   # older workbooks without the sheet
cat("PASS: empty sheet changes nothing; Include brings the record back with the note\n")

reject(web_b2_read_ai_excluded_rescues(book(c("Yes", "")), z))            # only Include or empty
reject(web_b2_read_ai_excluded_rescues(book(c("Include", ""), c("S1", "S3")), z))  # S1 was not AI-excluded
reject(web_b2_read_ai_excluded_rescues(book(c("Include", "Include"), c("S2", "S2")), z))
cat("PASS: other values, non-excluded records and duplicates are refused\n")
