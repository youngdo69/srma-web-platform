# Table and figure notes explain only common statistics terms and abbreviations
# the review itself defines; no fixed topic list (2026-12-19).
source("web/load.R")
local({
  # A non-cardiac review never gets cardiac definitions.
  ppi <- web_c2_9e_abbrev_note(data.frame(Arm = c("PPI", "H2RA"), Outcome = c("ACC", "PG")),
    "PPI versus placebo: OR and 95% CI")
  stopifnot(identical(ppi, "CI, confidence interval; OR, odds ratio"),
    !grepl("pacemaker|cross-clamp|pressure gradient", ppi))
  # Definitions written in the review are used; letters must match.
  text <- c("Proton pump inhibitors (PPI) were compared with histamine-2 receptor antagonists (H2RA).",
    "Postoperative acute kidney injury (AKI) was defined by KDIGO criteria.",
    "Patients with a mismatch (ZZQ) were excluded.",
    "Sodium-glucose cotransporter 2 inhibitors (SGLT2i) were given.")
  d <- web_c2_9e_abbrev_defined(text)
  stopifnot(identical(unname(d[["PPI"]]), "Proton pump inhibitors"),
    identical(unname(d[["H2RA"]]), "histamine-2 receptor antagonists"),
    identical(unname(d[["AKI"]]), "acute kidney injury"),
    identical(unname(d[["SGLT2i"]]), "Sodium-glucose cotransporter 2 inhibitors"),
    !"ZZQ" %in% names(d))
  note <- web_c2_9e_abbrev_note(data.frame(Arm = "PPI", Outcome = "AKI", Effect = "RR"), "Table 2", d)
  stopifnot(identical(note, "AKI, acute kidney injury; PPI, Proton pump inhibitors; RR, risk ratio"))
  # The review's own definition wins over the common list.
  stopifnot(grepl("OR, operating room", web_c2_9e_abbrev_note("OR", "", c(OR = "operating room")), fixed = TRUE))
  stopifnot(identical(web_c2_9e_abbrev_defined(character()), character()))
})
cat("abbreviation_notes: PASS\n")
