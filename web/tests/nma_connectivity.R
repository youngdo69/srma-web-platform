# R/27N fails closed with plain messages: disconnected networks and input
# problems stop the analysis; nothing is guessed or imputed.
source("web/tests/fixtures/nma_fixture.R")
arm <- function(study, treatment, n, events) data.frame(study_id = study, treatment = treatment, n = n,
  events = events, stringsAsFactors = FALSE)
base <- rbind(arm("s1", c("A", "B"), 100, c(10, 20)), arm("s2", c("B", "C"), 100, c(15, 25)),
  arm("s3", c("A", "C"), 100, c(12, 30)), arm("s4", c("A", "B", "C"), 80, c(8, 14, 20)))

problem <- function(arms, pattern, status = "INPUT_PROBLEM", spec = nma_spec(), contrasts = NULL) {
  r <- nma_run(spec, arms, contrasts)
  if (!identical(r$status$status, status) || !grepl(pattern, r$status$message, fixed = TRUE))
    stop("Expected ", status, " with \"", pattern, "\" but got ", r$status$status, ": ", r$status$message)
  # No result tables or figures are produced after a problem.
  stopifnot(!length(list.files(file.path(r$out, c("tables", "figures")))))
  stopifnot(identical(r$summary$status, status))
  invisible(r)
}

# The base network runs.
ok <- nma_run(nma_spec(), base)
stopifnot(identical(ok$status$status, "PASS"), identical(web_nma_numeric_contract(ok$root)$status, "PASS"))

# Two separate parts: A-B-C and D-E.
problem(rbind(base, arm("s5", c("D", "E"), 50, c(5, 9)), arm("s6", c("D", "E"), 60, c(6, 8))),
  "Separate parts: (1) A, B, C; (2) D, E", status = "NOT_CONNECTED")

# Data for some arms only.
x <- base; x$events[x$study_id == "s4" & x$treatment == "C"] <- NA
problem(x, "Study s4 has data for some arms but not for C")

# A study with no data for this outcome is left out and listed.
x <- rbind(base, arm("s5", c("A", "C"), c(40, 41), NA))
r <- nma_run(nma_spec(), x)
st <- nma_table(r, "studies")
stopifnot(identical(r$status$status, "PASS"), !st$used[st$study_id == "s5"],
  st$reason[st$study_id == "s5"] == "No data for this outcome", r$summary$counts$studies_left_out == 1)

# A two-arm study with no events in either arm gives no estimable OR: left out and listed.
x <- rbind(base, arm("s5", c("B", "C"), 30, c(0, 0)))
r <- nma_run(nma_spec(), x)
st <- nma_table(r, "studies")
stopifnot(identical(r$status$status, "PASS"), !st$used[st$study_id == "s5"],
  grepl("No effect can be estimated", st$reason[st$study_id == "s5"]))

# Other input problems.
problem(rbind(base, arm("s5", c("A", "A"), 30, c(3, 4))), "Study s5 has two arms with the same treatment (A)")
problem(rbind(base, arm("s5", "A", 30, 3)), "Study s5 has only one treatment arm")
problem(base, "The reference treatment \"Z\" is not in the network", spec = nma_spec(reference_treatment = "Z"))
problem(rbind(arm("s1", c("A", "B"), 100, c(10, 20)), arm("s2", c("A", "B"), 90, c(9, 15))),
  "A network needs at least three treatments")
problem(transform(base, treatment = sub("C", "C: high dose", treatment)), "cannot contain \":\"")
problem(transform(base, events = ifelse(study_id == "s1", 200, events)), "Study s1, arm A: the number of events must be a whole number between 0 and the number of participants (found 200)")
problem(transform(base, n = as.character(n), events = ifelse(study_id == "s1", "ten", events)), "\"ten\" (study s1) is not a number")
problem(base, "The effect measure MD cannot be used for a binary outcome", spec = nma_spec(effect_measure = "MD"))
problem(base, "The analysis setting \"reference_treatment\" is missing", spec = nma_spec(reference_treatment = ""))
problem(base, "Say whether lower values are better", spec = nma_spec(small_values = "LOW"))
problem(base, "zero events", spec = nma_spec(zero_event_increment = NULL))
problem(NULL, "No study data were provided")

# Reported comparisons: a three-arm study needs all three comparisons; a study
# cannot appear in both files; the effect must sit inside its interval.
con <- data.frame(study_id = c("c1", "c1"), treatment_1 = c("A", "A"), treatment_2 = c("B", "C"),
  effect = c(1.2, 1.5), lower_ci = c(0.8, 1.0), upper_ci = c(1.8, 2.2), ci_level = 0.95)
problem(base, "Study c1 compares 3 treatments, so all 3 comparisons between them are needed", contrasts = con)
con2 <- data.frame(study_id = "s1", treatment_1 = "A", treatment_2 = "B", effect = 1.2, lower_ci = 0.8,
  upper_ci = 1.8, ci_level = 0.95)
problem(base, "Study s1 appears in both the arm data and the comparison data", contrasts = con2)
con3 <- transform(con2, study_id = "c2", effect = 2.5)
problem(base, "For study c2, the effect is not inside its confidence interval", contrasts = con3)

cat("nma_connectivity: PASS\n")
