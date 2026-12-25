# QUIPS risk of bias for prognostic factor reviews through the canonical
# engine (R/36, R/37). Run with the scientific runtime. Fixture rows are
# synthetic, not published data. What is checked:
# 1. With an approved plan naming QUIPS for non-randomized studies, cohort,
#    registry and unclassified studies get QUIPS (six domains, 19 prompting
#    items); a randomized trial keeps RoB 2 because the plan names RoB 2 for it.
# 2. The agent schema and prompt use Low / Moderate / High and the QUIPS rule.
# 3. R/37 finalizes QUIPS judgements to quips_rob_final.csv and draws the
#    traffic-light and summary figures; a judgement outside the vocabulary is
#    refused.
# 4. Without QUIPS in the plan, the same cohorts keep ROBINS-I.
.libPaths(c(file.path(getwd(), "renv/library/windows/R-4.6/x86_64-w64-mingw32"), .libPaths()))
engine <- getwd()
source("web/R/core.R")
source("web/tests/fixture.R")
root <- web_fixture(tempfile("quips-"))
ready <- file.path(root, "data/processed/meta_analysis_ready")
dir.create(ready, recursive = TRUE)
designs <- c("Retrospective cohort study", "Prospective cohort study", "Multicentre registry",
  "Single-centre series", "Randomized controlled trial")
ids <- paste0("PF", seq_along(designs))
utils::write.csv(data.frame(outcome_row_id = paste0("r", seq_along(ids)), screening_id = ids,
  study_id = paste("Prognostic study", LETTERS[seq_along(ids)]), study_label = paste("Prognostic study", LETTERS[seq_along(ids)]),
  outcome_name = "All-cause mortality", meta_analysis_role = "primary", final_study_design = designs,
  final_data_type = "time_to_event", meta_input_type = "reported_effect", final_effect_measure = "HR",
  final_effect_estimate = c(0.6, 0.7, 0.8, 0.9, 0.75), final_lower_ci = 0.5, final_upper_ci = 1.1,
  stringsAsFactors = FALSE), file.path(ready, "meta_analysis_ready_hr.csv"), row.names = FALSE)
cfg_file <- file.path(root, "config/project_config.yml")
cfg <- yaml::read_yaml(cfg_file)
cfg$research_question$framework <- "PICOTS for prognostic factor reviews"
cfg$risk_of_bias <- list(
  randomized_trials = "Cochrane Risk of Bias 2 tool if an eligible randomized-trial prognostic cohort analysis is encountered.",
  nonrandomized_studies = "Quality In Prognosis Studies (QUIPS) tool, with attention to confounding and attrition.")
yaml::write_yaml(cfg, cfg_file)

old <- setwd(root)
Sys.setenv(SRMA_ROB_AGENT_RUN = "false")
run <- function(script, env = new.env(parent = globalenv())) {
  invisible(utils::capture.output(sys.source(file.path(engine, "R", script), env))); env
}

# 1. Tool assignment and prompting items.
e36 <- run("36_generate_risk_of_bias.R")
man <- utils::read.csv("results/risk_of_bias/rob_study_result_manifest.csv", stringsAsFactors = FALSE)
man <- man[match(ids, man$screening_id), ]
stopifnot(identical(man$study_design_class, c(rep("PROGNOSTIC", 4), "RCT")),
  identical(man$rob_tool, c(rep("QUIPS (2013)", 4), "RoB 2 (2019)")))
tasks <- utils::read.csv("results/risk_of_bias/rob_agent_tasks.csv", stringsAsFactors = FALSE)
q <- tasks[tasks$rob_tool == "QUIPS (2013)", ]
stopifnot(nrow(q) == 4 * 19, identical(sort(unique(q$domain_id)), paste0("D", 1:6)),
  all(table(q$screening_id) == 19),
  any(grepl("prognostic factor", q$signalling_question, fixed = TRUE)),
  setequal(unique(q$domain[q$domain_id == "D5"]), "Study confounding"))
stopifnot(identical(e36$assign_prognostic_design(c("NRSI", NA, "RCT", "DTA", "PREVALENCE"), TRUE, FALSE),
  c("PROGNOSTIC", "PROGNOSTIC", "RCT", "DTA", "PREVALENCE")),
  identical(e36$assign_prognostic_design(c("NRSI", "RCT"), TRUE, TRUE), c("PROGNOSTIC", "PROGNOSTIC")),
  identical(e36$assign_prognostic_design(c("NRSI", "RCT"), FALSE, FALSE), c("NRSI", "RCT")),
  e36$names_quips("QUIPS"), e36$names_quips("Quality in Prognosis Studies tool"),
  !e36$names_quips("ROBINS-I"), !e36$names_quips("QUIPSX"), !e36$names_quips(NULL))

# 2. Agent schema and prompt.
sch <- e36$build_rob_output_schema("QUIPS (2013)")
stopifnot(identical(sch$properties$agent_overall_provisional_judgement$enum, c("Low", "Moderate", "High")),
  identical(sch$properties$domain_assessments$items$properties$provisional_domain_judgement$enum, c("Low", "Moderate", "High")))
prompt <- e36$build_rob_agent_prompt(q[q$screening_id == "PF1", ])
stopifnot(grepl("Use QUIPS (Quality In Prognosis Studies; Hayden et al. 2013)", prompt, fixed = TRUE),
  grepl("Low when every domain is Low or at most one is Moderate, High when any domain is High or three or more are Moderate", prompt, fixed = TRUE),
  grepl("Tool: QUIPS (2013)", prompt, fixed = TRUE))

# 3. Finalization and figures.
book <- "results/risk_of_bias/risk_of_bias_author_editable.xlsx"
wb <- openxlsx::loadWorkbook(book)
vocab <- function(tool, n) if (grepl("^QUIPS", tool[1])) rep(c("Low", "Moderate", "High"), length.out = n) else rep("Low", n)
dr <- openxlsx::read.xlsx(book, "Domain_Review")
dr$author_domain_judgement <- NA_character_
for (t in unique(dr$rob_tool)) dr$author_domain_judgement[dr$rob_tool == t] <- vocab(t, sum(dr$rob_tool == t))
dr$author_domain_rationale <- "Fixture judgement"
openxlsx::writeData(wb, "Domain_Review", dr)
ov <- openxlsx::read.xlsx(book, "Overall_Review")
ov$author_final_overall_judgement <- NA_character_
for (t in unique(ov$rob_tool)) ov$author_final_overall_judgement[ov$rob_tool == t] <- vocab(t, sum(ov$rob_tool == t))
ov$author_final_overall_rationale <- "Fixture judgement"
ov$author_reviewer <- "fixture"
ov$author_reviewed_at <- "2026-12-25"
openxlsx::writeData(wb, "Overall_Review", ov)
openxlsx::saveWorkbook(wb, book, overwrite = TRUE)
run("37_finalize_risk_of_bias_and_generate_figures.R")
qf <- utils::read.csv("results/risk_of_bias/quips_rob_final.csv", stringsAsFactors = FALSE)
stopifnot(nrow(qf) == 4 * 7, all(qf$rob_tool == "QUIPS"), setequal(unique(qf$judgement), c("Low", "Moderate", "High")),
  setequal(unique(qf$domain_id), c(paste0("D", 1:6), "Overall")),
  all(file.exists(file.path("results/risk_of_bias/figures",
    paste0("quips_rob_", c("traffic_light_and_summary", "traffic_light", "summary"), ".png")))),
  file.exists("results/risk_of_bias/rob2_final.csv"))
comb <- utils::read.csv("results/risk_of_bias/risk_of_bias_final.csv", stringsAsFactors = FALSE)
stopifnot(setequal(unique(comb$rob_tool), c("QUIPS", "RoB 2")))
dr$author_domain_judgement[dr$rob_tool == "QUIPS (2013)"][1] <- "Serious"
openxlsx::writeData(wb, "Domain_Review", dr); openxlsx::saveWorkbook(wb, book, overwrite = TRUE)
refused <- tryCatch({run("37_finalize_risk_of_bias_and_generate_figures.R"); FALSE}, error = function(e) TRUE)
stopifnot(refused)

# 4. A plan without QUIPS keeps ROBINS-I for the cohorts.
cfg$risk_of_bias <- list(randomized_trials = "RoB 2", nonrandomized_studies = "ROBINS-I")
yaml::write_yaml(cfg, cfg_file)
unlink("results/risk_of_bias", recursive = TRUE)
run("36_generate_risk_of_bias.R")
man <- utils::read.csv("results/risk_of_bias/rob_study_result_manifest.csv", stringsAsFactors = FALSE)
man <- man[match(ids, man$screening_id), ]
stopifnot(identical(man$study_design_class[1:3], rep("NRSI", 3)), all(man$rob_tool[1:3] == "ROBINS-I (2016)"),
  identical(man$rob_tool[[5]], "RoB 2 (2019)"), !any(grepl("QUIPS", man$rob_tool)))
setwd(old)
cat("quips_engine: PASS\n")
