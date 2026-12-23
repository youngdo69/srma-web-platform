# Diagnostic Test Accuracy (DTA) Meta-Analysis — Implementation Plan

Status: **APPROVED by the PM on 2026-12-22** (all recommendations in §10: GLMM primary with Reitsma as sensitivity analysis; 2x2 rebuild allowed; SoF prevalence = median with range). Phase 1 in progress.
Workspace: `SRMA-Web-Platform_nma`, branch `feature/dta` (from main 5f354ac).
Date: 2026-12-22.

This plan follows the PM Governance Rule (2026-11-24). Sections 1–6 give its six required items.

---

## 1. Feature need

Many reviews ask how well a test finds a condition: for example, a risk score, a rapid test or an imaging sign compared with a reference standard. These reviews report sensitivity and specificity, pooled jointly because they are correlated across studies (Cochrane DTA Handbook 2.0, 2023). The toolkit cannot do this today.

## 2. Limitation of the current implementation (checked in code)

| Area | Current behaviour | File |
|---|---|---|
| Extraction | No fields for a 2x2 table (TP, FP, FN, TN), index test, reference standard or threshold. The rule "never calculate or impute during extraction" also forbids rebuilding a 2x2 table from reported sensitivity and specificity, which most DTA reviews need. | `config/data_extraction_schema.yml`, R/25 |
| Analysis | R/27 pools one estimate per analysis group (`meta_analysis_summary.csv`: one `pooled_effect` row). Sensitivity and specificity need one joint bivariate model. | R/27 |
| Downstream | R/28, R/28B, R/33, R/34, R/38, R/39, the Web manuscript, GRADE and R/40 all read one summary row per analysis group. | R/28–R/40, `web/R/manuscript.R`, `web/R/protocol_certainty.R` |
| Diagnostics | Egger's test and trim-and-fill do not apply to DTA; Deeks' funnel-plot test is the DTA method. | R/28 |
| Risk of bias | Design triage already maps DTA studies to QUADAS (`web/R/qc_adaptive.R`), but R/36 and R/37 have no QUADAS-2 domains. | R/36, R/37 |
| Figures | No paired forest plot (sensitivity and specificity side by side) and no SROC plot. | `R/utils/publication_forest.R`, R/33 |
| Reporting | No PRISMA-DTA checklist; no DTA summary-of-findings layout. | R/34, R/38, R/39, Web manuscript |
| Packages | `mada` and `diagmeta` appear only in an install-script list. `metafor` and `lme4` are installed and can fit both bivariate models; no new package is needed. | `R/03_install_advanced_packages.R`, renv library |

## 3. Applicability across projects

Any DTA review of one index test against one reference standard at one threshold, whatever the topic: questionnaires, laboratory tests, imaging, clinical signs or AI tools. The design keeps every topic word out of the code. Planned limits for v1 (stated in the manuscript when relevant):
- One threshold per analysis. A study that reports several thresholds contributes the one the researcher chooses (prespecified threshold, else the one the study reports as primary).
- No comparison of two index tests (comparative DTA), no multiple-threshold models, no bivariate meta-regression.

## 4. Minimum code change (design)

### 4.1 Key decision: a DTA analysis is a linked pair of single-group results

A DTA analysis group is split into two linked child analyses, **sensitivity** and **specificity**. Both are fitted together, once, by the bivariate model.
- Each child writes an ordinary row in `meta_analysis_summary.csv`: a proportion on the logit scale, with CI, prediction interval and tau-squared taken from the bivariate fit.
- The downstream stages (tables, forest plots, GRADE, manuscript, R/40) already handle single-group proportions, so they need only small DTA branches. GRADE-DTA rates sensitivity and specificity separately anyway (Cochrane Handbook 2.0, ch. 12), which matches the two rows.
- The joint results go in one extra file per pair (`dta_joint_summary.csv`) and its figures: correlation, DOR, LR+, LR−, SROC curve with confidence and prediction regions.

Rejected alternatives:
- A separate module, as for NMA (about 2,100 lines in web/R/nma.R, adapter and UI, plus its own R/40 path). This would duplicate the pairwise flow.
- One summary row with extra columns for specificity. Every downstream stage would then need to learn the new columns.

### 4.2 Data (schema, R/25, R/26)

- New data type `diagnostic_accuracy`.
- New outcome fields, extracted only as reported:
  - `true_positive`, `false_positive`, `false_negative`, `true_negative`
  - `reported_sensitivity`, `reported_specificity`
  - `diseased_n`, `non_diseased_n`
  - `threshold`
- New study fields: `index_test`, `reference_standard`, `target_condition`.
- R/25 prompt rule:
  - Copy the 2x2 counts when they are reported.
  - Otherwise copy the reported sensitivity, specificity and group sizes.
  - Never derive one from the other, and never use AUC, PPV or NPV in their place.
- R/26 (deterministic, after human verification):
  - If counts are present, check that they add up to the group sizes.
  - If only sensitivity and specificity with group sizes are reported, rebuild the counts: `TP = round(sens x diseased)`, and so on.
  - Mark such a row "2x2 table rebuilt from reported sensitivity and specificity". This shows in Table 2 and in the verification screen.
  - Refuse non-integer counts (such as survey-weighted counts), negative counts and impossible percentages, with a plain message.

### 4.3 Statistics (R/27)

- **Primary model:** see Decision 1 in §10.
  - (A) Exact binomial bivariate GLMM (lme4 `glmer`, logit sensitivity and specificity, correlated random effects). This is the Handbook 2.0 preference, and zero cells need no correction.
  - (B) Reitsma normal-approximation model (metafor `rma.mv`, REML, logit sensitivity and FPR). 0.5 is added to every cell, but only in studies that have a zero cell. This matches mada and the benchmark.
  - The other model is reported as a sensitivity analysis.
- **Few studies or boundary:**
  - k >= 4 and a regular fit: full model.
  - k = 2–3, a singular or boundary fit (|rho| >= 0.99, or a variance of 0 in the GLMM), or no convergence: reduced model with rho = 0. The fallback is reported in the methods.
  - k = 1: no pooling; the study is described.
  - This is the benchmark prediabetes case, where the authors did the same.
- **Outputs:**
  - Pooled sensitivity and specificity, each with 95% CI and 95% prediction interval.
  - tau-squared of each, and rho.
  - DOR with 95% CI (delta method on the joint model).
  - LR+ and LR− with 95% CI (delta method). The benchmark used mada simulation intervals, so small differences are expected and stated.
  - The SROC curve (Reitsma/Rutter–Gatsonis parametrisation) with the summary point, its 95% confidence region and 95% prediction region.
- **Not reported:** I² (not recommended for DTA in Handbook 2.0) and Spearman threshold correlation.

### 4.4 Diagnostics and further analyses (R/28, R/28B, R/29)

- Egger's test, trim-and-fill and the univariate leave-one-out analysis are switched off for DTA children.
- Deeks' funnel-plot asymmetry test is run on the pair. It is reported only when k >= 10; otherwise it is written as not done.
- Subgroup analyses and meta-regression are not offered in v1. The researcher sees why.
- A sensitivity analysis that leaves out the high-risk-of-bias studies uses the same bivariate fit (R/29), when the researcher asks for it.

### 4.5 Figures (R/33, publication forest)

- **Paired forest plot**, in the Cochrane DTA style:
  - Columns: study, TP, FP, FN, TN, then sensitivity (95% CI) and specificity (95% CI) side by side, each with its own panel.
  - A marker shows rebuilt tables.
- **SROC plot:**
  - Study points sized by sample size.
  - The summary point, the confidence region (solid line) and the prediction region (dashed line).
  - The SROC curve, drawn only over the range of the observed false-positive rates.

### 4.6 Risk of bias (R/36, R/37, Web evidence)

QUADAS-2 is added the same way the Hoy 2012 tool was:
- Four risk-of-bias domains: patient selection, index test, reference standard, flow and timing. They use the official signalling questions, as short paraphrases.
- Three applicability-concern domains: the first three.
- Judgements are Low / High / Unclear. Figures are a traffic-light plot and a summary bar chart, both with the applicability rows.

### 4.7 Certainty and summary of findings (Web GRADE, R/34)

- **GRADE-DTA**, separately for sensitivity and specificity:
  - Cross-sectional and cohort accuracy studies start at high certainty.
  - Domains: risk of bias, indirectness (the QUADAS-2 applicability concerns), inconsistency (prediction interval and tau, not I²), imprecision and publication bias.
- **Summary-of-findings table**, in the Cochrane DTA layout:
  - Per 1,000 people tested, at the median prevalence of the included studies, with the lowest and highest prevalence shown as well.
  - TP, FN, TN and FP with ranges, and the certainty for each.
  - The researcher may change the prevalence (Decision 3).

### 4.8 Manuscript (R/34, R/38, R/39, Web manuscript)

- **Table 2:** study characteristics, including index test, reference standard, threshold, target condition, the 2x2 counts and a rebuilt-table marker.
- **Table 3:** pooled sensitivity and specificity with prediction intervals, DOR, LR+ and LR−, k and N.
- **Methods and results text:** model, fallback, SROC, Deeks' test, QUADAS-2, GRADE-DTA.
- **Reporting checklists:** the PRISMA-DTA checklist, and PRISMA-DTA for Abstracts.
- **Wording rule:** no P values for pooled accuracy, and no "effect" or "comparator" wording.

### 4.9 Web UI

- **Synthesis plan:** the measure "Diagnostic accuracy (sensitivity and specificity)" for `diagnostic_accuracy` results.
- **Verification screen:** shows the 2x2 fields with plain labels ("People with the condition who tested positive").
- **Strings:** English in the UI, with Korean added to `web/ui/i18n_ko.json`.
- **Review question:** the existing question setup is reused. In a DTA question, the intervention field holds the index test and the comparator field holds the reference standard. The pilot checks that search, screening and eligibility work with this. Any gap is fixed generically.

## 5. Targeted tests (project-neutral fixtures)

- **`dta_engine`** (scientific runtime):
  - Benchmark reproduction, with exact agreement to 3 decimals: diabetes k=7 and the prediabetes k=3 reduced model (values in `local-data/dta-pilot-pdfs/BENCHMARK.md`).
  - A zero-cell study.
  - Fallback cases: k=1, k=2 and the boundary case.
  - Rejection of non-integer counts.
  - DOR and LR delta-method intervals.
  - GLMM against a direct `glmer` fit.
- **`dta_web`:** the synthesis plan, verification of rebuilt tables, the summary rows of the pair and the manuscript text.
- **`dta_rob`:** QUADAS-2 domains and figures.
- **AI replay:** a second fixture set, with synthetic DTA PDFs (one reports counts, one reports only percentages), run through `b2_ai_replay`. A paid `--live` run happens once at the end.
- **Regression:** b2_e2e, correlation, proportion, single-group, NMA engine and manuscript tests.

## 6. Expected AI, API and validation cost

- **Development:** no paid AI.
- **Live checks:** one live AI replay recording of the synthetic DTA fixture (cents).
- **Pilot:** about 6 PDFs, the same scale as the COR pilot (well under 1 USD).
- **Paid R/40 check:** none planned (as for PROP, MEAN/IR and COR), unless the PM asks.

## 7. Screens and wording (plain language)

- "Diagnostic accuracy" instead of "DTA"; "sensitivity (people with the condition correctly found)"; "specificity (people without the condition correctly cleared)".
- A rebuilt 2x2 table is flagged in plain words with its source numbers, so the reviewer can check them against the PDF.

## 8. Phases and exit criteria

| Phase | Content | Exit criterion |
|---|---|---|
| 1 | Engine: R/26 checks and rebuild, R/27 bivariate pair, `dta_engine` test | Benchmark reproduced exactly; fallback cases pass |
| 2 | Diagnostics and figures: Deeks' test, paired forest, SROC | Figures render; Deeks' test agrees with a hand calculation |
| 3 | Extraction and Web: schema, R/25 prompt v5, verification screen, synthesis plan | `dta_web` passes; AI replay fixture passes |
| 4 | QUADAS-2 (R/36, R/37) and GRADE-DTA with a summary-of-findings table | `dta_rob` passes; GRADE screen works |
| 5 | Manuscript: tables, text, PRISMA-DTA | Manuscript test passes; R/34 tables checked |
| 6 | Pilot in the web UI (`local-data/dta-pilot`, port 3846): diabetes 4 PDFs, prediabetes 2 PDFs | Pooled values equal the toolkit reference on the same rows; manuscript produced |
| 7 | Regression tests, PROJECT_STATUS, PR | Related tests pass; PR merged on PM approval |

## 9. Risks and how they are handled

- **Rebuilt tables can differ by rounding from the authors' own tables.** The source values are shown and the human verifies them against the PDF.
- **GLMM convergence with few studies.** There is a fixed fallback rule, and it is reported.
- **Downstream code that assumes "effect versus comparator".** DTA branches cover the single-group code paths, and the manuscript test checks the wording.
- **Generic PICO setup for a DTA question.** The pilot checks it, and gaps are fixed generically.

## 10. Decisions needed from the PM

1. **Primary model.** Recommendation: (A) exact binomial GLMM, as Handbook 2.0 prefers, with (B) the Reitsma normal-approximation model as a sensitivity analysis. On the benchmark the two agree closely:
   - Diabetes, GLMM: sensitivity 0.788 (0.640–0.886), specificity 0.639 (0.520–0.743).
   - Diabetes, Reitsma: sensitivity 0.783 (0.626–0.886), specificity 0.639 (0.511–0.750).
2. **Rebuilding a 2x2 table from reported sensitivity, specificity and group sizes** in R/26, flagged and verified by a human. Recommendation: yes. It is needed for most DTA papers, and 5 of the 7 benchmark tables were rebuilt this way.
3. **Prevalence for the summary-of-findings table.** Recommendation: the median of the included studies, with the lowest and highest, which the researcher may change.

## 11. Phase 1 result (2026-12-22)

Done; test `dta_engine` (scientific runtime) passes.
- R/26: data type `diagnostic_accuracy`, measure `DTA` (aliases), the nine new fields, and `dta_resolve_table()`. Each table is settled from reported numbers only:
  - reported, or completed from a reported group size, or rebuilt from the reported sensitivity/specificity (rounded);
  - the source goes in `dta_table_source` / `dta_table_note`;
  - refused: non-integer counts, contradictions with reported percentages, impossible values.
  - When no whole number reproduces a reported percentage, the nearest one is kept and the note says so. Gamston 2020: 81.4% cannot come from 69 people; the nearest, 56/69, equals the benchmark table.
- `R/utils/dta_engine.R` (new, pinned), called by R/27 for measure `DTA`:
  - The binomial GLMM is the primary model and the Reitsma model the sensitivity analysis, each with the fallback rule. The full model was used on a heterogeneous fixture; the reduced model was used at k = 3 and at a boundary (rho = 1).
  - Outputs: two summary rows (`SENS`, `SPEC`, with `dta_pair` and `dta_component`); `dta_joint_summary.csv` (rho, tau-squared, DOR, LR+, LR-, the sensitivity analysis, rebuilt/completed/zero-cell counts); the study table with exact CIs; `model_output.txt`.
- Benchmark reproduced to the published precision:
  - diabetes k = 7: sensitivity 0.783 (0.626-0.886), specificity 0.639 (0.511-0.750), DOR 6.39 (4.54-9.00), LR+ 2.17, LR- 0.34;
  - prediabetes k = 3, reduced model: DOR 4.86 (2.40-9.87).
- The GLMM equals `glmer` fitted directly.
- Regression: baseline, correlation/proportion/single-group engine and web, b2_e2e, nma_engine_binary, statistical_methods and manuscript_acceptance pass. c1_extended and c1_reconciliation fail as they did before this work (same errors in the 2026-12-22 full run).
- Not yet: forest/SROC figures (phase 2); Web adapter support for two summary rows (phase 3).

## 12. Phase 2 result (2026-12-22)

Done; `dta_engine` extended and passing.
- **Deeks' funnel-plot asymmetry test** (`dta_deeks`, in R/27's joint summary):
  - Method: weighted regression of ln DOR on 1/sqrt(ESS), weighted by ESS, with 0.5 added to the cells of zero-cell studies.
  - Run only when k >= 10; otherwise "not done" with the reason.
  - The slope, SE and P value equal a hand calculation.
- **Paired forest plot** (Cochrane DTA layout):
  - Columns: TP, FP, FN, TN, then sensitivity and specificity with exact 95% CIs in two panels, and the summary diamond of the primary model.
  - Markers: † for rebuilt tables and ‡ for completed ones, with footnotes.
  - Saved as PDF and PNG.
- **SROC plot:**
  - Axis: specificity from 1 to 0, as in RevMan.
  - Contents: study points sized by N, the summary point, the 95% confidence region and the 95% prediction region (chi-square with 2 df).
  - The Rutter–Gatsonis curve (Harbord 2007) is drawn over the observed range of false-positive rates. It is omitted when a between-study variance is 0.
  - The curve passes through the summary point (tested).
- **R/28:** DTA pairs are recorded as NOT_APPLICABLE (no univariate leave-one-out or Baujat).
- **R/28B:** one row per pair: Egger, funnel and meta-regression NOT_APPLICABLE, with the Deeks result in the message.
- **R/33:**
  - Keeps both rows (SENS, SPEC) in the publication summary and the R/27-R/33 contract.
  - Copies the SROC plot (`R/27_CANONICAL_SROC`).
  - Counts analysis groups, not rows.
- **Regression:** baseline, correlation/proportion/single-group engines, statistical_methods, manuscript_acceptance, b2_e2e, format_num_trailing_point, r28b_group_dir and analysis_artifact_paths pass. c1_operator_acceptance fails as before this work (screening on-page edit policy).

## 13. Phase 3 result (2026-12-22)

Done; new tests `dta_web` and `b2_ai_replay_dta` pass.
- **Extraction (R/25 prompt v5, schema):**
  - Study fields: index test, reference standard, target condition.
  - Outcome fields: threshold, TP, FP, FN, TN, reported sensitivity and specificity, and the numbers with and without the condition.
  - Rule 7g: copy counts only when the PDF reports them, and percentages as written. Never calculate counts, and never use AUC or predictive values.
- **PDF result discovery:**
  - New result kind `diagnostic_accuracy`.
  - Sensitivity and specificity of one test at one threshold are one result. AUC and predictive values are "other".
- **Web evidence:**
  - DTA is suggested when the source row has the four counts or both percentages.
  - Harmonisation accepts DTA only for diagnostic accuracy results and copies the DTA fields.
  - The verification screen has plain labels, for example "People with the condition who tested positive (TP)".
  - The verified summary reads "TP 45, FP 20, FN 5, TN 180" or "Sensitivity 80.0% (with condition n=60); …".
- **Web analysis:**
  - The plan accepts DTA rows (`raw_diagnostic_2x2`).
  - The adapter runs R/27 for the pair (lme4 in the scientific runtime). Its own numerical contract checks:
    - both estimates in the publication table and workbook;
    - the 2x2 study table;
    - the forest and SROC figures.
  - The result keeps both components and the joint summary (`result$dta`). The single `summary` row carries no pooled value.
  - The result screen shows:
    - sensitivity and specificity in % with 95% CIs and prediction intervals;
    - DOR, LR+ and LR−;
    - tau² on the logit scale and the correlation;
    - the sensitivity-analysis model;
    - the rebuilt and completed table counts;
    - Deeks' test;
    - the SROC plot.
  - Korean text added for every new label and engine message.
- **AI replay fixture** `web/tests/fixtures/ai_replay_dta`:
  - Synthetic records and PDFs (`make_pdfs.R`): SYN_D reports the 2x2 table; SYN_E reports only percentages and group sizes; SYN_F has no reference standard.
  - The live recording (11 calls) showed the AI copied counts for SYN_D and percentages for SYN_E without calculating, and excluded SYN_F.
  - R/26 kept SYN_D as reported and rebuilt SYN_E as 48/35/12/105.
  - The correlation fixture was re-recorded (13 calls) because the extraction prompt changed.
- **Handed to phase 4:** R/36 could not classify a cross-sectional accuracy study (fixed in phase 4).

## 14. Phase 4 result (2026-12-22)

Done; `dta_engine`, `dta_web` and `b2_ai_replay_dta` extended and passing.
- **QUADAS-2 in R/36:**
  - A study whose analysed results are all diagnostic accuracy pairs gets design class DTA and the tool "QUADAS-2 (2011)".
  - Questions: the official signalling questions of D1–D4 (patient selection, index test, reference standard, flow and timing), as short paraphrases, plus one question for each applicability domain A1–A3.
  - Judgements are Low / High / Unclear. The AI is told that the overall judgement covers risk of bias only: Low when all four are Low, High when any is High, otherwise Unclear.
  - A study whose design cannot be classified now gets no AI tasks and stays "USER REQUIRED". Before, R/36 stopped (this also affected non-DTA reviews).
- **QUADAS-2 in R/37:**
  - Reads the QUADAS-2 vocabulary and refuses anything else.
  - Writes `quadas2_rob_final.csv`.
  - Draws the traffic-light plot, the domain key and the summary bar chart, all with the applicability rows.
- **Web:**
  - The Low/High/Unclear choices, bulk acceptance of AI proposals and the finalization check all include QUADAS-2.
  - Final QC links the DTA design to the canonical R/36–R/37 validator and the diagnostic accuracy data type to the DTA measure.
- **GRADE-DTA (Protocol & Certainty):**
  - Each DTA analysis is rated twice, once for sensitivity and once for specificity.
  - Ratings start High for one-gate accuracy studies and Low for case-control designs.
  - Hints remind the reviewer to judge indirectness from the QUADAS-2 applicability concerns and inconsistency from the prediction interval and tau² (not I²).
- **Summary of findings:**
  - Gives TP, FN, TN and FP per 1,000 tested, with ranges from the 95% CIs.
  - Uses the median prevalence of the included studies, and also shows the lowest and highest.
  - The researcher may enter another prevalence; it is saved with the certainty assessment, with its source.
- **AI replay:**
  - Re-recorded live (12 calls) through AI QUADAS-2 proposals and finalization.
  - The AI used the D1–D4 and A1–A3 domains with Low/Unclear judgements.
  - In this run the AI excluded the no-reference-standard record already at title/abstract. The test accepts this, or exclusion at full text.
- **Next (phase 5):** the manuscript (methods, results, the summary-of-findings table and figures in R/34, R/38 and the Web manuscript).

## 15. Phase 5 result (2026-12-22)

Done; new test `manuscript_dta` passes (pure-function fixtures, no scientific runtime).
- **Text (Web manuscript):**
  - The review question, eligibility, Abstract and conclusion name the population, the index test, the reference standard and the target condition (taken from the PIRD question).
  - Results give the pooled sensitivity and specificity as percentages with 95% CIs and prediction intervals, the participants with and without the target condition, DOR, LR+ and LR−, the model (and the fallback reason when the reduced model was used), the Reitsma sensitivity analysis and Deeks' test (or why it was not done).
  - No P value for the pooled estimates and no comparator, effect or "significant" wording. The AI drafting rules for the Introduction and Discussion say the same and ask for the clinical role of the index test.
  - Conclusion and certainty results state the GRADE-DTA certainty of sensitivity and of specificity separately.
- **Methods:**
  - Risk of bias: QUADAS-2 (four risk-of-bias domains, applicability in the first three).
  - Certainty: GRADE for diagnostic accuracy, rated separately for sensitivity and specificity; how the summary-of-findings prevalence was chosen.
  - Statistical methods records (for the Methods section and R/40): 2x2 input (and rebuilt or completed tables when used), the bivariate binomial GLMM, Wald CIs on the logit scale, the fallback rule, the delta-method DOR and LRs, heterogeneity from the between-study variances, rho and the prediction region (no Q or I²), the SROC curve, the Reitsma sensitivity analysis, Deeks' test rule, and the lme4 and metafor versions. The plan's default model settings are no longer reported as a conflict for DTA.
- **Tables and figures:**
  - Pooled diagnostic accuracy table; study-level table (index test, threshold, reference standard, TP/FP/FN/TN, sensitivity and specificity with exact CIs, and whether the 2x2 table was reported, rebuilt or completed); summary-of-findings table per 1,000 tested at the approved prevalence with the certainty of each component.
  - The intervention-characteristics table (Table 3) is not produced for DTA.
  - The SROC plot can be selected as a manuscript figure; figure titles name the paired forest plot and the SROC plot, each with its own Results sentence.
  - Appendix: PRISMA-DTA and PRISMA-DTA for Abstracts items with where each is reported; items the generator cannot write (clinical role, discussion, funding, abstract eligibility and risk-of-bias methods) are marked "Author to complete".
- **Checks:**
  - Final QC compares both canonical table rows (sensitivity, specificity) with the approved result and accepts the SROC figure hash.
  - R/40 registers the pooled sensitivity and specificity also as percents, every numeric value of the joint summary (DOR, LRs, counts, variances, sensitivity analysis), and each study's 2x2 counts and accuracy (percent).
  - The renderer registers the joint values as protected facts (`A<version>.dta.<field>`).
- **Not done here:**
  - R/34 tables on real DTA data are checked in the phase 6 pilot (R/34 Table 1 and 2 already handle one group per study).
  - The Web manuscript route has no risk-of-bias figure for any tool (R/37 figures are made only in the toolkit route); a QUADAS-2 figure in the Web manuscript is the same cross-tool gap.
- **Next (phase 6):** Web UI pilot in `local-data\dta-pilot` (port 3846) with the diabetes and prediabetes PDFs; pooled values must equal the toolkit reference.

## 16. Phase 6 result (2026-12-23)

Web UI pilot in `local-data\dta-pilot` (port 3846), run through the visible web app; question: ADA diabetes risk test for undiagnosed type 2 diabetes and prediabetes.
- **Exit criterion met.** Pooled values equal an independent lme4/metafor reference computed from the same 2x2 tables:
  - GLMM, reduced model (k = 2, uncorrelated random effects): sensitivity 62.4% (30.0–86.5), specificity 70.7% (50.1–85.3); prediction intervals 15.3–93.9 and 35.3–91.4; DOR 3.99 (0.80–20.07), LR+ 2.13 (0.95–4.74), LR− 0.53 (0.22–1.29).
  - Reitsma sensitivity analysis: 61.4% (19.5–91.3) and 70.9% (41.6–89.3).
  - 2x2 tables: Doddamani 2021 reported (7/25/12/116); Woo 2017 rebuilt from reported 0.80/0.57 (76/568/19/752).
- **Path covered:** search, screening, full text (3 included), AI extraction, harmonisation, human verification, QUADAS-2 (AI drafts accepted), analysis plan and result, protocol amendment, GRADE-DTA (both very low), summary of findings at the median prevalence 9.3% (range 6.7–11.9%), manuscript (Word file, version 59, "Manuscript for approval"). R/40 release check not run (paid; run only when asked).
- **Toolkit fixes from the pilot (all generic, with tests):**
  - A PDF already attached to another report is refused; an upload is refused when the selected report changed after the file was chosen; the saved notice names the report.
  - A DTA source row with only sensitivity or only specificity is completed from exactly one matching companion row (same threshold, group sizes, timepoint, index test and reference standard).
  - Step 4 says why a set cannot be pooled (one study, different definitions, no measure, narrative only, no timepoint); Step 3 says what must match for pooling; the harmonisation lock message says how to reopen verified rows.
  - The no-comparison option names diagnostic accuracy; DTA, SENS and SPEC are in the default single-group list.
  - DTA methods text on plan and result versions; plain-language next action; record IDs (SCR_000396) kept in plain text.
  - The manuscript worker loads `web/R/protocol_certainty.R` (summary of findings).
  - Manuscript: SROC figure recognised by its artifact name; the summary-of-findings table named in the tables sentence; proper names such as "American Diabetes Association" keep their capital; the PRISMA-DTA appendix is carried in the frozen layout and printed after the figures; verified test thresholds ("score of 5 or more") count as approved numbers in the AI Discussion; the narrative-synthesis timepoint is lower-cased mid-sentence.
- **Findings (not fixed; need a decision or are outside DTA):**
  - The PubMed search missed three benchmark studies that call the test a "screening score/tool"; there is no import from other sources.
  - Woo: the AI took 0.57 from Table 3, not 56.7% from Table 2, so TN is 752 rather than the benchmark's 749. By design there is no manual number entry.
  - Narrative-only sets in a quantitative manuscript are not reported in Results (Scanlan prediabetes 77.8% / 41.7%); the AI Discussion asks the author for them. This is a mixed-synthesis limitation for every measure.
  - Scanlan (narrative only) has no QUADAS-2 rows.
  - The manuscript start says "about a minute" but took about 2 minutes with no progress; raw column names (version_id, analysis_id, stage) show on the analysis results page.
  - AI search generation is not deterministic (first run needed review).
  - Tests: `manuscript_revision` fails also on main ("archived section cannot be isolated"); `c1_fixture` needs C1_TEST_LIBRARY; `numeric_source_locations` passes only under R 4.6 (the runner starts it under R 4.3.3).
- **Next (phase 7):** regression, PROJECT_STATUS, PR; merge only on PM approval.
