# ANALYSIS — A sensitivity analysis may add studies — 2027-01-02

Branch `feature/composite-sensitivity`. Found on a trial copy of the real
review: main analysis of 2 studies, sensitivity analysis adding 3 more.
- R/26 never finished when two analysis sets had the same first 31 characters
  (Excel sheet names): an endless loop. It now numbers them as R/28B does.
- R/26 already built such sensitivity sets (main group plus added studies), but
  the web plan accepted only subsets. A SENSITIVITY plan is now accepted when
  R/26 recorded that exact main group as its parent. Every other linked
  analysis is still a subset; methods and approvals are unchanged.
- "Nonrandomized" was read as a randomized trial in R/26 (design "Mixed", plan
  refused) and R/36 (RoB 2 instead of the observational tool). Same rule now as
  the scientific QC: non-, not and quasi-randomized are not randomized trials.
- Choosing such a set fills in the role and its approved main analysis.
Tests: new `composite_sensitivity`, `composite_sensitivity_plan`; `design_class`
extended; full suite 144/144 PASS. No paid check run.

# EXTRACTION — The engine's own order, with the proposed analysis in words — 2027-01-02

Branch `feature/engine-order-proposal`. PM rule: except for the UI, the process
follows the original engine. After R/25 the engine goes R/25A (proposal), R/25B
(checking table), human verification, R/26, R/27. The web guide had sent the
researcher to a web-only step instead: finding all PDF results again and ticking
them one by one (167 in the real review).
- The guide, the approval box and the Start button follow the engine's order.
- New card "Proposed main analysis": which studies are combined, which are shown
  separately and why, read from the saved R/25A tables. Display only.
- Choosing results by hand is closed under one line. It stays for network,
  narrative and other questions; versions that already use it are unchanged.
- No engine, adapter or database change. R/25B covers the primary outcome only.
Tests `evidence_workflow_guide`, `evidence_ux_followups`; full suite 142/142 PASS.

# EXTRACTION STEP 2 — The PDF search saves itself — 2027-01-02

Branch `feature/step2-result-autosave`. Step 2 was the only Start button not
connected to the existing automatic save, so the finished search waited
unnoticed in Step C. It is connected now. If the page was left meanwhile, a
Save button appears in Step 2 in place of the search button. After a partial
search the page asks for the next run by name, and the approval box follows a
running, unsaved or failed step. Test `evidence_workflow_guide`; full suite 142/142 PASS.
No engine change, no paid check run.

# APPROVAL — The next step appears where you approve — 2027-01-02

Branch `feature/next-step-after-approval`. After an approval the page looked
unchanged: the guide at the top changed, but Step B still showed the finished
step. Now the approval box and the end of the page name the next step with a
Start button, and Step B selects that step. Steps with an AI cost have no such
button. A rejected version says so instead of offering a step. The server
decides what is started, once.
The extraction and risk-of-bias approvals now wait for the work of their stage:
until then the page names the open step (AI extraction, studies, results, common outcomes,
plan, numbers, outputs; or domain judgements).
Test `evidence_workflow_guide`; full suite 142/142 PASS. No engine change,
no paid check run.

# STUDY NOTES — Notes become follow-ups — 2027-01-01

Branch `feature/study-notes`. Full-text notes were kept but read by nothing
later. New module `study_notes` (R + ui):
- Fixed rules (no AI, no cost) find five kinds of follow-up in the notes of
  included studies: shared patients, sensitivity analysis, protocol deviation,
  question for the authors, check before pooling. More can be added by hand.
- Studies that share patients cannot be pooled together: checked when a
  pairwise or network plan is saved, when it runs, and for the manuscript.
- A sensitivity analysis is done only when its approved result exists; it can
  otherwise only be "not done" with a reason.
- The manuscript plan waits until all are settled and freezes them. Methods
  gets fixed sentences (same records for draft and R/40 check), the Discussion
  one limitations sentence. Manuscripts without follow-ups are unchanged.
- The list is on the Meta-analysis, Network and Manuscript pages; the note is
  shown beside the extraction and risk-of-bias tables.
- Answers are append-only audit events, so there is no database migration.
- Tests `study_notes`, `c2_reconciliation`; full suite 142/142 PASS (three
  re-run after a fix). No paid check run.

# REVIEW LIST — "Li 2022" opens Li 2022 — 2027-01-01

Branch `fix/author-year-search`. The search box matched pieces of words, so
"Li 2022" also found Chait 2023 (DOI) and Gallitto 2024 (note), and no report
opened. A first author and a year now name that report alone; every other
search works as before. Test `evidence_workflow_guide`.

# SEARCH — Revise search concepts after the plan is approved — 2026-12-26

**Scope.** Branch `feature/revise-search-concepts`. Found in the real
F/BEVAR review: the created searches missed common wordings (FB-EVAR,
fenestrated stent graft, complex EVAR, t-Branch), but once the plan was
activated the page had no way to change the search concepts.
- Search & Import now shows "Revise search concepts" after activation,
  filled with the approved concepts (new read request `search_concepts`).
  The edit is saved through the existing reviewed route (manual concepts →
  new version → plan review → activation); the earlier version keeps its
  concepts, the approved plan is unchanged, and a final registration
  decision is carried forward.
- Test `search_concepts_revision`; regression UI and pipeline tests pass.

- Follow-ups from the real run (branch `fix/search-draft-guide`): a version
  with revised concepts guides to approval on Search & Import and refuses
  search generation until approved; configuration review is not carried
  onto it; green ring on every checkbox; the draft guide button got its own
  id (shared id left "Continue to Studies" unbound) plus a test that fails
  on one button id in two outputs; the revise card is open below the
  created searches.
- CENTRAL plan version 2 (toolkit change): opens with the paste-ready
  Search Manager strategy in standard Cochrane syntax, step-by-step actions
  kept as the alternative with the same numbers; validator checks it. Test
  `central_paste_ready`. Full suite 137/137 PASS (0b0eb23). No paid R/40
  re-run: R/40 checks manuscripts, not searches (PM, 2026-12-26).
- F/BEVAR v4 searches: added terms kept; PubMed 2,882 records (AI QC added
  "Aortic Dissection"[Mesh] and "aortic aneurysm" free text).

- Later the same day: activation decides only open gates and unchanged
  concept saves are refused ("Gate decision is immutable" on a revision
  equal to an approved version); running Search & Import steps show a
  spinner, percentage and elapsed time; PubMed retrieval reports progress
  through an engine progress file (srma_report_progress); R/16 parses
  records per 250-record chunk document, in parallel for 1,000+ records:
  3,151 real records 290 s -> 15 s (31 s sequential), identical records.
  Tests `pubmed_parse_parallel`, extended `b1_pipeline_ui`,
  `search_concepts_revision`.

- Merged as PR #22 and #23 (2026-12-27). Then: the PubMed retrieval step
  shows the record count ("3,151 PubMed records retrieved."), read from the
  job's integrity-checked download report (web_pubmed_counts); a search
  count that differs from the records read is stated. The view now lists
  each file's job, so "View PubMed result files" selects the right file.

- Merged as PR #24. Then: opening a review selects the newest version
  unless it is an unapproved review plan draft and approved work exists
  (srma_default_version); a draft just saved is still selected.

- Merged as PR #25. Then: a manual database export split into parts
  (Web of Science up to 1,000 records per export) can be chosen as several
  RIS files; they are combined into one export (web_combine_ris: bytes kept,
  later byte-order marks dropped), duplicates and parts without records are
  refused, and the notice gives the file and record count. On the real
  review the three WoS parts combine to 2,665 records, identical to a manual
  combine.

- Merged as PR #26. Then: Search & Import lists the manual database
  exports saved in the selected version ("Saved database exports in this
  version: n of N"), with file names, size and records
  (web_database_uploads, following each upload's source version).

- Merged as PR #27. Then: a chosen export file is named as "Not saved yet"
  until Save export as new version (now the primary button) is clicked;
  the unchecked-version status names the Check database inputs button.

- Merged as PR #28. Then: export-upload versions carry the approved plan
  (versions$plan_approved: plan review approved, not a concept draft) and
  name their source version; they no longer offer "Prepare search concepts",
  and Search & Import shows the search and PubMed retrieval of the version
  they were saved from (the database check stays per version). Real review:
  all five databases READY on v9 (PubMed 3,151, Embase 4,977, CENTRAL 51,
  WoS 2,665, Scopus 3,796).

- Merged as PR #29. Then: Search & Import run buttons (create searches,
  retrieve PubMed, check database inputs) turn grey and unclickable once
  done in the version ("✓ ..."), say "(running)" while running, wait for
  the earlier step, and a stale click is refused; the end of the page
  names the next step and, once the check passes, offers Continue to
  Screening & Evidence (srma_search_steps, srma_step_button).

- Merged as PR #30. Then: Screening & Evidence follows the workflow: a step
  guide at the top (seven stages, done ones ticked, one "Now" action from
  web_b2_ui_now), "1. Start" only on the checked input version (else "Open
  the screening version"), an evidence version opens by itself (Reload is a
  link), sections A Approve / B Run / C Save, the same next step at the
  end; "Prepare records for screening" is now "Combine records and remove
  duplicates (no AI cost)", AI screening is marked "(AI cost)". Full suite
  139/139.
- Merged as PR #31. Real review: screening started (v10), combine and remove
  duplicates gave 14,640 → 9,006 removed → 5,634 to screen (v11); AI
  Reviewer 1 screening running (about USD 0.00024 a record).
- Then: the screening version shows "Records found and duplicates removed"
  (records per database, total, duplicates removed, records to screen) from
  the saved search_and_deduplication_counts.csv (web_b2_search_dedup_counts,
  web_b2_dedup_summary_rows); before, these numbers were only in files.
  R/17's text report listed only PubMed/Embase/CENTRAL; it now lists every
  enabled database from the same counts as the CSV (engine manifest hash
  updated; no change to records or counts).
- AI title/abstract screening sends 6 requests at a time (was 4; 6 is the
  built-in maximum) in config/agent_screening.yml, for new projects (each
  project keeps the policy copied at creation). PM decision 2026-12-28 after
  comparing models: keep GPT-6 Luna (Astra is slower per token and costs
  about 60-80 times more for this task).
- Full-text PDFs (PM request, branch `fix/fulltext-guide`): "Find free PDFs"
  (`find_free_pdfs`, `web/adapter/free_pdfs.R`) looks up OpenAlex and Europe
  PMC by DOI/PubMed number, downloads from the NIH open-access store or the
  free link, and adds a PDF only when its text has the title plus DOI or
  first author. Sites that refuse programs are not worked around; the rest
  is a list with reason, link and upload button. The guide now asks for
  PDFs, then decisions, then one approval. F/BEVAR trial: 1 of 10 added,
  7 free but blocked by the publisher, 2 without a free copy. Tests
  `free_pdfs`, `evidence_workflow_guide`; full suite 140/140 PASS. No paid
  R/40 re-run (full-text step only).
- Saving a PDF took about a minute (PM report, branch `fix/fast-pdf-upload`):
  every save copies and checks the whole saved version (286 MB in the F/BEVAR
  review). Same files and same checks, done faster: compiled private-key
  search, one-pass formatting of large tables (byte-identical file), hashes of
  new copies remembered, database info reused for unchanged search inputs.
  Click to ready page on a copy of that review: 62 s before, 19 s after.
  Uploads also accept any PDF file name, show a suggested one ("Rastogi
  2024.pdf") and point out a PDF without the report's title. Test `fast_save`.
- Approval before its turn (PM report, branch `fix/approve-when-ready`): while
  screening or full-text decisions are missing, Step A shows "Nothing to
  approve yet" with what is missing instead of the approval form, and the
  page refuses an early approval. After the AI full-text review the guide
  asks to compare its suggestions with the PDFs. Test
  `evidence_workflow_guide`; full suite 141/141 PASS.
- Recording full-text decisions (PM report, branch `fix/lock-finished-step`):
  a finished AI step is locked in Step B while its result is in the version
  and cannot be started (and paid for) again; the review opens on the decision
  fields, shows the AI suggestion and the PDF button beside them, and search
  finds "Rastogi 2024". PDF Result Discovery keeps its own button rules.
- Saving one decision took about 18 s plus 10 s until the page was ready
  (real review, 280 MB a version). Now about 6 s plus 4 s from the second
  save after an app start: untouched tables keep their saved text, the
  working copy is moved instead of copied, the engine is asked again only
  for a changed plan, files are searched for private keys once per content,
  and an opened version is read once. Hash and key checks are unchanged.
  Test `fast_save`; full suite 141/141 PASS (one test double corrected and
  that test rerun).
- Full-text review shows "Your saved decisions" beside the decision fields and
  the Save button (PM request): saved reports newest first with decision,
  reason, note and time, then the reports still to decide; a button opens the
  report. Test `evidence_workflow_guide`; full suite 141/141 PASS.
- Human screening decisions in plain words (PM feedback on the numbered
  policies): the choices no longer carry circled numbers that the text referred
  to while the list hid two of them. "Step 2" and "Step 3" are one closed
  optional section (extra bulk exclusion); the Excel steps are listed 1-2-3.
  The guide names the human decisions before the approval, and no longer names
  the paid study-design step as the next step. Policy codes, the workbook and
  the import checks are unchanged.

**Next.** Real review: when AI Reviewer 1 finishes, Human Reviewer 2
title/abstract decisions.

**Earlier next.** Real review: start screening on v9, approve the start, combine and
remove duplicates; estimate the AI screening cost before running it. Before
that: upload Embase/CENTRAL/WoS/Scopus RIS, then Check database inputs.

# KM — Hazard ratio rebuilt from Kaplan–Meier curves — 2026-12-25

**Scope.** Branch `feature/km-reconstruction`. Plan
`docs/KM_RECONSTRUCTION_PLAN.md`, approved by the PM on 2026-12-25 (D1–D5);
implementation changes in its section 11.
- Engine: `R/utils/km_reconstruction.R` (own Guyot 2012; Cox HR with Wald
  95% CI; PH note; PASS/WARN/FAIL; deterministic). R/26 turns a verified
  km_curve row into a reported HR marked KM_RECONSTRUCTED; R/27 pools it.
- Extraction: schema km fields, R/25 prompt v6 rule 7h, discovery wording.
- Web: HR suggestion and harmonization rule, editable km fields, CSV upload
  of digitized points with checksum (option B), overlay of the rebuilt
  curves on the read points with the check result, PDF of the study,
  verification refused for an unusable curve, analysis-plan suggestions
  (reported HR first; sensitivity analysis without rebuilt HRs).
- Manuscript: methods sentence, legend note, certainty-card note.
- Validation: km_engine, km_r26_r27, km_web, km_manuscript and the related
  regression tests passed. Simulated HR 0.6, 200 per group: true log HR
  -0.362, rebuilt -0.361.
- AI replay `b2_ai_replay_km` (synthetic PDFs with a drawn KM figure and
  risk table; live-recorded with PM approval): the AI read the points and
  the risk table, the check passed (largest gap 0.007) and R/26 rebuilt
  HR 1.674 (1.191-2.352) against 1.645 from the simulated individual data.
  b2_ai_replay and b2_ai_replay_dta re-recorded for prompt v6 and pass.
- Defects found by the replay and fixed: a time-to-event row with a
  reported HR was refused as "binary raw inputs" (the check matched
  "event"; pre-existing); a KM row in a result the AI labelled binary was
  refused HR. Recording from a worktree may name the key file with
  SRMA_AI_RECORD_ENV_FILE.

**Next.** Run the full suite, then push.

# TEST SUITE — Tests follow the current product; five defects fixed — 2026-12-23

**Scope.** Branch `fix/test-suite`, merged as PR #15 (96de5a7). The full
test run `Test-SRMA-NMA.ps1 -All` now passes: 123 passed, 0 failed, 25
scripts listed in `web/tests/not_standalone.txt` are not run on their own.
- Real defects fixed: revision section lookup used a partial match; the
  download label showed a name; gate decisions saved without a reason; a
  manually drafted manuscript had no way to reach review; section-editing
  Word manuscripts had no tables or figures (one table per analysis and the
  figures with their legends are added again).
- C1 fixture screens through AI Reviewer 1 with the replay server
  (`web/tests/ai_replay_start.R`; synthetic answers authored by
  `web/tests/fixtures/c1_screening/author_responses.R`, not model output)
  and Human Reviewer 2 via the Excel round trip.
- C2/C3 chain ends at the R/40 approval guard (approval without R/40 is
  refused). Invalidation after a changed analysis or extraction is still
  checked, including the DOWNSTREAM_MANUSCRIPT_INVALIDATED audit rows.
  c2_ui, c3_invalidation, c3_reconciliation and c3_ui need an approved
  quantitative manuscript and are not run until R/40 can be replayed.
- Local app library (`web/.library`, not versioned): officer, flextable,
  xml2, rentrez, dotenv and purrr added for R 4.3.3, so the Word and
  PubMed guard tests run in the app runtime.
- The earlier paid R/40 result predates these toolkit changes.

**Next.** R/40 AI replay so the approval and Final QC chain is tested
without paid calls; then one paid R/40 check; then Final QC speed.

# DTA — Diagnostic test accuracy meta-analysis — 2026-12-22

**Scope.** Branch `feature/dta` (from main 5f354ac). One index test against
one reference standard at one threshold per analysis; Reitsma bivariate
model; QUADAS-2; PRISMA-DTA; GRADE-DTA for sensitivity and specificity.
- Methods standard: Cochrane DTA Handbook 2.0 (2023), PRISMA-DTA (2018).
- Benchmark (PM approved): Vera-Ponce 2026, Prev Chronic Dis 23:E83
  (public domain), ADA diabetes risk test. Notes, 2x2 data and the
  reproduction script are in `local-data\dta-pilot-pdfs` (BENCHMARK.md).
  metafor rma.mv (logit sens/FPR, UN, REML) reproduces the paper:
  diabetes k=7 sens 0.783 (0.626-0.886), spec 0.639 (0.511-0.750),
  DOR 6.39 (4.54-9.00); prediabetes k=3 reduced model (rho 0) DOR 4.86
  (2.40-9.87). No new R package needed.
- Open PDFs: Woo 2017, Doddamani 2021, Abdelmoniem 2024, Scanlan 2018.
  Poltavskiy 2016 and Gamston 2020 are author manuscripts (no PDF in the
  PMC open-data bucket).
- Plan approved (docs/DTA_IMPLEMENTATION_PLAN.md): GLMM primary, Reitsma
  sensitivity analysis; 2x2 rebuild from reported sens/spec allowed;
  SoF prevalence = median with range.
- Phase 1 done: R/26 2x2 rules, R/utils/dta_engine.R, R/27 DTA pair
  (test dta_engine).
- Phase 2 done: Deeks' test (k >= 10), paired forest plot, SROC plot;
  R/28, R/28B and R/33 handle the sensitivity/specificity pair.
- Phase 3 done: R/25 prompt v5 and schema DTA fields, PDF discovery kind
  diagnostic_accuracy, Web harmonisation/verification labels, analysis
  adapter contract for the pair with SROC, result screen, Korean text;
  tests dta_web and b2_ai_replay_dta (synthetic DTA fixture, live-recorded
  once; correlation fixture re-recorded).
- Phase 4 done: QUADAS-2 in R/36/R/37 (D1-D4, applicability A1-A3,
  Low/High/Unclear, figures) and the Web RoB vocabulary; GRADE-DTA rated
  separately for sensitivity and specificity; summary of findings per
  1,000 at the median prevalence (range shown, researcher may change it).
  R/36 no longer stops on an unclassified design.
- Phase 5 done: Web manuscript text, Methods records, tables (pooled accuracy,
  study 2x2, summary of findings), SROC figure, PRISMA-DTA appendix; Final QC
  and R/40 handle the pair (test manuscript_dta).
- Phase 6 done (2026-12-23): Web UI pilot in local-data\dta-pilot; pooled
  sensitivity 62.4% and specificity 70.7% (k = 2, reduced GLMM) equal the
  independent lme4/metafor reference; Word manuscript version 59. Generic
  fixes and findings are in plan section 16. Next: phase 7 (regression, PR).

# TABLE2 / AI-REPLAY — Analysed groups in Table 2; AI-response replay test — 2026-12-22

**Scope.** Branches `fix/table2-groups` (from main bc338ac) and
`feature/ai-replay` (on top of it).
- Table 2 lists only the study groups whose results were analysed. AI
  extraction (R/25, prompt v4) gives each outcome row `source_group_index`
  (position in the study's groups; "1;2" for a comparison; empty for the
  whole sample) and keeps its n. The Web writes the analysed groups for R/34;
  a study is filtered only when all its analysed rows have a valid index,
  otherwise every group is shown as before. Checked on a copy of the COR
  pilot (8 groups -> the 2 healthy-control groups, with a Group column) and
  by live R/25 on the 2 pilot PDFs (6 rows, all with correct group and n).
- AI-response replay test `b2_ai_replay` (free): a local server
  (`web/tests/ai_replay_server.R`) answers the OpenAI calls from recorded
  responses in `web/tests/fixtures/ai_replay/` (3 synthetic PDFs, 4 RIS
  records). It runs the B2 flow from upload to READY: AI screening, Human
  Reviewer 2 Excel, AI eligibility, AI extraction with group links, PDF
  result discovery, harmonisation, independent verification, AI risk of
  bias. All AI endpoints go through `R/utils/ai_endpoint_utils.R`; the
  replay URL is honoured only as `http://127.0.0.1:<port>/v1`.
- Paid live AI check (developer only, not in the researcher UI):
  `Test-SRMA-NMA.ps1 -Tests "b2_ai_replay --live"` sends every request to
  OpenAI (13 calls, about 14k input / 9k output tokens) and prints the token
  sums; `--live --update` also replaces the recordings. Live runs tolerate
  extra AI rows but require every PDF result with its own group and n.
  Passed on 2026-12-22.
- Existing projects: snapshots have no saved extraction schema, so a new
  extraction picks up the `source_group_index` field.

# CLEANUP — Known defects and failing tests — 2026-12-22

**Scope.** Branch `fix/cleanup` (from main b7c8684, after COR was merged as
PR #10). Clears the follow-ups left by the PROP, MEAN/IR and COR pilots and
the tests that also failed on main. No paid AI.
- `baseline` failed on main: it compared four Web files (evidence x3,
  service.R) with the frozen engine manifest, but the app pins them by the
  approved development overlay (`web_register_engine`). The test now uses
  the same rule; scientific files stay pinned by the manifest itself.
- R/12 (search-strategy check, "Check search strategies") did not parse
  since c2dd769 (2026-10-09): two CENTRAL regex strings used `\s` for
  `\\s`. Fixed, with a regression test in `baseline`.
- Edit review wizard: Save (last step only) did not read the last step's
  inputs, so edits to databases or search dates were dropped from the new
  version. Save now captures the current step. `b1_ui` rewritten for the
  current topic-seed New Review and a multi-step edit (fails without the
  fix).
- `b2_e2e` ran canonical B2 units in the app library (no tidyr/purrr) and
  edited screening rows on the page, which the current flow refuses. It now
  uses the scientific runtime and checks the refusals; later B2 stages need
  an AI-provider test seam (not built).
- A correlation bound inside (-1, 1) that rounds to 1 gets more decimals
  (0.9999) or ">0.9999" in the manuscript, Table 3 and the results page.
- Table 2 listed every extracted group of a study (fixed later, see
  TABLE2 / AI-REPLAY).
- Not addressed: older tests outside the standard set (a full run on
  2026-12-22 had 38 failures, e.g. operator-acceptance scripts that need
  arguments, PostgreSQL, Word packages in the app runtime, older UI flows).
  The PM decided a full run is not needed; standard set and related tests
  pass.

# COR — Correlation-coefficient meta-analysis — 2026-12-22

**Scope.** Branch `feature/correlation` (from origin/main b746450) adds the
correlation coefficient as a one-sample measure next to PROP/MEAN/IR:
- Data type `correlation`: r in `effect_estimate`, N in `intervention_n`,
  measure `COR` (no new field). R/26 requires |r| < 1 and N >= 4.
- Pooled as Fisher's z (metafor ZCOR, variance 1/(N-3)), REML with
  Knapp-Hartung, back-transformed with tanh; tau-squared on the z scale.
- No P value or comparator wording (CI reported, written "a to b" because r
  may be negative); forest plot marks r = 0; GRADE starts High; Hoy 2012 tool
  applied to each study's estimate (v1; JBI analytical cross-sectional is a
  possible later refinement); Egger applicable (z SE depends only on N).
- R/25 extraction rule 7e (prompt v3): never derive r from R2, a regression
  coefficient, a t or P value. PDF result kind `correlation`.

**Done.** Engine (R/25-R/28B, R/36, publication
forest; the single-group forest now leaves a row between the axis label and
the heterogeneity line), Web evidence/analysis/GRADE screens with Korean
strings, manuscript text/tables and statistical methods. Tests:
correlation_engine (exact agreement with metafor), correlation_web; related
suite passes (b2_e2e and b1_ui fail on main as before).

**Pilot (web UI, paid AI, R/40 final check skipped as for MEAN/IR,
2026-12-22; port 3845, `local-data/cor-pilot`, PDFs in `cor-pilot-pdfs`).**
Salivary vs serum ferritin correlation; benchmark: 2026 scoping review on
saliva for nutrition and inflammation (PMC13112399), ferritin k=4, pooled r
0.47 (0.21-0.67), metafor random effects after Spearman-to-Pearson
conversion. PubMed 149 records -> 6 to full text (5 open-access PDFs, 1 not
retrieved) -> 2 included (Alpdemir 2018, Canatan 2012). Excluded: Guo 2018
(only a curve-fit R2), Franco-Martinez 2021 (Spearman only; plan decision:
Pearson only), Dyachenko 2025 (no serum ferritin). Haji-Sattari 2019 is not
in PubMed. One estimate per study: the healthy-control groups (r 0.55, n 40;
r 0.842, n 34). AI extraction typed the rows as correlation/COR with r and N
and skipped Spearman groups. Pooled r 0.725 (Knapp-Hartung 95% CI -0.995 to
0.9999; k=2), I2 84%; matches metafor exactly. Hoy RoB high for both; GRADE
very low. Screening cost $0.025; recorded tokens 205k in / 83k out.
- Toolkit fixes from the pilot (generic, tested): plan approval failed with
  "Canonical human-decision verification failed" when a decision removes and
  re-adds the same eligibility statement and another decision sets a
  one-element list (YAML round trip; hd_composed_verification); manuscript
  review question and Hoy wording for correlations; GRADE hint lists
  correlation.
- Follow-ups (not fixed): an r upper limit like 0.9999 prints as 1.00/1.000;
  Table 2 lists every group of a study, also groups not analysed (as noted
  for MEAN/IR).

**Next.** Push/PR when the PM asks.

# MEAN / IR — Single-group mean and incidence-rate meta-analysis — 2026-12-22

**Scope.** Branch `feature/single-group-mean-rate` (from origin/main bf57543)
adds two single-group measures next to PROP, reusing its infrastructure:
- `MEAN`: one group's mean, SD and N (data type `single_mean`), pooled on the
  raw scale (metafor MN), REML with Knapp-Hartung; unit carried with results.
- `IR`: events per person-time of one group (data type `incidence_rate`, new
  field `intervention_person_time`, unit such as person-years), pooled on the
  log scale (metafor IRLN; 0.5 added only to zero-event studies), reported
  per 100/1,000/10,000/100,000 units (smallest multiplier giving a crude rate
  of at least 1). Studies with different units are not pooled.
- No P value or comparator wording; GRADE starts High; Hoy 2012 tool applied
  to each study's estimate; Egger not applicable for rates.

**Done (commits 92283bb, f4d75a5, 1995ad2).** Engine (R/25-R/28B, R/36,
publication forest), Web evidence/analysis/GRADE screens with Korean strings,
manuscript text/tables and statistical methods. Tests: single_group_engine
(exact agreement with metafor), single_group_web, manuscript_single_group.

**Pilots (web UI, paid AI, AI final check R/40 skipped by PM decision,
2026-12-22).**
- IR (port 3843, `local-data/ir-pilot`): TB incidence after ART start in
  Ethiopia. PubMed 381 -> 53 to full text (6 open-access PDFs) -> 4 included
  (Temesgen 2019, Beshir 2019, Endalamaw 2018, Assefa 2014; Ahmed 2018 and
  Alene 2013 excluded: follow-up from HIV-care enrolment, not ART start).
  Beshir and Assefa person-time DERIVED from the reported rate. Pooled 3.13
  per 100 person-years (1.38-7.08), PI 0.53-18.43, I2 90%; matches metafor
  exactly. GRADE very low. Benchmark 4.76 (k=11) is not comparable: it
  includes pre-ART time, and its table swaps Assefa's and Alene's counts.
- MEAN (port 3844, `local-data/mean-pilot`): serum 25(OH)D in Vietnam.
  PubMed 37 -> 8 to full text (5 PDFs) -> 2 included: Chuc 2019 (ng/mL
  converted x2.496, DERIVED) and Poh 2016 SEANUTS Vietnam (SD = SE x sqrt(n)
  from survey-weighted SE, DERIVED; BJN 2013 is a duplicate report). Young
  2023 (medians only) and Laillou 2013 (geometric means only) excluded.
  Pooled 68.75 nmol/L (95% CI -89.25 to 226.75; k=2, Knapp-Hartung df 1),
  I2 99%; matches metafor exactly. GRADE very low. Benchmark (Dunlop 2025,
  k=6, 57.13) used studies without open full text.
- Toolkit fixes from the pilots (generic, tested, re-pinned): line-break
  regexes ("[\\r\\n]" matched r/n); PubMed/CENTRAL free-text terms quoted
  unless plain words (25(OH)D broke an OR block: 21 instead of 37 records);
  derived-value message names the row; protocol/manuscript pages read an
  analysis version as its evidence version; GRADE hint; acronym-safe
  lower-casing in manuscript sentences and titles; no spelled-out numbers in
  AI prose; one-arm Table 2 for single cohorts; Step 3 allows MEAN/PROP
  for AI-mislabelled continuous/binary results and names rows verified
  before Step 3; Meta-analysis page preselects the newest finished run;
  3-digit formatter no longer prints "307.".
- Follow-ups (not fixed): Table 1/2 still use unverified AI
  characteristics (with a note) and list AI subgroup rows as arms; AI RoB
  D5 judged inconsistently across IR studies; with k=2 the Knapp-Hartung
  CI and PI of a mean can fall below zero (reported, not changed);
  pre-existing test failures b2_e2e, b1_pipeline, b1_ui (also fail on the
  branch base). Recorded token use (partial): IR 437k in / 193k out, MEAN
  125k in / 59k out; screening USD 0.08 / 0.007; see the OpenAI Usage page
  for the full cost.

# PROP — Single-group proportion (prevalence) meta-analysis toolkit — 2026-12-21

**Scope.** Branch `feature/proportion` (from origin/main 5cc1bc5) adds a third
MA type next to pairwise and network MA: pooling a single-group proportion
(prevalence) across studies. Measure `PROP`: logit transform (escalc PLO),
REML with Knapp-Hartung, back-transformed to percentages; inputs are the
number with the outcome and the number assessed (`raw_proportion`). Risk of
bias uses the Hoy 2012 prevalence tool (D1-D10; overall Low/Moderate/High).

**Pilot (web UI, port 3842, data `local-data/prop-pilot`).** Benchmark:
diabetic retinopathy among adults with diabetes in Ethiopia (Wondmeneh 2024,
Sci Rep). PubMed 99 records -> 30 to full text (16 retrieved, 14 not
open-access) -> 12 included; 9 report counts and were pooled, 3 report
percentages only. Pooled 26.4% (95% CI 19.2-35.1), PI 9.1-56.2, I2 95%, k=9;
an independent metafor recompute matched exactly. GRADE: Low (risk of bias,
inconsistency). Manuscript v130 generated; AI final check run twice.

**Toolkit fixes found by the pilot (all generic, tested, re-pinned).**
- Engine/evidence: PROP in R/26-R/28B, R/25, R/36, R/37, forest plots; PDF
  discovery accepts proportion results; cross-sectional/survey designs are
  Observational; RoB domains listed D1-D10 in order; R/28B group folder names
  sized to the real path (Windows 260-character limit).
- Evidence workflow: the stale-version guard only blocks edits when a newer
  version descends from the same branch; the RoB bulk panel says which
  judgements still need the reviewer's own entry.
- Analysis and protocol: results shown as pooled proportion (%) without a P
  value; "One group, no comparison" protocol option; GRADE starts High for
  pooled prevalence; GRADE card in %.
- Manuscript: no comparator wording, P value or "statistically significant
  difference" for PROP (abstract, conclusion, review question, eligibility,
  results line, pooled table in %); single-group reviews omit the
  intervention table; R/40 registers PROP values x100, heterogeneity P and df.
- From the AI final check (apply to all MA types): GRADE methods say five
  domains were assessed (not all downgraded); a protocol amendment is
  described as adding the statistical/certainty sections and a retrospective
  one no longer claims a prespecified alpha; Results state how many included
  studies were pooled and list approved overall RoB judgements; Cochran's Q
  with df; continuity correction reported as not applied when no 0%/100%
  study; readable design phrases ("observational studies"); "Tables 1 and 2".

**Remaining final-check blockers are pilot/author items, not toolkit defects:**
AI-extracted Table 2 baseline values not verified (Zegeye hypertension,
Tsegaw female count); declarations/author placeholders; percentage-only
studies have no narrative results.
**Deferred (possible feature):** a narrative component for percentage-only
studies in a pooled review (verified reported % per study, SWiM-style).

**Tests.** New: proportion_engine, pdf_result_kinds, design_class,
r28b_group_dir, manuscript_proportion; extended: statistical_methods,
protocol_certainty, stale_version_guard, rob_bulk_accept, r40_dossier,
manuscript_abstract_registration. Pre-existing failures unchanged (b2_e2e,
c1_fixture, c1_extended, c1/b2/c2 reconciliation, c2_fixture, c2_resume,
c2_ui, c2_operator_acceptance, manuscript_revision, qc_r40_phase_b,
scientific_docx need fixtures or args).

# UX-M — Simplified researcher UI (modify copy only) — 2026-11-30

**Scope and authorization.** On 2026-11-30 the user, acting as PM, approved
usability fixes for non-coding researchers despite RC FEATURE FREEZE. Work is
done only in this copy (`SRMA-Web-Platform_modify/repo`); the original
`SRMA-Web-Platform/repo` and the RC1 snapshot are untouched. Baseline is the
same HEAD `51cd58d` plus the same uncommitted working tree as the original.

**UX-M #9 — New Review hand-off to Human Decisions (2026-12-03): FIXED, browser-verified.**
- Defect: after "Create review & prepare plan" the success notice flashed for
  ~0.5 s, was overwritten by the previously selected review's "plan is ready"
  notice, and the page stayed on the New Review form. Cause: the review
  selector lives only in the Dashboard renderUI (not re-rendered while hidden);
  the pending selection was cleared before the browser applied it, so the
  seed hand-off observer never fired.
- Fix (`web/ui/app.R`): pending review selection is cleared only when the
  browser reports it; the Dashboard selector prefers the pending review; after
  saving, the app shows the Dashboard so the selector switches, then the
  existing hand-off opens Human Decisions with a persistent progress notice;
  the plan auto-loader is paused during the hand-off. Overlay hash refreshed.
- Validation: headless Chrome (CDP) reproduction before/after — before: stuck
  on form; after: Human Decisions with the new review and its progress bar in
  ~8 s. The two "TEST ONLY UI flow check" reviews were archived via the UI.
- Environment fix (not code): the _modify `renv` project library was missing
  81 package links (runtime_probe DEPENDENCY_FAILED, so plan preparation could
  not be queued); `renv::restore()` relinked them from the local cache. The
  original repo's library has the same gap.
- Code review of the above (diff vs original repo) found and fixed: (a) a
  pending review selection could be re-imposed after the user picked another
  review — now cleared on any selector change; (b) the hand-off notice said
  "preparing" even when queuing failed — now shown only when queued.
- Archive fix (pre-existing defect): after "Archive entire review", polls for
  the archived review raised a red "This project is not accessible." that
  replaced the archive notice. `request()` now quietly skips project-scoped
  calls for reviews archived in this session (`archived_project_ids`).
  Verified in headless Chrome: notice stays "Review archived: …"; 0
  "not accessible" errors in the app log.
- Tests: web/tests dashboard_progress, context_bar, inpage_approvals,
  plain_language, steps_admin — all PASS (R 4.3.3 --vanilla, web/.library).
  All test reviews created for verification were archived via the UI.
- Follow-up defect (same day): plan preparation failed with "The generated
  draft changed the project identifier" because the Initialization Agent
  sometimes invents a topic-derived id instead of the seed id (2 of 3 runs
  passed). Fix in `web/adapter/initialization.R` (not hash-pinned; engine R/00
  untouched): restore the seed id in project_id/output_prefix/naming/search
  terms id, append a note to initialization_report.md, re-run canonical R/01
  validation; the strict identity assertion remains. Verified on the failed
  job's real draft (R/01 passed; ids restored).
- Next: user re-runs the SGLT2/AKI new review from New Review in the browser.

**UX-M #10 — End-to-end validation run (SGLT2i / postoperative AKI, PubMed only), 2026-12-04.**
Driven by Claude through the visible web UI (Chrome via CDP). Review
`review-6d8f65362342` (project 9c0da4ba…). Decisions entered by Claude are
labelled as such in every rationale/notes field. Toolkit defects found and
fixed generically on the way:
1. Protocol registration hard-blocked unregistered reviews. Added "Continue
   without registration" (reason 15-2000 chars + acknowledgement) to the
   registration card in `web/ui/app.R`; gate rationale "Registration status:
   Not registered". Downstream verified: R/38 never invents an ID and adds an
   author task; Final QC registration proof still requires "Registered" + ID.
2. Engine `R/11_generate_search_strategies.R` ignored `required: no` and ANDed
   every concept, so an approved "outcome terms not required" decision still
   put an AKI block in the PubMed query (45 vs 223 records). New rule:
   explicit `include_in_primary` wins; else if >=2 concepts are required only
   required concepts are combined; else all (old behaviour). Engine manifest
   hash and overlay `base_manifest_sha256` updated -> new engine
   `snapshot-c4f84b7673ceaeea`. (Side effect: a registration check without
   SRMA_WEB_DATA wrote one engine row into the default user DB
   %APPDATA%/R/data/R/srma-web/platform.sqlite; unrelated to project data.)
3. Loading a version after title/abstract finalization disconnected the Shiny
   session: an observer called `web_b2_selective_review_targets()` (asserts
   SCREENING stage). Added `web_b2_selective_review_targets_if_ready()` in
   `web/R/evidence.R`; the reviewer summary and queue observer in
   `web/ui/evidence.R` use it. Overlay hashes refreshed.
- Tests: the 5 UX-M UI tests PASS; b2_reconciliation / b2_e2e fail identically
  on the original repo (pre-existing environment issue).
- Run status: plan approved (v2), not registered (recorded), PubMed 223 ->
  222 deduplicated, AI screening 6/13/203, Human Reviewer 2 (Claude) on 19
  -> 13 include / 6 exclude, finalized (v7, full-text stage).
- BLOCKER: full texts. Only 1 of 13 PDFs could be obtained automatically
  (open-access direct link). Publisher sites block automated download; the
  remaining PDFs must be supplied by a person (institutional access).

**UX-M #11 — Validation run continued: full text -> extraction, 2026-12-04.**
The PI supplied 12 of 13 PDFs (SCR_000119 unobtainable). All work through the
visible web UI; every Claude entry is labelled in its notes/rationale.
- Full text: 12 PDFs uploaded (v8-v19), registered (v20), AI eligibility (v21:
  8 include / 3 exclude / 2 human review). Human (Claude) decisions checked
  against each PDF: 7 included (RCTs: Oosterom-Eijmael 2026, Li 2026 DAPA-CS,
  Pitta 2025 POST-CABGDM, Snel 2025 pilot; cohorts: Ruste 2026, Zhou 2026,
  Kolland 2026), 5 excluded (letter, journal-club summary, TAVR-mixed TriNetX
  cohort, 365-day ICD AKI outcome, all-surgery cohort), SCR_000119 "Not
  retrieved". Gate approved; finalized (included 7, assessed 12).
  Note: the SCR_000119 notes carry the generic tag "checked against the
  full-text PDF", which is inaccurate for that row (no PDF existed).
- Extraction: AI extraction, study selection 7/7, PDF result discovery (3
  batches, 167 results), 33 selected results, common outcomes saved. First-
  reviewer values entered by Claude from the PDFs (tables re-read as page images
  where text extraction was garbled; DAPA-CS AKI counts DERIVED from reported
  percentages; Snel stage-3 counts DERIVED from Figure 2 + text).
- Toolkit defects fixed generically (overlay hashes refreshed, parse PASS,
  app restarted):
  4. "Not retrieved" full-text status had no effect: R/24 forced Include/Exclude
     for every report, so PRISMA counted an unobtainable report as "assessed and
     excluded". `web/adapter/evidence.R` finalize_included_studies now withholds
     Human-confirmed "Not retrieved" rows (no PDF, not Include) from the R/24
     assessed set; R/35 then reports them as "reports not retrieved".
     Verified: final_full_text_eligibility 12 rows, included 7.
  5. Saving the Final Study Selection showed the title/abstract Excel import
     notice and reset the review section to Reviewer_2 (fell through the
     generic import branch). `web/ui/evidence.R` now passes
     return_kind FINAL_STUDY_SELECTION with its own success/failure message.
  6. PDF result discovery runs in batches of 3; a PARTIAL save told the user
     "some PDFs need checking. Do not run the AI again". The notice now says
     how many PDFs are done and to click "Find results in PDFs" again.
  7. Second-person verification (`row$.actor != actor`) could not be met on the
     local single-PC launcher (one identity, `local-researcher`). PI decision
     (2026-12-04): add a single-reviewer verification exception. `web_b2_verify`
     (`web/R/evidence.R`) keeps independent verification as the default; a
     self-verification needs an explicit choice plus a 15-2000 character reason,
     and records `.verification_mode` SINGLE_REVIEWER/INDEPENDENT and the
     reason. UI: collapsible "I am the only reviewer" option under the verify
     button (`web/ui/evidence.R`); request whitelist in `web/R/identity.R`.
     `web_c2_facts` (`web/R/manuscript_render.R`) adds the fact
     PROCESS.extraction_verification (counts; "report as a limitation") to
     Methods/Limitations drafting. Test `web/tests/single_reviewer_verify.R` PASS.
  8. Step 3 fixed each result's effect measure automatically (PDF-reported or
     "pending") with no Human choice, while the analysis set key includes the
     measure. Binary results reported only as counts stayed "pending" forever
     (never poolable) and one outcome split into RR/OR/pending sets. Step 3 now
     has an "Analysis effect measure" selector per result (default = previous
     or auto-detected measure); backend requires RR/OR/RD for binary and MD/SMD
     for continuous results, and a linked source estimate still cannot be
     relabelled. Test `web/tests/harmonization_measure.R` PASS.
  9. Lost update: a browser edit/verification saved from an older version
     (slow page reload) silently forked the history, so the newest version lost
     earlier edits (seen on 5 rows during this run; detected by auditing the
     stored values and re-entered). `web_b2_assert_latest_evidence` (in
     `web/R/evidence.R`) now runs before every browser `evidence_edit` /
     `evidence_verify` (`web/R/identity.R`); analysis/manuscript versions are
     ignored; message "Nothing was saved. Load the latest version". Test
     `web/tests/stale_version_guard.R` PASS.
  10. Engine: `safe_file_component()` in R/26, R/27 and R/28 had no length
     cap, so a descriptive analysis group label produced a 291-character
     Windows path and R/26 failed ("Cannot open file for writing"). Identical
     rule added in all three: slugs over 48 characters become a 39-character
     prefix + 8-hex md5 of the full slug (distinct groups stay distinct; R/27
     reads inputs via the manifest; R/28 recomputes the same slug). Engine
     manifest hashes and overlay `base_manifest_sha256` updated -> new engine
     `snapshot-ea833b92b05ef10c`. Slug consistency test PASS; R/26 completed.
  11. RoB domain/overall judgements were free-text boxes although R/37 only
     accepts tool-specific terms. They are now dropdowns (RoB 2: Low / Some
     concerns / High; ROBINS-I: Low / Moderate / Serious / Critical / No
     information); override is No/Yes (`web/ui/evidence.R`).
  12. R/26 finalization did not require fresh Step 4 synthesis outputs. After
     numeric verification the outputs were stale (source digest covers the
     outcome rows), extraction closed anyway, and Analysis then blocked with
     "Prepare or refresh the source-bound synthesis outputs" — impossible to
     fix at READY because synthesis execution is EXTRACTION-only. The
     finalize_extraction guard (`web_b2_guard`, `web/R/evidence.R`) now
     requires AUTO_PREPARED outputs whose digest matches the current packet.
     Test `web/tests/synthesis_fresh_guard.R` PASS. This run re-branched from
     the last verified extraction version (v236 -> outputs v289), re-finalized,
     and re-entered RoB from the saved AI proposals.
     The lost-update guard (#9) was narrowed the same day to newer versions of
     the SAME stage, so deliberate revision of an earlier stage stays possible
     (`web/tests/stale_version_guard.R` updated, PASS).
  13. Analysis plans were refused ("Resolve inconsistent timepoint") because
     the check required identical per-paper `final_timepoint` values, ignoring
     the Human Step 3 common analysis window. `web_c1_analysis_timepoints`
     (`web/R/analysis.R`) uses `harmonized_analysis_window` when every row has
     it (legacy rule otherwise); the catalog prefills it. Test
     `web/tests/analysis_timepoint.R` PASS.
  14. Engine R/33 built `figures/forest_<full group label>.pdf` without a length
     cap (Windows MAX_PATH). `file_slug()` (same 48-char + md5 rule) is used for
     figure file names only; matching keys unchanged.
  15. `web/adapter/analysis.R` re-rooted absolute artifact paths on Windows
     ("project/C:/..."): root used "\" while manifest paths used "/". Separators
     are normalized before the absolute-path check. Test
     `web/tests/analysis_artifact_paths.R` PASS.
  16. Engine R/27 forest plots labelled studies by internal screening IDs and
     used the internal group key as title. `study_id` (Human report-to-study ID,
     e.g. "Oosterom-Eijmael 2026") is now preferred before `screening_id`; the
     title shows the outcome name and role. Engine manifest + overlay base hash
     updated (R/27, R/33).
  Primary analysis (approved, v344-345): AKI, 4 RCTs, RR 0.597 (95% CI
  0.295-1.208), p=0.102, I2 75.4%, tau2 0.121, PI 0.16-2.22 — identical to an
  independent metafor REML + Knapp-Hartung check.
  Secondary analyses (approved): AKI observational 0.673 (0.253-1.785) I2 85%;
  stage-3 AKI RCT 1.371 (0.104-18.06); AF RCT 1.055 (0.803-1.387); RRT
  observational 0.455 (0.107-1.940); mortality observational 1.002
  (0.141-7.116). All identical to the independent metafor check.
  17. One-click manuscript generation could not start for any review with a
     quantitative route: the canonical catalog returned no included-study
     PMIDs, title or language (only the narrative catalog did). The catalog
     dispatcher (`web/R/manuscript.R`) now adds source-bound PMID candidates
     (same `web_c2_handoff_pmid_candidates`), the config title and language;
     PubMed verification at plan save is unchanged.
  18. Windows separators: the worker registered artifact `relative_path` with
     "\" (`web/R/worker.R`), so the manuscript catalog matched no result files
     ("Choose registered figures/tables..."). Producer now writes "/" (engine
     manifest hash for worker.R updated); catalog normalizes old records.
     Test `web/tests/manuscript_quant_catalog.R` PASS.
  19. Manuscript publication staging was created under the deep job folder;
     staged canonical paths reached ~290 characters and `file.copy` failed.
     Staging now uses the worker's short private temp directory (cleanup on
     exit unchanged).
  20. Word generation needed the external `pdftoppm` renderer to embed forest
     PDFs (absent on typical PCs: "DEPENDENCY_FAILED"). Engine R/27 now draws
     the same forest plot to PDF and PNG (`draw_forest()`, base png device);
     R/33 already copies the PNG twin; the manuscript catalog prefers the PNG
     and falls back to the PDF.
  21. The manuscript catalog listed every APPROVED analysis, so re-running and
     re-approving a set would report it twice. Only the latest approval per
     set (group + role) is used.
  22. Quantitative manuscript plans had no reference top-up: the library held
     only the 7 included-study PMIDs, so production stopped at "Reference
     discovery has not supplied enough verified sources" (policy 25). The
     canonical `web_c2_plan` now runs the same `web_c2_ref_discover` top-up as
     the narrative route and records `source$reference_discovery`.
  23. Automatic reference queries were exact phrases assembled from PICO words
     ("undergoing open cardiac surgery" AND "preoperative perioperative sglt2
     inhibitor"), which rarely occur verbatim (18 topic matches < 25). When no
     project queries are configured, `web_c2_ref_queries` now builds bounded
     OR blocks from the approved search concepts (MeSH + free text +
     abbreviations; all concepts, concept pairs, reviews, guidelines);
     configured queries still win; legacy fallback kept. Test
     `web/tests/reference_concept_queries.R` PASS.
  24. Table 1 header matching stripped non-lowercase letters before lowering
     case ("First author" -> "irstauthor"), so every canonical R/34 Table 1
     failed "Included study identifiers missing". Order fixed; the failure
     message now also carries the asset-stage notes (R/34 errors were lost
     with the private staging directory).
  RESULT (2026-12-04): editable Word manuscript generated through the web UI
  (production QC "AUTOMATED_DRAFT_CHECKS_PASS"; 25 PubMed-verified references;
  PRISMA 223 -> 222 screened -> 13 sought -> 1 not retrieved -> 12 assessed ->
  5 excluded -> 7 included; 6 forest plots with study names; Table 1 from R/34).
  All 13 web tests PASS; overlay and engine hashes consistent.
  Remaining author items in the draft (not toolkit failures, but follow-ups):
  Statistical-methods paragraph and RoB/certainty paragraph are
  "[AUTHOR REQUIRED]"; Abstract Results pastes the raw result block
  (formatting defect to fix generically); Methods says registration not
  verifiable (review was recorded as Not registered — wording should use the
  recorded status); single-reviewer verification fact is only used when
  Methods is AI-drafted; GRADE not done; Final QC not yet run.
  25. Abstract Results pasted the formatted quantitative block (headings,
     run-on fragments). `web_c2_9b_quant_abstract` builds sentences from the
     frozen approved summaries (primary first; secondary compact; "fewer than
     three studies" flag; I² and en-dash CI).
  26. Registration wording ignored the recorded Human gate and printed "PROSPERO
     identifier not verifiable" for an unregistered review. Plans now bind
     `source$registration_record` (latest APPROVED protocol_registration gate
     of THIS project) and `web_c2_9b_registration_text` reports registered
     (ID/URL), not registered (+ reason, PRISMA 24a limitation) or in progress;
     abstract label "Registration:". Test
     `web/tests/manuscript_abstract_registration.R` PASS.
  27. Final QC required proof of completed registration, so a review recorded
     as "Not registered" could never be approved. PI decision (2026-12-04):
     accept disclosed non-registration. `web_qc_decision_package`
     (`web/R/qc_confirmation.R`) no longer opens the registration item when the
     manuscript's bound `registration_record` is "Not registered" with a reason
     (the manuscript reports it, PRISMA 24a); registered reviews still need
     registry proof. Tests `web/tests/qc_unregistered_disclosed.R` and existing
     `qc_decision_package.R` PASS. Live QC: open items 5 -> 4.
  Final QC status (v388 manuscript): open Human items = protocol, GRADE, PRISMA
  approval, references/citation fit; 23 required checks pending; final
  submission blocked until these are decided.
  Final QC dependency chain found (2026-12-04, not yet resolved):
  - Manuscript approval requires R/40 validation complete
    (`web_qc_author_review_ready`); the "Check numbers and citations" button
    appears only after approval, so the bound R/40 route is the entry point.
  - R/40 inputs blocked: statistical-methods provenance NOT_ASSESSED because
    `web_stat_draft_source` needs an approved `config$protocol` (incl.
    statistical_methods plan) bound by a `configuration_human_review` gate;
    this project has only the approved review plan (no protocol block).
    The same missing protocol leaves the Methods statistical paragraph
    "[AUTHOR REQUIRED]" and the QC protocol item open.
  - R/40 semantic QC requires explicit AI-cost authorization and budget.
  - GRADE: QC requires `source.certainty/source.grade`, but no web workflow
    produces a GRADE table (universal gap).
  - Remaining QC Human items: protocol, GRADE, PRISMA approval, references.
  28. Protocol amendment (PI-approved design, 2026-12-04). New immutable tables
     `protocol_amendments` and `certainty_assessments` (migrations 019/020,
     SQLite+PostgreSQL triggers; registered in `web/R/persistence.R`). Module
     `web/R/protocol_certainty.R`: `web_protocol_record_amendment` (allowed
     sections only, bound to the exact configuration hash, reason,
     retrospective flag, audit), `web_protocol_effective` (single resolver:
     configuration protocol, else approved amendment for that config hash).
     Consumers switched to the resolver: statistical methods
     (`web_stat_draft_source`, review-wide "default" analysis plan fallback),
     Final QC payload (`web/qc/runtime.R`, amendment = protocol proof),
     manuscript plans (`source$protocol`, `source$protocol_amendment`), Methods
     text discloses retrospective/amended protocol with date and reason
     (PRISMA 24b/c).
  29. GRADE feature: `web_certainty_record` validates five domains (0/1/2,
     reason required), computes certainty from the start level (RCT High,
     observational Low), binds to approved analyses of the evidence version;
     UI tab Analysis > "Protocol & Certainty" (`web/ui/protocol_certainty.R`).
     Manuscript plans bind `source$certainty`; Methods describes RoB tools and
     GRADE; Results adds "Certainty of evidence (GRADE)"; AI drafting gets a
     certainty fact. Test `web/tests/protocol_certainty.R` PASS.
  30. This review: retrospective protocol amendment approved; GRADE approved —
     AKI RCT Low; AKI observational Very low; stage-3 AKI RCT Low; AF RCT Low;
     RRT observational Very low; mortality observational Very low.
  31. R/40 input contract read `x$review` (R partial matching returned
     `review_mode`); `web/R/manuscript.R` and `web/R/qc_r40_inputs.R` now use
     `x[["review"]]`. Contract errors are logged with their call (`web/qc/runtime.R`).
  32. The bound R/40 Worker failed with `could not find function
     "srma_qc_link_sha"`: the Worker loads only `web/load.R`, the QC helpers
     live in `web/qc/runtime.R`. New `web_qc_runtime_ensure()` (`web/R/qc_r40.R`)
     loads them in both R/40 guards (`web/R/final_qc.R`) and both Worker
     executors (`web_r40_worker_execute`, `web_r40_full_worker_execute`).
  33. Final QC input collection required quantitative manuscripts to come from
     `generate_manuscript_docx`, but one-click drafting produces
     `generate_final_manuscript` for every route ("does not belong to the
     selected version"). `web_c3_collect_inputs` now accepts either producer
     and collects that job's reference expansion/result outputs.
     Verified live: bound R/40 job COMPLETE (2026-12-04); 20 checks pending.
  Remaining R/40 gap (architecture): the full R/40 needs native R/38 (evidence
  package) and R/39 (draft/citation dossier) files; no web job produces or
  registers them, so INPUT_R38/R39 and all dependent checks stay NOT_ASSESSED
  and manuscript approval (R40_VALIDATION_COMPLETE) is blocked. PI decision
  (2026-12-04): "Build bundle step" — web jobs produce R/38 deterministically
  and convert the web manuscript to the R/39 format (no new drafting AI).
  34. Dossier producer (`web/R/r40_dossier.R`, new): `build_r38_dossier` /
     `build_r39_dossier` jobs, Manuscript page panel "Validation files needed
     for the full check" (Prepare / Approve with a note). R/38: group-dir map,
     narrative extraction fallback, `project.project_id`; coverage markers
     (`<!-- ARTIFACT: id -->`) in Results, stripped from Word and leak checks.
  35. Word structure check failed because the renderer strips coverage markers
     but the R/40 and Final QC Word checks compared against marked Markdown.
     One helper `web_c2_word_blocks()` (`manuscript.R`) now feeds the renderer,
     `qc_r40_full.R` and `final_qc_checks.R`.
  36. "R/40 staging copy failed": job work paths + R/27 relative paths exceeded
     Windows MAX_PATH. Shared `web_short_stage_root()` (`qc_r40_execute.R`)
     stages R/38 and R/40 under the session temp dir and removes it on exit.
  37. R/40 read `project.id`/`project_id` only, so the project ID fell back to the
     staging folder name; R/40 now also reads `project.project_id` (as R/38).
     Engine manifest and overlay base hash refreshed.
  38. R/39 `literature_selected.csv` listed the whole verified library (26)
     while PubMed XML held the 25 cited PMIDs -> PUBMED_REVERIFICATION_INCOMPLETE.
     It now lists exactly the cited set in citation order; the producer fails
     if PubMed does not return exactly the cited PMIDs. The producer hash is
     part of dossier identity (`producer_sha256`, idempotency keys); approving a
     dossier withdraws an earlier approved one with the same inputs
     (audit `R40_DOSSIER_SUPERSEDED`), because the contract binds exactly one.
  39. R/40 step 1 prompt was 4.5 MB (each fact repeated its full source line,
     e.g. a table row, up to 73 times) -> AI_INPUT_LIMIT_EXCEEDED. Source lines
     are now listed once and referenced by ID (~0.46 MB). On that error the
     bridge keeps deterministic counts and `request_bytes`.
  40. Paid R/40: AI timeout 150 s -> `SRMA_R40_AI_TIMEOUT` (default 600 s);
     R/40 loads the operator key via `web_provider_ready()` like other AI jobs;
     launcher keeps `SRMA_R40_ALLOW_PAID=0` unless started with it set to 1.
  41. Results always said "Figure 2 summarizes the number of studies reporting
     endpoints" even when Figure 2 is a forest plot; now only when that chart
     exists, with its real number. Influence sentence now states the R/28 rule
     (k >= 3) and reports syntheses below it (`statistical_methods.R`).
  Run 2026-12-05 (PI approved gpt-5.5-2026-04-23, cap USD 12): R/38/R/39 built
  and approved in the UI ("Entered by Claude (AI) on behalf of the PI").
  Deterministic R/40 all PASS (numeric 0, citation 0, PubMed 0, coverage 0,
  identifier 0, Word structure PASS). Paid AI runs: version 398 USD 1.80,
  version 400 USD 1.81 (total USD 3.61). Version 400 = Statistical Analysis
  revision (influence wording; reissue keeps the frozen source, and a fresh
  plan stops at 24/25 automatically verified references).
  Version 400 R/40 result: CHANGES_REQUIRED, 5 semantic findings — AI-drafted
  Discussion cites Li 2026 [12] for AF and stage-3 AKI pooled results (pooled
  studies are [11], [13], and [7] for stage-3); Discussion says the trial had
  no ketoacidosis events (frozen evidence: 1/392 vs 0/392); Results "Tables 1
  to 9" / "Table 1 details the contributing studies" do not match the R/38
  tables workbook (6 pooled-analysis sheets). Revisions cannot change
  citations, so the Discussion fix needs AI section regeneration or a new
  draft. PI decision pending.
  Tests: new `web/tests/r40_dossier.R` PASS; `statistical_methods.R` PASS.
  Pre-existing failures (same with today's edits reverted): `qc_r40_phase_b.R`
  (status COMPLETE vs USER_ACTION_REQUIRED), `manuscript_revision.R` ("archived
  section cannot be isolated"); `qc_r40_phase_c.R` fixture leaves newer input
  rules NOT_ASSESSED.
  Observation (UX defect, not fixed): a finished revision Word job is
  registered as a version only while the Manuscript page keeps polling; after
  a reload it needs Advanced tools > "Accept completed output as new version".
  PI decision 2026-12-05: correct the Discussion with an AI-written revision
  (Claude on behalf of the PI), other sections unchanged.
  42. Revisions may now re-point citations among listed references: the whole
     manuscript's first-citation order must stay identical (so the frozen
     citation map stays valid) and changed citations are single "[n]"
     (`web_revision_citation_order`, `web_revision_apply`; same rule in the
     R/40 revision staging, `qc_r40_full.R`). Changed citations are never
     reused from an earlier R/40 receipt. UI hint updated.
  43. R/38 tables workbook held only the 6 pooled-analysis tables as
     "table_1..6" while the text cites Tables 1-9. It now holds the
     manuscript's own frozen Tables 1-9 (from `manuscript_source.json` of the
     revision origin) under their labels, plus a Titles sheet
     (`web_dossier_tables`). R/38 reads that archive, so its idempotency key,
     provenance (`docx_job_id`) and currency check include it; approval
     supersedes an earlier R/38 with the same inputs.
  44. UX defect fixed: the polling observer dropped the job operation when a
     job turned RUNNING, so a revised-Word job was never registered unless
     "Accept completed output" was used. Verified live: Version 404 and 406
     registered automatically.
  45. Semantic rule checks were mostly discarded by the bridge: the prompt
     never named the fact-ID field (AI answered `canonical_fact_ids`), allowed
     joined quotes, and asked for "the full evidence passage" where the
     witness must equal the record text. Prompt made explicit; both key names
     read (`web/adapter/r40_bound_preflight.R`).
  Discussion revisions (all "Entered by Claude (AI) on behalf of the PI",
  checked against frozen evidence): v402 AF citations [11][13], stage-3 AKI
  [11][13][7], ketoacidosis 1/392 vs 0/392 in [11], none in [12][13][7];
  v404 removed the unsupported Snel "biomarker primary outcome" claim; v406
  rewrote every included-study description from Tables 1 and 3 only.
  Paid R/40 runs (gpt-5.5): v402 USD 1.71, v404 USD 0.69, v406 USD 0.62
  (semantic PASS but rule checks discarded, item 45), v406 rerun USD 1.16.
  Total USD 7.78 of the USD 12 cap. The grant tool needs a budget of at least
  USD 11.22 for the two steps (worst-case reservation); recorded at that
  minimum, actual charge bounded by request size (~USD 2.7 per step).
  Current state (Version 406, R/40 CHANGES_REQUIRED): deterministic checks
  PASS; Discussion, counts, estimates, direction, mixed consistency PASS.
  Remaining findings come from generator template text, not the AI draft:
  (a) Methods: "This manuscript does not assume two independent Human
  extractors unless..." conflicts with the protocol (2 reviewers); the text
  should state the recorded extraction workflow (single reviewer, disclosed
  deviation); (b) Results: "Study characteristics, verified outcome data and
  the approved pooled analyses are presented in Tables 1 to 9" (Tables 1-3
  are characteristics, 4-9 syntheses); (c) Results do not report the
  leave-one-out findings described in Methods. Fixing needs generator
  changes (`web_c2_9b_methods`, Results figure/table paragraph, influence
  results), a regenerated manuscript and re-applying the v406 Discussion.
  Tests: `web/tests/r40_dossier.R` PASS (citation-order rule, tables,
  prompt schema), `manuscript_finalization.R` PASS (module list now includes
  `r40_dossier`), `statistical_methods.R` PASS. Overlay hashes refreshed.
  Next valid task: PI decision on regenerating with the generator fixes and
  on further paid R/40 runs (about USD 1 each; USD 4.22 left under the cap).
  Paid R/40 is still enabled in the running app. Updated 2026-12-05.
  PI decision 2026-12-05: fix the generator template issues, regenerate,
  re-apply the Discussion corrections and run paid R/40 within the USD 12
  cap; stop and report if not finished.
  46. Generator fixes: Results table sentence follows the table kinds
     (`web_c2_table_sentence`: "Study characteristics are presented in Tables
     1 to 3 and the approved pooled analyses in Tables 4 to 9"); Methods
     states the recorded extraction workflow and any deviation from the
     protocol (`web_c2_extraction_text`, `web_c2_verification_modes`,
     `publication_assets$extraction_plan`); Abstract caution for k<3 is now
     parenthetical ("I² 0% (fewer than three studies)") so it cannot be read
     as applying to the next analysis.
  47. "Generate new AI draft" from a revised version failed at accept ("The
     revised Word job does not match the saved revision"): the reissue plan
     carried the old revision. Fixed (`y$revision<-NULL` in
     `web_c2_reissue_plan`). Regenerated as Version 409. Note: this
     regeneration drafted a NEW AI Introduction, Discussion and reference
     order (OpenAI drafting calls: 2 for a first failed attempt, 3 for
     Version 409; their cost is not recorded locally and is outside the R/40
     cap). The frozen source also kept an older influence sentence in
     Statistical Analysis (fixed by revision, item 49).
  48. R/40 failures are now explained in the UI: failed numeric sentences
     (first 5, with the unmatched value) and failed semantic checks (quote
     and reason) are recorded by `r40_bound_preflight.R` and attached to the
     rule (`web_r40_execution_rules`); the check list says "Failed:" or "Not
     checked yet:". A provider failure is journalled with HTTP status, error
     code and a short redacted message (`web_r40_ai_failure`, slot
     `error.json`, still never resent) and shown as "The last check could not
     finish. The AI provider reported: ...". Verified live.
  49. Manuscript corrections, each "Entered by Claude (AI) on behalf of the
     PI" via Revise manuscript and checked against frozen evidence: v411
     Discussion rewritten for the new numbering (pooled-analysis citations,
     ketoacidosis 1 vs 0 in [10] and none in [17][9][7], study descriptions
     from Tables 1 and 3, R/28 leave-one-out paragraph, single-reviewer
     limitation); v413 Introduction no longer cites the pilot RCT [7] for
     findings in broader populations; v415 rounding fix (severe AKI
     leave-one-out shift 50.5457% reported as 50.5%, was 50.6%; found by the
     R/40 numeric check); v417 Statistical Analysis states the executed
     influence rule (at least three studies; not performed below three);
     v419 Abstract caution placement. R/38 and R/39 rebuilt for the Version
     409 archive and approved.
  Paid R/40 (gpt-5.5) this round: Version 413 USD 0.86 (numeric check only,
  blocked by the 50.6 rounding), Version 415 USD 1.21 (numeric, citation,
  counts, estimates, direction, narrative, interpretation, mixed and
  protocol PASS; FAIL only for the Methods influence sentence and the
  Abstract caution placement, both corrected in v417/v419). Total USD 9.85
  of the USD 12 cap. Two further attempts on Version 419 were rejected by
  OpenAI within 2 seconds with HTTP 429 `credit_balance_exhausted` (no
  charge).
  50. Publication forest plot template (2026-12-13, PM request): main (R/27)
     and additional (R/29) forest figures now use the manuscript layout
     drawn by the new shared utility `R/utils/publication_forest.R`
     (meta 8.5 `forest`): pink study squares, per-arm Events/Total (raw
     dichotomous), Mean/SD/Total (raw continuous) or log effect + SE
     (reported or mixed inputs), effect and 95% CI, separate common and
     random weights, common-effect and random-effects rows (grey/green
     diamonds), prediction interval, and the heterogeneity line
     (I^2, tau^2, Q p-value). Statistics are unchanged: the figure uses the
     same yi/sei, and the random estimate, CI, tau^2, Q p and prediction
     interval are checked against the canonical metafor REML + Knapp-Hartung
     fit before drawing; I^2 shown is the canonical metafor value (meta's
     Q-based I^2 differs when tau^2 > 0). On any mismatch/error the old
     metafor plot is drawn instead. R/29 now also writes the PNG twin.
     Arm headers use short (<= 24 chars) labels from the dataset or config,
     otherwise "Intervention"/"Comparator". Engine manifest (R/27, R/29,
     new utility) and overlay base hash updated; startup integrity check
     reproduced clean. Validation: helper on dichotomous/continuous/
     reported-HR fixtures; new R/27 re-run on a copy of a real job gave an
     identical summary CSV. Pre-existing failures unchanged (baseline.R,
     test_web_overlay_release.R, statistical_methods.R,
     manuscript_acceptance.R, c1_extended.R fail identically before the
     change). Not yet run: R/29 end-to-end in the app; existing approved
     analyses keep their old figures until the analysis is re-run.
  51. Short arm names for forest plots (2026-12-13, PM request): the shared
     utility now derives a short, faithful arm name per project instead of
     falling back to "Intervention"/"Comparator": explicit
     `research_question.<arm>.short_name` (or short_label/abbreviation) is
     used as given; otherwise a comparator with control wording becomes the
     single short option ("Placebo", "Standard care") or "Control";
     "<abbreviation> inhibitor" becomes "<abbreviation>i" (SGLT2i, ACEi);
     then a parenthetical or plain abbreviation (TAVR, SUAVR); then the text
     itself when <= 24 characters; never truncated; identical names fall
     back to the generic pair. Fixture checks: SGLT2i/Control, TAVR/SUAVR,
     Dexmedetomidine/Placebo, ACEi/Standard care, "No SGLT2 inhibitor use"
     kept as comparator. Engine manifest + overlay base hash refreshed;
     app restarted. Web run (PI request, approvals entered by Claude (AI)
     on behalf of the PI): primary AKI re-run approved as Version 431 and,
     with the short names, Version 433; remaining 11 analyses re-run from
     their approved plans; each approval only after the new pooled values
     matched the earlier approval.
  52. Manuscript figure refresh (2026-12-13, PM decision: develop the
     toolkit path instead of a new AI draft). Re-approving analyses makes a
     manuscript stale ("Analyses changed. Create and approve a new manuscript
     plan."). New presentation-only path: when every analysis a registered
     Word manuscript reports has a newer approval from the SAME plan
     (plan_sha256) with IDENTICAL numeric results, "Update figures" on the
     Manuscript page creates a HUMAN_EDITED version (x$refresh, fingerprinted,
     audited MANUSCRIPT_FIGURE_REFRESH) that rebinds analyses/artifacts,
     facts, statistical-methods record and the analysis watermark; the Word
     job reuses the parent's Markdown, citation map and tables unchanged and
     swaps only layout figures whose bytes equal a replaced forest plot.
     Any plan/number difference refuses the refresh (new plan required).
     Files: web/R/manuscript_revision.R (web_refresh_*), web/R/manuscript.R
     (view flag, Word-job guard, accept binding), web/adapter/manuscript.R
     (render branch), web/ui/manuscript.R (panel); overlay hashes refreshed;
     new test web/tests/figure_refresh.R PASS. Regression: manuscript_*
     and plain_language tests PASS except manuscript_finalization and
     manuscript_revision, which fail identically on the original code.
     Web run: Version 429 -> refresh Version 456 -> Word Version 457
     (Manuscript for approval). DOCX check: document text identical to
     v429, PRISMA image identical, all 6 forest plots replaced by the new
     template. Next: R/40 checks for Version 457 are pending (paid; needs
     PI approval per run), then author approval.
  53. R/40 lineage for figure refreshes (2026-12-14). Running "Check
     manuscript" on Version 457 (paid R/40 approved by PM; app started with
     SRMA_R40_ALLOW_PAID=1, project budget USD 27, "Lower cost" option)
     made no provider call: the native check stopped at
     CANONICAL_DOSSIER_BINDING_REQUIRED (R/38/R/39 not prepared). R/38 then
     failed "PRISMA counts differ" because the R/40 chain only followed
     x$revision to the dossier origin archive; a refresh resolved to its own
     Word job, which archives no PRISMA audit. Fix (shared source of truth):
     web_manuscript_lineage()/web_refresh_binding()/web_manuscript_derived()
     and web_manuscript_analysis() in web/R/manuscript_revision.R. A verified
     refresh takes its parent's lineage (457 -> revision 429 -> origin 409,
     archive job abd623, version 408). Consumers switched: r40_dossier.R
     (archive and tables; GRADE entries resolve through the refresh mapping),
     qc_r40_inputs.R (dossier archive and revision binding; a derived
     manuscript without a verified lineage stays NOT_ASSESSED), qc/runtime.R
     (link versions, submission QC origin, selective plan),
     qc_confirmation.R (actor passed), qc_r40_execute.R (refresh frozen),
     final_qc.R (Word job operation). The refresh save now carries the
     mappings of earlier refreshes (r$earlier). Overlay hash refreshed for
     manuscript_revision.R. Tests: figure_refresh.R (lineage and analysis
     resolution added) PASS; qc_p4_decision_lineage, qc_r40_input_contract,
     qc_r40_worker, qc_confirmation(+_completion), manuscript_revision_request
     and r40_ai_budget PASS; manuscript_revision, qc_r40_phase_b,
     qc_r40_phase_c and r40_dossier fail identically on the original code
     (pre-existing / missing 'withr'). Web: R/38 for Version 457 COMPLETE
     (job 9282ad14), with PRISMA 223/12/5/7 and primary RR 0.597 (0.295 to
     1.21) matching the approved records. Next: the author approves R/38 in
     the UI (an author attestation, so the agent does not click it),
     then prepares and approves R/39, then runs "Check manuscript" (paid,
     at most USD 5.61; USD 14.67 billed so far).
  54. R/40 native time limit (2026-12-14). With PM authorisation the agent
     approved R/38 (job 9282ad14) and R/39 (job 3e692d5c; 25/25 citations
     PASS) and ran Check manuscript on Version 457: job 25e0a1f9 COMPLETE but
     native state CANONICAL_EXECUTION_INCOMPLETE. AI step 01 completed (USD
     0.42, flex); the native re-run after it was killed by a fixed 60 s limit
     (finished exactly 61 s after the AI result). Local repro with paid calls
     disabled: that re-run takes 40.4 s on an idle machine, zero numeric,
     citation, coverage or identifier failures. Fix: web_r40_native_timeout()
     in web/R/qc_r40_execute.R (SRMA_R40_NATIVE_TIMEOUT, default 300 s, capped
     by the job limit), used by both canonical invocations (qc_r40_execute.R,
     qc_r40_full.R). New test web/tests/r40_native_timeout.R PASS;
     qc_r40_worker, qc_r40_input_contract, r40_ai_budget, figure_refresh,
     qc_p4_decision_lineage PASS; qc_r40_phase_c pre-existing failure
     unchanged. App restarted. A second Check manuscript click produced no
     grant or job (no charge). Paused: the PM finds the suggested USD 28
     project budget too high. That figure is the cumulative cap: USD 15.09
     billed plus USD 5.61 counted for an earlier call with an unknown outcome
     plus at most USD 5.61 for this check. Next valid task: PM decides
     whether to run the check (expected cost about USD 1) or first settle
     the unknown-outcome reservation.
  55. R/40 output allowance (2026-12-14). The delayed second click ran job
     dffc4a82 (PM then approved the run, about USD 1): the timeout fix worked;
     native deterministic checks executed with numeric, citation, artifact
     coverage and identifier failures all 0 (PASS). AI step 01 USD 0.09
     (prompt cache); step 02 stopped at the 12000-token output cap
     (AI_RESPONSE_INCOMPLETE, USD 0.56), so 16 rules remain NOT_ASSESSED.
     Billed to date USD 15.74. Fix: web_r40_ai_output_tokens() and
     web_r40_ai_output_ceiling() (32000) in web/R/qc_r40_ai.R; the grant,
     the validator and the cost offer use them; web/config/r40_ai_models.json
     max_output_tokens 32000 (reasoning tokens count as output). Tests:
     r40_native_timeout.R (output allowance added) PASS, r40_ai_budget PASS,
     qc_r40_worker, qc_r40_input_contract, figure_refresh PASS;
     manuscript_finalization cannot run here (package 'digest' missing).
     App restarted; the cost dialog now shows at most USD 6.21 and a
     suggested budget of USD 29. Next valid task: PM approves one more paid
     run (expected about USD 0.7 to 0.8), then author review of the results.
     PM decision (2026-12-14): no further paid run. The SGLT2 review is a
     test drive for the universal toolkit; it need not be carried to a final
     manuscript when the remaining work is project-specific. Both toolkit
     fixes (native time limit, output allowance) are in place and tested; the
     output allowance is confirmed by unit tests only, not yet by a live run.
     Next valid task: continue toolkit work; confirm the output allowance on
     the next paid R/40 run of any project.
  56. Launcher and Manuscript tab speed (2026-12-16). Start-SRMA-Modify.ps1:
     when the app is already running it now opens the running address
     (exit 0) instead of stopping with a message (PM double-clicked Start and
     nothing opened). Manuscript tab for Version 457 took minutes: the app is
     single-threaded and r40_status (47 s) and manuscript_author_ready (44 s)
     each rebuilt the manuscript lineage three times (about 8 s each). Fix:
     web_manuscript_lineage() memoizes per actor, project and manuscript
     content (lineage uses only immutable versions and hash-checked archives;
     failures are not cached; bounded at 64 entries); the builder is
     web_manuscript_lineage_build(). Overlay hash for manuscript_revision.R
     refreshed (38e269aa...). Measured: r40_status 47 -> 40 s first and 29 s
     repeated; author_ready 44 -> 29 s. Tests: figure_refresh (memo reuse and
     no caching of failures added), qc_p4_decision_lineage,
     qc_r40_input_contract, qc_r40_worker, qc_confirmation(+_completion),
     manuscript_revision_request, r40_native_timeout PASS. Remaining:
     srma_qc_submission still loads web_c2_context about 17 times per view
     (about 26 s, pre-existing); the next speed task is a per-request packet
     cache or moving the status checks off the UI thread. The app must be
     restarted to load the change.
     Continued (2026-12-16, all generic toolkit code): (a) web_c2_context
     reuses the packet integrity hashes (source/spec/references, about 1 s for
     a 20 MB packet) keyed by the packet file hash already verified against
     the version manifest (web_c2_packet_hashes, web/R/manuscript.R); (b)
     web_version_root checks each saved file through web_saved_sha
     (web/R/wizard.R): a hash is reused while size and modification time are
     unchanged, the manifest comparison still runs every time, and
     SRMA_WEB_REHASH_SAVED=1 restores full re-hashing; (c) the lineage memo
     key uses the saved manuscript identity instead of hashing the whole
     packet. Overlay hashes refreshed for manuscript.R and
     manuscript_revision.R. New tests manuscript_packet_hashes.R and
     saved_file_hashes.R PASS; figure_refresh, qc_p4_decision_lineage,
     qc_r40_input_contract, qc_r40_worker, qc_confirmation(+_completion),
     manuscript_revision_request, statistical_methods, qc_researcher_review
     PASS; contract.R fails identically on the original wizard.R. Warm timings
     (same process): r40_status about 47 -> 8.4 s, author_ready 44 -> 7.8 s.
     The first view after an app start still hashes every saved file once
     (measured 90 s while the live app was busy on the same CPU). Next: avoid
     the figure-refresh scan (all analysis versions) on every manuscript_view
     used by QC, and show visible progress for any remaining wait.
     Done the same day: (d) the figure-refresh check (scans every current
     analysis version) left web_c2_view; new request manuscript_figure_refresh
     -> web_c2_figure_refresh() (web/R/manuscript.R, web/R/identity.R), asked
     only by the Manuscript screen's update-figures panel (web/ui/manuscript.R);
     QC and status checks no longer pay for it. (e) web/ui/app.R shows a
     "Working... please wait" banner when the server stays busy for more than
     1.5 s (Shiny's shiny-busy state; short polls stay hidden). Overlay hashes
     refreshed for web/ui/app.R, web/ui/manuscript.R, web/R/manuscript.R.
     Tests: figure_refresh (separate check) PASS, new busy_indicator.R PASS,
     manuscript_acceptance (end-to-end, scientific runtime) PASS, qc_autolink,
     manuscript_revision_request, manuscript_load_problem, inpage_approvals,
     qc_r40_input_contract, qc_p4_decision_lineage PASS. c2_reconciliation,
     manuscript_revision, c2_ui fail identically on the original files;
     smoke_app needs port 3839 free.
     Browser check (2026-12-16, app restarted, Version 457 -> Manuscript):
     (f) the server stayed busy because the 1.5 s poll re-sent the large
     artifact and manuscript-job selection lists every time; web/ui/app.R and
     web/ui/manuscript.R now send them only when the choices change. (g)
     web_c2_figure_refresh first checks whether any analysis version is newer
     than the manuscript's analysis watermark (skips the full scan when none)
     and runs the mapping with require_change=FALSE, returning nothing when
     no figure would change; this removes the contradictory "analyses
     changed" / "already uses the latest analyses" warning. Overlay hashes
     refreshed. Measured in Chrome: first open after an app start went from
     several minutes to about 36 s, with the "Working... please wait" banner
     visible from about 1.5 s (screenshot confirmed); the next open takes
     about 3 s. Version 457 shows no Revise manuscript or Validation files
     panel because the PM created Version 458 (PLAN) the same day, so 457 is
     no longer current; this is expected. Remaining cold-start cost: the
     first hash of every saved file and the first r40_status (about 39 s
     cold); next speed task is moving status checks off the UI thread or
     caching file hashes across restarts.
  57. Generate manuscript draft failed (2026-12-18, PM report). Version 458
     -> Generate manuscript draft stopped twice (12-16, 12-18) with Worker
     FAILED, NUMERIC_CONSISTENCY_FAILED "Unparseable numerical manuscript
     token". Cause (generic toolkit defect): the numeric source gate read every
     text of each analysis summary as an approved number source, including the
     saved file locations (dataset_file, forest_plot, summary_path). A random
     job folder name 56261428e683976403... matched the number pattern as
     scientific notation, overflowed to Inf and stopped the draft; the AI
     Introduction and Discussion were not at fault. Fix: new
     web_c2_9f_summary_values() (web/R/manuscript.R) drops location fields
     (names ending in file/path/plot/dir/url, or values that are paths) before
     building approved number sources; unbound numbers in AI prose still fail
     closed. Overlay hash refreshed for web/R/manuscript.R. New test
     web/tests/numeric_source_locations.R PASS; figure_refresh,
     manuscript_packet_hashes, statistical_methods,
     manuscript_abstract_registration, manuscript_acceptance (end-to-end)
     PASS. Browser check after app restart: Version 458 -> Manuscript Builder
     -> Generate manuscript draft finished in about 40 s (saved AI drafts were
     reused, no new AI charge) and created Version 459 (Manuscript for
     approval, DOCX ready; PRISMA and tables/figures checks pass; 0 failed,
     21 pending author checks). Open UI issue: the result and failure
     messages still show internal codes (version hash, CANONICAL_R35_PASS,
     "diagnostic record is available to the operator") instead of plain
     researcher wording.
  58. Plain-language UI sweep (2026-12-18, PM request: remove developer
     terms on every screen). Completed. One shared plain-language layer in
     web/ui/components.R (srma_plain_text, srma_plain_error,
     srma_plain_job_failure, srma_plain_check, srma_researcher_file,
     srma_local_time, srma_raw_json) now filters every notice, job message,
     failure, check line and audit row: internal codes (R/NN, CANONICAL_*,
     ALL_CAPS error codes), hex IDs, "operator", "Worker", checksum/hash/
     artifact wording become plain English; unknown internal failures show
     "Your work is saved. Try again; if it happens again, ask your
     administrator." Job error codes reach the web layer through
     jobs$error_code (web/R/service.R), so the hash-pinned engine files
     web/R/worker.R and web/adapter/engine_entry.R stay unchanged. Hidden
     (not deleted): raw JSON panels, SHA lines and the older manuscript
     workflow show only in developer mode (SRMA_WEB_SHOW_TECHNICAL=1);
     Results list and download menu show researcher files only, with a
     "Show technical records too" switch; activity record shows plain
     actions, local times, and "Technical record" for internal files.
     Wording rewritten in web/ui/app.R, manuscript.R, evidence.R,
     analysis.R, security_audit.R, web/qc/runtime.R,
     web/R/core.R, adapter.R, database.R, r40_dossier.R (e.g. "Queue
     processing" -> "Start", "Database preflight" -> "Check database
     searches", header "Local copy on this computer"). Times shown in local
     time (Version 459 now 2026-12-18). Administrator information and
     Administrator tools are kept, labelled for administrators. Overlay
     hashes refreshed for pinned web files. Validation: browser crawl of all
     tabs for 16 version types, then re-scan: no remaining developer terms
     outside administrator sections and file names; new test
     web/tests/plain_language.R PASS; low_priority, busy_indicator,
     figure_refresh, numeric_source_locations, manuscript_load_problem,
     manuscript_acceptance (end-to-end), inpage_approvals,
     qc_researcher_review, qc_autolink, qc_confirmation, qc_r40_worker,
     manuscript_revision_request, statistical_methods,
     harmonization_measure, context_bar PASS. Not passing, unrelated:
     b1_ui (expects "Validated draft saved", absent before this work),
     b2_reconciliation (needs b2_e2e first), smoke_app (port 3839 in use by
     the running app). PM reviewed the new wording in the browser on
     2026-12-18 and accepted it ("much simpler").
  59. Separate NMA workspace (2026-12-18, PM decision). Network
     meta-analysis is not supported yet (pairwise only; netmeta/gemtc not
     installed). To keep this copy stable, NMA work moves to a new folder
     C:/Users/turej/Projects/SRMA-Web-Platform_nma: git clone of this repo
     (branch feature/nma from ux/plain-language; remote "modify" points
     here), own data folder local-data/nma, port 3840, launchers
     Start-/Stop-/Test-SRMA-NMA.ps1. Tracked files copied byte-exact so the
     pinned hashes match; package libraries and settings copied. This copy's
     work was committed first (branch ux/plain-language, commits 0da0c22,
     a69453a; pushed to GitHub origin ux/plain-language on 2026-12-19
     after a secret scan: no .env, keys or .env values in the commits). Check: NMA app starts at 3840 with no integrity
     errors; plain_language.R PASS there. Next valid task: write the NMA
     plan (roadmap addendum) in the NMA folder before any code change;
     fixes made here should be shared through git (git pull modify).
  60. PR #2 review (2026-12-19). PR ux/plain-language -> main
     (github.com/youngdo69/srma-web-platform/pull/2): 17 commits. Eleven are
     earlier work not yet on main (UX v1.0.10-1.0.16, screening fixes,
     RC28.25.9BCD.6.3.10-6.3.12). No conflict with main (fast-forward),
     no secrets, no binaries or deletions. Standard tests: first run failed
     manuscript_finalization --web because the test still expected the old
     button labels ("review DOCX", "author-approved DOCX"). Fixed the test.
     Standard set now 9/9 PASS. NOT merged: commit 10d9384 added
     web_c2_9e_abbrev_dictionary() (web/R/manuscript.R), a fixed cardiac
     abbreviation list applied to every review's table and figure notes.
     Shown: a proton-pump-inhibitor review would get "PPI, permanent
     pacemaker implantation". This is topic hardcoding that writes wrong
     text for other topics. Korean UI text added by the QC commits was
     already replaced with English later; only two data-matching patterns
     keep Hangul. Fixed the same day (PM chose option 1): the fixed list now
     holds only common statistics and reporting terms (CI, HR, IQR, MD, NR,
     OR, PRISMA, RCT, RR, SD, SE, SMD). Topic abbreviations come only from
     "full name (ABBR)" definitions in the manuscript, tables and figure
     titles (web_c2_9e_abbrev_defined; Schwartz-Hearst letter matching, a
     strict word-start pass first). Abbreviations the review does not define
     get no note. The review's own definition wins over the common list.
     Files: web/R/manuscript.R (overlay hash refreshed), new test
     web/tests/abbreviation_notes.R. Tests: abbreviation_notes PASS,
     standard set 9/9 PASS, manuscript_acceptance (end-to-end Word file),
     plain_language, figure_refresh, manuscript_packet_hashes PASS,
     numeric_source_locations PASS (R 4.6). Then PR #2 merged into main.
  61. Fresh clones pass the integrity check (2026-12-19). A new clone on
     another PC failed the startup hash check: git changed line endings on
     checkout (title_abstract_screening_prompt.md with autocrlf=false, LF
     overlay files with autocrlf=true). .gitattributes is now "* -text",
     so git stores and checks out every file exactly as committed; 177 files
     re-stored with their real line endings, content unchanged. Check: fresh
     clones with autocrlf=true and false are byte-identical to this copy
     (610 files), manifest/overlay/QC-policy hashes all match, and the real
     startup code (web_migrate + web_register_engine) passes on a fresh
     clone. Other PCs: plain "git clone" / "git pull origin main" now work;
     .env, package libraries, local-data and the launcher scripts are not in
     git and must be copied separately.
  62. NMA implementation plan written (2026-12-19, NMA workspace only,
     branch feature/nma). New file docs/NMA_IMPLEMENTATION_PLAN.md, in the
     PM governance format: feature need, current limits checked in code
     (two-arm extraction, pairwise-only R/27 and web_c1_methods, netmeta not
     in renv.lock, QC NMA checks NOT_ASSESSED, overlay allow-list in
     service.R), v1 scope (frequentist netmeta, multi-arm, consistency,
     league table, P-scores with caution), arm-level data model, new files
     (R/27N, web/R/nma.R, web/adapter/nma.R, web/ui/nma.R), project-neutral
     fixture tests (netmeta smokingcessation and Senn2013), costs, plain-
     language screens, phases 0-6, risks. No code changed. Next valid task:
     PM decisions listed in section 10 of the plan; then Phase 0
     (dependency check for netmeta with meta 8.5-0).
  63. NMA Phase 0 done (2026-12-19, NMA workspace, feature/nma). PM
     approved the plan's recommendations (decision 4, the Phase 5 topic,
     still open). Latest CRAN netmeta 3.9-0 needs meta >= 9.0-0, so the
     archived netmeta 3.7-0 (needs meta >= 8.5-0) was chosen; meta stays
     8.5-0 and the pairwise engine is unchanged. renv.lock: 106 -> 115
     records, additive only (netmeta 3.7-0, abind, colorspace, ggrepel,
     igraph, magic, mvtnorm, plyr, reshape2); the 106 existing records are
     byte-identical. Pins updated: engine-source-manifest.json (renv.lock
     entry, so a new engine release), engine-baseline.json
     (approved_lock_sha256 + previous value + note), overlay
     base_manifest_sha256. Finding: the overlay may never cover R/, config/
     or renv.lock, so R/27N must also go into the engine manifest (plan
     corrected). Risk for Phase 6: web/R/final_qc_checks.R:280 compares the
     whole-lock fingerprint of each analysis, so existing reviews would show
     "not current environment" after merge. Proposed fix (PM decision):
     compare the packages each analysis used. Checks: netmeta functions run
     on smokingcessation/Senn2013 (multi-arm, netsplit, design-by-treatment,
     P-scores, league table, graph, forest, disconnected network);
     renv::status shows the new packages installed and recorded; the NMA app
     starts with the new engine fingerprint, the worker starts cleanly, and
     the standard set passes 9/9. Next valid task: Phase 1 (R/27N engine
     with fixture tests).
  64. NMA benchmark papers chosen (2026-12-19, NMA workspace, feature/nma,
     PM decision). docs/NMA_IMPLEMENTATION_PLAN.md new section 12, plus
     updates to section 5 (tests) and section 8 (phases 1, 4, 5). Roles:
     Linde 2015 Ann Fam Med (netmeta Linde2015 data) and Cipriani 2018
     Lancet (public Mendeley data, licence to check first) are engine
     answer keys; Ho 2022 BMJ is the checklist for methods, tables,
     figures and supplement (structure only, no copying, CC BY-NC); Palmer
     2021 BMJ not used (no data). Correction: Linde 2015 is Bayesian, so
     published values are checked with a tolerance (log-OR difference
     <= 0.05) and exact checks compare with netmeta on the same data.
     Check: netmeta 3.7-0 on Linde2015 leaves out 7 studies without
     response data, giving 59 studies and 9 treatments as in the paper;
     random-effects ORs vs placebo are within 0.02 log-OR of the published
     Table 3 (for example SSRI 1.68 vs 1.69, Hypericum 1.99 vs 2.03). The
     four PDFs are kept outside git in SRMA-Web-Platform_nma/benchmarks/
     (licences). Next valid task: Phase 1 (R/27N engine with fixture tests,
     including nma_engine_linde2015).
  65. NMA Phase 1 done (2026-12-19, NMA workspace, feature/nma), except
     the Cipriani 2018 test. New engine R/27N_run_network_meta_analysis.R
     (netmeta 3.7-0, one outcome per run). It reads nma_spec.json plus arm
     data and/or reported comparisons, and writes 8 tables (CSV + workbook),
     network graph and forest plot, and a summary with output
     fingerprints. It fails closed with plain messages (input problems,
     separate network parts) and lists studies left out. Pinned in
     engine-source-manifest.json (109 entries; new engine release
     snapshot-2ba9d877fe5791c1); overlay base_manifest_sha256 updated. New
     web/adapter/nma.R (web_nma_numeric_contract: output fingerprints,
     CSV = workbook within 1e-12, cross-table agreement). Finding: for
     REML/ML, netmeta needs the arm counts to model multi-arm studies
     (smokingcessation tau2 0.450 vs 0.427 without), so R/27N passes them
     and states the limitation when only comparisons are given. Tests (new,
     scientific runtime; runner Test-SRMA-NMA.ps1 updated): nma_engine_binary,
     nma_engine_continuous, nma_engine_linde2015 (59 of 66 studies,
     published ORs within tolerance, largest log-OR gap 0.021),
     nma_connectivity, nma_numeric_contract; all PASS. Standard set 9/9 PASS;
     the NMA app starts with the new engine. Known, not caused by this work:
     baseline.R fails here and in _modify (it ignores the overlay for 4 web
     files). Open: the Cipriani 2018 dataset (CC BY 4.0) must be downloaded
     in a browser before its test can be written. Next valid task: Phase 2
     (arm-level table, converter, treatment dictionary in the web layer).
  66. NMA Phase 2 done and Cipriani 2018 benchmark added (2026-12-19, NMA
     workspace, feature/nma). New web/R/nma.R: arm-name suggestions,
     converter from human-verified two-arm rows to arms/comparisons (values
     copied as verified; a shared arm kept once only if identical; problems
     returned as plain messages, never filled in), treatment dictionary with
     required reasons for grouping/renaming, engine inputs with provenance,
     and the input writer. Tests nma_arm_conversion and nma_web_to_engine
     (smokingcessation as two-arm rows through the web layer and R/27N
     equals netmeta) PASS. Cipriani 2018 public data (CC BY 4.0; trimmed
     fixture web/tests/fixtures/cipriani2018_arms.csv with SOURCE note):
     drug-level grouping of 91 reported names to 22 nodes, dose arms combined,
     6 non-whole counts rounded, 1 partial study left out (all recorded in
     the test; the engine stops first on each). Efficacy 473 studies, largest
     log-OR gap 0.095; acceptability 462 studies, 0.071; all inside the
     published intervals; exact against netmeta. R/27N changes: NOT_ESTIMABLE
     when REML/ML does not converge (efficacy here), and count errors name
     the study and arm; re-pinned (engine snapshot-a06db8712c1f9dab).
     nma_engine_cipriani2018 takes about 6 minutes (run on demand). All NMA
     tests and the standard set 9/9 PASS. Next valid task: Phase 3 (web
     workflow screens, worker job, version records, progress messages).
  67. NMA Phase 3 done: web workflow (2026-12-19, NMA workspace,
     feature/nma). New page Analysis -> Network analysis with the five plain
     steps (treatments, network picture, similarity judgment, approve and run,
     results with league table, consistency verdict and ranking caution).
     New immutable nma_versions table (migrations 021/022), gates nma_plan and
     nma_results, worker job run_network_meta_analysis running R/27N in the
     scientific runtime with input fingerprints and output hash checks.
     Network versions do not count as evidence revisions. Re-pinned
     engine_entry.R (manifest) and service.R, adapter.R, app.R (overlay);
     engine snapshot-2dbbea89547ba021. Tests nma_service (real service end to
     end, one labelled evidence-context seam because READY evidence now needs
     the AI provider) and nma_ui_plain_language PASS; headless-Chrome
     walk-through of a demo instance reached an approved result. All NMA
     tests, related UI tests and the standard set 9/9 PASS. Known, not caused
     by this work: b2_e2e and c1_fixture cannot reach READY offline (on-page
     screening edits are disabled). Next valid task: Phase 4 (NMA manuscript,
     QC, Ho 2022 checklist; dashboard progress for NMA).
  68. NMA Phase 4 is done: the report and QC (2026-12-19, NMA workspace,
     feature/nma).
     - Approving network results now requires a certainty rating for every
       comparison with the reference, with a reason below High.
     - New step 6 "Prepare the report" runs the worker job build_nma_report.
       It writes a Word report (Methods and Results text, Tables 1-5,
       Figures 1-2), an xlsx supplement (S1-S6: characteristics by
       comparison, studies with risk of bias, direct/indirect split,
       PRISMA-NMA, Ho 2022 checklist coverage, QC) and a checks file.
     - Every number in the text is traced to a results cell and recomputed.
       The job stops on a mismatch or when an output hash has changed.
     - QC section 6 has 14 checks that report real results and are shown in
       plain words.
     - Deviation, recorded in plan section 17: a standalone report, not the
       pairwise manuscript pipeline, which is unchanged. The dashboard still
       counts only pairwise analyses.
     - I-squared is now shown as a percent.
     - New test nma_manuscript_numbers passes. nma_service is extended
       (certainty, report job) and passes.
     - A browser walk-through (demo from step 5) worked.
     - All NMA tests, the related UI tests and the standard set (9/9) pass.
     Next valid task: Phase 5, which needs PM decision 4.
  69. NMA Phase 5 started (2026-12-19). PM decision 4: replicate Linde 2015
     through the web app; AI cost of a 3-5 study pilot approved. Pilot
     studies with open full text: Mynors-Wallis 1995, Hollyman 1988, Philipp
     1999 (three arms). PDFs are in local-data/linde-pilot-pdfs and are not
     committed; Blashki 1971 refused automated download. Plan section 12.5.
     The pilot also needs other paid AI steps: plan drafting, screening,
     eligibility and risk of bias (PM approved, about USD 1-2).
     Progress in the web app (port 3840): new review created; plan drafting
     first failed because config/initialization_agent.yml named the retired
     model gpt-5 (OpenAI HTTP 404, no charge; the same bug is on main).
     Fixed to gpt-5.6 (commit e28211e, manifest re-pinned); drafting then
     worked. Plan approved with the 5 recommended choices (by Claude for the
     PM), not registered (pilot reason recorded), searches generated (quality
     PASS). The PubMed query returns 1195 records and finds all 3 pilot
     studies. b1_pipeline and b1_pipeline_guard fail with and without the
     fix (they predate it). PM choice: run the app's normal flow on PubMed
     only (option A; option B "known studies" import was dropped because it
     would bypass screening or change the locked search path).
     PM principle (2026-12-19): keep Human Decisions to the minimum. Making the
     plan PubMed-only took 6+ repeated decisions (registration twice, plan
     review twice, manual version selection, re-activation of unchanged
     concepts). Fixed generically:
     - web_import_project carries forward the latest final registration
       status (Registered / Not registered; "in progress" is asked again) and
       a configuration review when plan and concepts are byte-identical to an
       approved version (audit GATE_CARRIED_FORWARD);
     - web_require_activated accepts a version whose search concepts equal an
       activated version's, once its own configuration review is approved;
     - saving your own search concepts now selects the new version and opens
       its decisions.
     New test minimal_human_decisions PASS; context_bar, dashboard_progress,
     inpage_approvals, low_priority, manuscript_acceptance, qc_researcher_review,
     qc_workflow_integration, plain_language, steps_admin, nma_service, b1_import
     PASS. Ten older tests fail identically with and without the change
     (b1_pipeline, b1_pipeline_ui, b1_review_ui, b1_security, b1_ui,
     b2_reconciliation, c1_extended, manuscript_revision, qc_pdf_followup;
     b1_operator_acceptance is a manual script needing arguments): stale
     test backlog, not caused by this work.
     PubMed retrieval then failed: R/16 sent the long approved query by GET
     (HTTP 414). Fixed: ESearch by POST with the same History Server result
     (commit d8cad5e; checked on the pilot query: 1195 records, EFetch OK).
     Pilot state (Version 6, "Screening"): PubMed only, 1195 retrieved,
     1178 after deduplication, screening start approved, records prepared.
     UX issues logged for later (Minimal Human Decisions): the evidence page
     needs step selection, Start, and "Save result as new evidence version"
     for every stage; after saving, the step list stayed stale until a page
     reload; "Approve screening start" repeats the approved plan; the
     "Approve title/abstract screening" decision is shown before AI screening.
     Paused before AI screening of 1178 records (gpt-6-luna, about USD
     0.4-0.6): above the cost the PM approved for the 3-study pilot.
     PM approved the screening cost. AI screening of 1178 records took about
     14 min (Version 7): Include 78, Unclear 37, Exclude 1063. Philipp and
     Hollyman: Include. Mynors-Wallis 1995 (amitriptyline vs placebo):
     wrongly excluded as "ineligible intervention" (the AI said a TCA is not
     an eligible class; the plan's intervention text named no classes). The
     toolkit had no way to bring back an AI-excluded record. Fixed
     generically: the Human Review workbook has an AI_Excluded sheet;
     Include there brings a record into Human review with a note (commit
     37d7a6b, test ai_excluded_rescue); finalization now accepts such
     records (commit c29fa00, found when the pilot finalize stopped).
     Human decisions (Claude for the PM, one Excel): 115 AI Include/Unclear
     kept as Include (2 pilot studies assessed; 113 kept without detailed
     assessment, noted in each row), Mynors-Wallis brought back; AI-only
     Exclude 1062. Screening finalized: 116 reports to full text (Version 9).
     Full text: marking 113 unobtainable reports needed one edit each, and
     AI eligibility (R/23) would also have assessed them from metadata at
     AI cost. Fixed generically (commit fae4b97, test fulltext_not_retrieved):
     one Human action with a reason records every report with no PDF and no
     decision as "Not retrieved" (PRISMA: not retrieved); such reports are
     not sent to AI eligibility. Pilot: 3 PDFs uploaded (Versions 10-12),
     113 marked Not retrieved (Version 13), AI eligibility started on 3.
     Test note: b2_e2e (and b2_reconciliation) use the old on-page screening
     edits, which are disabled, and stub the worker runtime; stale backlog.
     AI eligibility ran on the 3 reports only (all Include, High; the same
     AI had excluded Mynors-Wallis at title/abstract). Full text: 3 Include
     with Study IDs; finalized (Version 21). AI extraction ran; its numbers
     needed Human correction against the PDFs (Philipp response events
     missing; Hollyman given as an ordinal scale). Human extraction rule:
     latest time point within 6-8 weeks, randomised denominators, missing
     outcomes counted as non-response. Values: Philipp week 8 (derived from
     % x ITT n) Hypericum 76/106, imipramine 70/110, placebo 29/47 (three
     rows); Mynors-Wallis week 6 HRSD<=7 amitriptyline 9/31, placebo 1/30;
     Hollyman week 6 "greatly improved" 37/90 vs 23/88. Linde 2015 data
     list Mynors-Wallis as 16/31 vs 9/30, which mixes week-12 HRSD (16) and
     week-12 BDI (9) rows of Table V; the other two studies match Linde.
     Single-reviewer verification (reason recorded). RoB 2 AI proposals
     accepted: Philipp Some concerns, Mynors-Wallis High, Hollyman High.
     Evidence READY (Version 64). Network analysis in the web app: Hypericum
     vs placebo OR 2.15 (0.69 to 6.72), TCA vs placebo OR 1.89 (0.84 to
     4.27), tau2 0.276, I2 59%; identical to an independent netmeta run on
     the same data. With Linde's Mynors-Wallis values the same network gives
     OR 2.07 (1.06 to 4.08) and 1.65 (1.03 to 2.64). Certainty Very low for
     both (Claude for the PM). Report built: 21 numbers match, 14 QC checks
     Done. AI cost: screening gpt-6-luna 1178 calls, about 1.28M input and
     0.14M output tokens; plan draft, eligibility, extraction and RoB used
     few calls on 3 reports (exact usage not logged in one place).
     More generic fixes from the pilot: plain messages for the focused-
     verification prerequisites (df9306c); network plan accepts a named
     time window when studies report different time points (991d8d0, test
     nma_time_window) and its report check (24ef3e9).
     Later improvements (logged, not done): AI plan draft should name
     eligible intervention classes; full-text PDF upload and bulk control sit
     under "Step 5 — Human Numeric Verification" (misleading heading); added
     outcome rows have identical labels until filled; RoB needs 18 separate
     Human entries (a reviewed bulk accept of AI judgements would follow the
     minimal-decisions principle); focused verification needs the paid AI
     scope advice; NMA arm-name suggestions can arrive after the user types.
     Next valid task: PM reviews the pilot result; then Phase 6 (merge).
  70. Reviewed bulk accept of AI risk-of-bias judgements (2026-12-20, PM
     request). At the RoB stage the evidence page shows one table (study x
     domain, plus overall) of the saved AI judgements that still have no
     Human entry; hovering shows the AI reason. One confirmation ("I read the
     reports and agree with every judgement in this table") saves them all in
     one new version as Human decisions (rationale "Agree with the AI proposal
     after reading the report: <AI reason>", marked .ai_proposal_accepted).
     Human-entered rows are never changed. Skipped for manual entry: AI
     proposals that are missing, ambiguous or outside the tool's vocabulary
     (RoB 2 / ROBINS-I), and the overall judgement of a study where any domain
     differs from the AI. No AI cost. Code: web_b2_rob_bulk_candidates and
     web_b2_accept_ai_rob in web/R/evidence.R, evidence_rob_bulk_ui in
     web/ui/evidence.R; new test web/tests/rob_bulk_accept.R (4 PASS).
  71. Remaining pilot UX follow-ups (2026-12-20, PM request).
     (a) The record review section is named after the stage (full text: "Full-text
     review: upload PDFs and record decisions"; RoB: "Risk of bias: check or
     change single judgements"; "Step 5 — Human Numeric Verification" only at
     extraction). (b) Record labels show study ID, time point, numbers
     (e.g. 76/106 vs 29/47) and state (needs entry / entered / verified);
     identical labels get "#2". (c) NMA arm names typed by the researcher are
     kept when the table is redrawn (inputs keyed by outcome row), and the
     treatment-grouping table follows later arm-name changes automatically,
     keeping treatment names and reasons already typed (checked in the live app
     on Version 64; nothing saved). (d) The plan-drafting prompt
     (prompts/project_initialization_prompt.md, rule 26) now asks the AI to
     name every eligible member class and named agents when an intervention or
     comparator is a class, or to raise a human decision (cause of the pilot's
     amitriptyline false exclusion). Not exercised with a paid AI call.
     (e) "Prepare focused verification" is offered only when the AI scope advice
     is saved and focused verification is not yet prepared (no dead end; Step 5
     direct entry unchanged; the R/25B engine still needs the advice).
     (f) A step started with Start on the evidence page is saved automatically
     as a new version when it completes and the new version is loaded; results
     of steps started elsewhere or after moving to another version keep the
     Save button. Approvals (gates) are unchanged: one per stage and version is
     a scientific audit rule and was not relaxed. New test
     web/tests/evidence_ux_followups.R (3 PASS).
  72. NMA Phase 6: merge feature/nma into main (2026-12-20, PM approved: fix
     the QC lock check first, then open a PR and merge it). Checked before
     merge: origin/main and every _modify branch are ancestors of feature/nma
     (main 95 commits + 24 NMA commits); _modify has no uncommitted code; the
     old 6.3.16-rc1 / block-c7 branches are superseded snapshots (all their
     files exist in feature/nma). One toolkit serves both pairwise SR-MA and
     NMA (Analysis > Meta-analysis / Network analysis).
     Final QC lock check (plan §9 risk): an analysis is "current runtime" when
     its R version and the versions of the packages it recorded equal the
     current lock (web_c3_analysis_runtime_current), so adding netmeta and its
     dependencies does not invalidate analyses run before the merge; a changed
     package version still does; records without a package list keep the
     whole-lock comparison. New test web/tests/final_qc_runtime_match.R (4 PASS).
     Known, not caused by NMA: c3_operator_acceptance, c3_reconciliation and
     c3_ui fail identically on main (_modify, 74814ea) and feature/nma
     (stale fixtures, like b2_e2e / b2_reconciliation).
     After merge: the _modify workspace needs `git pull` and the new packages
     (netmeta, abind, colorspace, ggrepel, igraph, magic, mvtnorm, plyr,
     reshape2) in its R 4.6 library before using Network analysis; the lock
     change means a new engine release acceptance there; the paid R/40 check
     is a separate PM approval.
     Result: 9 standard + 12 NMA + 10 related tests PASS; PR #4 created and
     merged into main (merge commit 364d4a2). Next valid task: update the
     _modify workspace (pull main, install the new packages), then the PM
     decides on the paid R/40 check for this toolkit change.
  73. One working copy (2026-12-20, PM decision). Instead of updating _modify,
     SRMA-Web-Platform_nma is now the only working copy. The NMA pilot data
     moved to local-data\nma-pilot (opened with "Start SRMA (NMA pilot
     archive).bat"; Start-/Stop-SRMA-NMA.ps1 take -DataName). _modify's data
     was copied into local-data\nma with the existing -CopyOriginalData
     launcher (61,043 files, every folder identical in count and size; 17
     projects, 4 not deleted, as in _modify); the DB gained the NMA tables
     by migration. Checked in the app: the SGLT2 review opens and its Word
     manuscript (Version 459) is downloadable; the pilot archive opens on
     another port. _modify is kept unchanged as a frozen backup.
  74. Paid R/40 check of the SGLT2 manuscript, Version 459 (2026-12-20, PI
     approved the in-app dialog in chat: GPT-5.5 flex, at most USD 6.21).
     - First click finished NOT_ASSESSED with no provider call (validation
       files not prepared); nothing billed.
     - Evidence package (R/38) failed: "GRADE assessment names an analysis
       outside this manuscript". Cause: the 6 GRADE entries point to analysis
       versions approved 2026-12-04; the analyses were re-approved 2026-12-13
       (forest template only) with identical results. Fix e1e2aa7
       (`web_dossier_grade_analysis` in web/R/r40_dossier.R): a GRADE entry
       follows its analysis to the one re-approved version with the same
       group and role, the same plan sha256 and an equal result summary;
       otherwise it still fails. Test `r40_grade_carry_forward.R` PASS;
       standard 9/9 PASS.
     - R/38 and R/39 prepared and approved (notes entered by Claude on behalf
       of the PI; 25 citations re-verified in PubMed, all PASS).
     - Result (job d65a641326b1443544694e889e45fff4, 2 AI steps, USD 0.98;
       project total USD 16.72): numeric, citation, coverage, structure,
       statistical methods and all pairwise checks PASS. FAIL: cross-section
       semantics, narrative study results and narrative interpretation, all
       from one Discussion sentence ("the absence of observed events in
       sparse cardiac-surgery trials" for ketoacidosis), while the frozen
       evidence records events (Oosterom-Eijmael 2026 1/392 vs 0/392; Ruste
       2026 2/117 vs 0/392). A real manuscript error, not a toolkit defect.
       Pending as expected: PRISMA, reference and GRADE approvals (human
       steps).
     Next valid task: PI decides on the corrected sentence (Revise
     manuscript), then one more paid check (about USD 1), then the human
     steps, author approval, Final QC and export. Known open item: the
     Protocol & Certainty screen still keys prior GRADE by analysis version.
  75. Discussion corrected (2026-12-20, PI decision: correct and stop, no
     paid re-check). In the app (Revise manuscript, Wording, entered by Claude
     (AI) on behalf of the PI) the ketoacidosis sentence now reads:
     "Ketoacidosis was reported in two studies with few events (1/392 versus
     0/392 in a randomized trial [14] and 2/117 versus 0/392 in an
     observational cohort [18]), which did not permit quantitative synthesis;
     these sparse data cannot establish safety." Version 461
     (bd3113424e280edcabcdd1e18be78b98) holds the new Word file; the old
     sentence is gone. R/40 for Version 461 has not been run (PI decision).
     Next: the PM approves the Phase 7 plan (docs/NMA_IMPLEMENTATION_PLAN.md
     §18: NMA in the main manuscript, R/40 NMA rules, network geometry).
  76. Phase 7.1 network geometry (2026-12-20; PM approved plan §18.4 as
     recommended: web layer only, MIXED route in scope). The toolkit now tells
     star or chain networks, loops only inside multi-arm studies, and closed
     loops formed by different studies apart, and labels every comparison
     direct only, indirect only, or direct and indirect (from the engine's
     split). Used on the network step, the results and certainty steps, the
     report Methods/Results text (traced numbers), Table 2, and a new QC check
     that the inconsistency df equals R/27N's test. Details:
     docs/NMA_IMPLEMENTATION_PLAN.md §18.5. Also fixed: step 5's
     direct/indirect table failed to render when a comparison had no indirect
     estimate. New test nma_geometry; 12 NMA tests and the standard 9 PASS;
     checked in the browser on the NMA pilot archive (app stopped after).
     Next valid task: Phase 7.2, NMA in the main manuscript (NETWORK and
     MIXED routes; the first AI draft needs the in-app cost approval).
  77. Phase 7.2 NMA in the main manuscript (2026-12-20). An approved
     network meta-analysis enters the manuscript, on its own or after
     pairwise analyses. Saving the plan freezes the network tables, figures,
     report text and supplement, each hash-checked. Methods and Results
     carry the report's traced text. Five tables and two figures are
     renumbered after the existing ones. The abstract, title, keywords, AI
     writing rules and numeric check also cover networks. The Manuscript page
     names the networks it will include and moves from a network-analysis
     version to its study-data version. Details:
     docs/NMA_IMPLEMENTATION_PLAN.md §18.6. Tests: nma_service section 7
     (new), 12 NMA, standard 9 and manuscript/R/40 tests PASS;
     manuscript_revision fails identically on the committed code
     (pre-existing). Checked in the browser on the NMA pilot; Generate not
     clicked (paid).
     Next valid task: Phase 7.3, network facts in the R/38 dossier. The
     first AI draft (Phase 7.5) needs the PI's cost approval.
  78. Phase 7.3 network facts for R/40 (2026-12-20).
     Probe: the pinned R/40 numeric step reads every numeric line of R/38's
     results_factual_blocks.md as a fact and does not hash-check that file,
     so network facts appended to it are checked by unchanged R/40.
     The evidence package job appends one fact block per approved network
     (sizes, geometry, model, transitivity, estimates with evidence type and
     certainty, league, P-scores, heterogeneity, split or "could not be
     assessed", report text) and adds nma_facts.csv. In a mixed review, groups
     analysed only by a network leave the staged R/38 synthesis plan (recorded
     in the binding). Network-only reviews stop with a plain message until
     Phase 7.4. Details: docs/NMA_IMPLEMENTATION_PLAN.md §18.7.
     Tests: nma_service section 8 (new), NMA/R/40/manuscript tests and the
     standard 9 PASS. Not yet run on a real mixed project.
     Note: the dossier producer changed, so earlier R/38 dossiers (SGLT2
     project) must be prepared and approved again before the next check.
     Next valid task: Phase 7.4, R/40 network rules and the network-only
     route.
  79. Phase 7.4 R/40 for network meta-analyses (2026-12-20). Rule matrix
     r40-submission-matrix-v3 with nine NMA rules (NMA_PRISMA deterministic,
     wording guards, semantic rules with exact quotes). Approved frozen
     networks form the NMA profile and the input contract's networks item.
     The statistical methods register adds network records. Network-only
     manuscripts are checked by a new Web route: deterministic checks, then
     the same journalled, budgeted AI steps. Details:
     docs/NMA_IMPLEMENTATION_PLAN.md §18.8. Tests: new nma_r40 PASS;
     NMA/manuscript/QC/R/40 tests and the standard 9 PASS, except failures
     that are identical on the committed code (qc_r40_phase_b,
     qc_p4_decision_lineage, qc_pdf_followup, qc_researcher_review_rc1,
     manuscript_revision).
     Next valid task: Phase 7.5 on the NMA pilot. The paid draft and check
     wait for the PM's cost approval.
  80. Phase 7.5 NMA pilot end to end (2026-12-20). Paid draft (Version 71)
     and paid R/40 checks on the network-only route. Generic fixes for the
     defects found: reference relevance, draft submission without pairwise
     analyses, Version bar on the Network page, title and Methods/Results
     wording, network gate on the result's parent, R/40 evidence (PRISMA
     counts, Human decisions, executed search record), numeric scope and a
     disclosed Protocol deviation. Last check: all numeric, count, methods and
     eight of nine NMA rules PASS; METHODS_PROTOCOL lacked the search-date
     evidence (fixed, not re-checked); one AI quoting slip on transitivity.
     R/40 cost so far about USD 0.58. Details: docs/NMA_IMPLEMENTATION_PLAN.md
     §18.9. Tests: NMA/manuscript/QC/R/40 tests and the standard 9 PASS, except
     the pre-existing manuscript_revision and qc_r40_phase_b failures.
     Next valid task: one more paid check (PM cost approval), then the release
     approvals for a network-only review.
  81. English/Korean display switch (2026-12-20). A two-button switch in the
     header (English / 한국어) changes the on-screen labels, guidance, status
     and confirmation messages; the choice is kept in the browser. Manuscripts,
     generated files, file names and researcher-entered notes stay English.
     The dictionary is web/ui/i18n_ko.json (exact texts, sentence patterns and
     phrase fragments); web/ui/i18n.R translates the page in the browser and
     restores the English text when switched back. NMA activity in Security &
     Audit now reads in plain words. A crawl of all 16 pages in Korean mode
     leaves only file names, the manuscript heading and researcher notes in
     English. Tests: new ui_language PASS; standard 9, nma_r40 and
     nma_ui_plain_language PASS; b1_ui, b1_review_ui, b1_pipeline_ui, c2_ui,
     c3_ui, manuscript_revision and b1_security fail identically without this
     change (pre-existing).
  82. Final R/40 check of the NMA pilot (2026-12-20). The first final run
     (job 6946aff0) passed every content rule but was not recorded as
     complete: the receipt did not carry the executed NMA_PRISMA check
     (fixed generically in f007e35, test in nma_r40). The re-run (job
     ff504021, Version 71, flex, USD 0.106) is complete: 25 PASS, no FAIL;
     the 8 non-applicable pairwise/R38/R39 rules are NOT_ASSESSED by design,
     and the Human release approvals (author approval, PRISMA selection,
     references, certainty) are pending. Author approval is now open in
     the Manuscript page. R/40 cost on the pilot: about USD 0.82.
     The toolkit is merged into main as its final version.
     Next valid task: the Human release approvals of the pilot (PM).
  83. NMA pilot release fixes (2026-12-20/21, commits 9154c2a..25f8ade,
     branch feature/nma). Generic toolkit changes found while taking the
     pilot through manuscript approval and Final QC:
     - Manuscript approval verifies an automatic draft by its production
       record; an approved manuscript can be checked (R/40) again.
     - Manuscript drafting and the scientific QC use gpt-6.3-astra (xhigh
       reasoning); the model that wrote a draft is recorded. R/40 stays on
       GPT-5.5. gpt-6.3-astra has no price table, so its cost is reported
       as tokens only (V80 draft: 20,081 in / 7,604 out; QC: about 47k in /
       23k out).
     - R/40 network route: approved outcome names are not result numbers;
       quotes may capitalise their first letter.
     - Final QC: network certainty is read from the approved network
       results; the AI check runs from step 1; failed runs that did not
       reach the AI are re-checked instead of reused; the PRISMA link for
       analysis (non-narrative) routes checks the flow audit against the
       selection count. The QC input now carries the approved network facts,
       registration decision, protocol amendment, statistical methods, the
       executed search record (databases, last search date), the planned
       extraction workflow and the process facts.
     - NMA engine (R/27N): new study-level forest plot of each directly
       compared pair (events/n, mean/SD/n or TE/SE per arm, direct and
       network estimates); tables carry notes (league, heterogeneity), the
       nodes table drops empty grouping columns, the Methods sentence says
       when arm names were used as recorded.
     - NMA results approval: what is missing is shown next to Approve; the
       certainty review is carried forward when the estimates are unchanged.
     - Word output: adjacent citations are grouped ([8] [7] [6] -> [6-8]);
       doubled periods in references are removed.
     - xml2 is required in the user R library for the R 4.6 engine.
     Pilot: network results Version 76 approved; draft Version 80 (R/40
     complete, USD 0.136) approved as Version 81. Scientific QC on Version
     81: 5 blocked (2 toolkit gaps fixed above; 3 author inputs). The PM's
     author inputs were applied as wording revisions (Discussion: dropout
     due to adverse effects not analysed; Discussion: the replicated Linde
     2015 pharmacological NMA, distinct from reference 17; Declarations:
     none/none/role-based contributions/not applicable) -> Version 87.
     The Methods registration reason quotes the PM's registration record
     and cannot be edited in the manuscript (by design).
  84. Final QC policy and QC inputs (2026-12-21, commit 655961d). Version 87
     (R/40 USD 0.15) was approved as Version 88; its scientific QC blocked 5
     different findings (selection, RoB, manuscript approval and table
     numbers not in the QC input; the replicated Linde 2015 NMA not in the
     reference list). PM decisions: (1) fix the QC input gaps generically;
     (2) add the reference and regenerate; (3) the PM may record a
     disposition for an AI BLOCKED finding. Done:
     - QC input: Human-confirmed selection (study-ID digest), approved RoB
       records, extracted study/group characteristics (their verification
       state as recorded: the pilot rows are UNVERIFIED AI extractions),
       approval stages, manuscript approval; network facts add within-design
       Q and per-treatment/pair/study counts.
     - AI BLOCKED findings are Final QC step 2 items; a CONFIRM decision with
       a reason, bound to the QC version and finding, clears that finding;
       deterministic findings stay blocking.
     - R/34 Table 2 drops all-NR optional columns (the SGLT2 renal/LVEF
       columns no longer appear); Methods/Results lose internal terms.
     - Manuscript page: "Add references (optional)" PubMed IDs with a note
       for the writer; a changed reference list makes a new plan from the
       same study data (PubMed-checked).
     - Fixed: web_c2_word_blocks broke r40_dossier (regression of b555ceb).
     Pilot: Version 90 drafted with PMID 25583895 (reference [8]);
     Declarations re-applied -> Version 92; R/40 complete (USD 0.18; pilot
     R/40 total about USD 1.89). Next: PM approves Version 92, scientific
     QC on the approved version, PM Final QC step 2 (PRISMA, references,
     AI findings).
  85. Pilot completion under delegated approvals (2026-12-21, commits
     86d8db7, ff184d5, e879689, bbaac18, aa0692e). The PM delegated every pilot
     approval to the coding agent (this pilot only: the manuscript quality is
     secondary to testing the toolkit); each rationale says "Approved by
     Claude under the PM delegation for this toolkit pilot". Done:
     - R/40 network checks accept an evidence quote that joins separate fact
       lines when each line is verbatim in the facts.
     - Final QC: PRISMA files of a revised manuscript link through the
       revision origin; a PRISMA confirmation in step 2 approves the
       production PRISMA files; an AI "not assessed" finding for a primary or
       critical outcome is a step 2 item; free-text RCT designs and
       sentence-form RoB tool names map to the adaptive RoB validator.
     - Final QC summary and metrics follow the current submission state
       ("all resolved", "Ready for final approval", "Final check approved")
       instead of the saved report status.
     - Final QC step 2: a recorded AI disposition is carried forward when
       another approval (e.g. PRISMA) changes the review scope, instead of
       asking the same question again.
     Pilot: Version 92 approved as 93; its QC found a leftover author
     placeholder in the Discussion (fixed by revision -> Version 95, R/40
     complete) -> approved as Version 96. Version 96 scientific QC: 2 AI
     findings (UNVERIFIED characteristics; Table 2 shows two arms per
     multi-arm study) confirmed with reasons; PRISMA confirmed; C03 (dropout
     due to adverse effects not analysed) confirmed. Final check (C3):
     machine checks PASS, 5 Human items confirmed, approved (PASSED).
     Release eligibility stays "external acceptance pending" (PostgreSQL,
     canonical runtime, credentialed providers): deployment-level, not
     reachable in a local pilot. R/40 billed for the pilot: about USD 2.55 in total (the last three re-runs after
     toolkit fixes: USD 0.14-0.15 each).
     Scientific QC (gpt-6.3-astra) has no price table; tokens are recorded.
     Follow-ups (toolkit): R/34 Table 2 one row per arm for multi-arm
     studies; table note for UNVERIFIED AI-extracted characteristics; the
     final check approval sits under Administrator tools (move it into the
     researcher's step 2); the final check (C3) re-verifies pairwise
     analysis lineage only: an NMA manuscript keeps its network results in
     source$networks, so "Analyses checked" is 0 (add network lineage); any web code change invalidates the R/40 receipt, so a
     finished pilot needs a paid re-run after each toolkit fix.
  86. Pilot follow-ups done (2026-12-21, PR #7). The four toolkit follow-ups
     of item 85 are fixed:
     - Final QC step 2 has the researcher's final approval: once every
       required check and review item is resolved, the final check is
       prepared automatically (local, no AI cost), its items are listed, and
       one confirmation with a reason approves it; deterministic problems
       are listed and block. The listed items are saved in one record (one
       record per item re-verified every source and took minutes); a
       progress line shows while it saves (about a minute).
     - The final check re-verifies network meta-analyses: stage, PASS
       result, plan and result review against the approved network, tables
       and figures against its output hashes, report files against its
       report job ("Analyses checked" now counts networks).
     - R/34 Table 2 has one row per study arm when a study has more than two
       arms (two-arm reviews keep the current layout); checked on the pilot
       snapshot: 8 rows for 3 studies, Philipp 1999 placebo now shown.
     - Tables 1-3 carry a note when their characteristics are unverified AI
       extractions.
     Pilot: R/40 re-run on Version 96 (USD 0.11; pilot total about USD
     2.66), final check approved through the new step 2 panel (PASSED).
     Tables 2 and the note appear in the Word file at the next manuscript
     regeneration. The last commit (one-record approval) again invalidates
     the pilot R/40 receipt; it was not re-run.
  Tests: `r40_dossier.R` PASS (new sections 8: failure details and stop
  message), `manuscript_abstract_registration.R` PASS,
  `statistical_methods.R` PASS, `manuscript_finalization.R` PASS.
  `qc_r40_phase_c.R` FAILS in its pairwise Mock case (pairwise semantic
  rules stay NOT_ASSESSED); the same failure occurs with the pre-session
  `r40_bound_preflight.R`, so it predates this work: unresolved.
  Overlay hashes refreshed (`web/ui/manuscript.R`, `web/R/manuscript.R`).
  Blocker: the OpenAI account has no API credit. Next valid task: PI adds
  credit, then run Check manuscript on Version 419
  (`6000978425c343aa74541550c716711b`; about USD 1.2, USD 2.15 left under
  the cap), then manuscript approval, Final QC and export. Observations: the
  Revise editor once showed the previous version's Discussion after a
  regeneration until the page was reloaded; after Check manuscript the
  status panel sometimes stays stale until reload. Paid R/40 remains enabled
  (grant-gated). Updated 2026-12-05.
50. 2026-12-06 — Version 419 checked with paid R/40 (gpt-5.5) after the PI
  added OpenAI credit. Grant entered by Claude (AI) on behalf of the PI.
  Job `9c9b47cbe9e47112140d6b7fcb5f294d`: both AI steps COMPLETE, cost
  USD 0.85 + 0.97 = USD 1.82; running total USD 11.67 of the USD 12 cap
  (USD 0.33 left, not enough for another run). Result: no FAIL. PASS for
  numeric claims, citations, artifact coverage, identifiers, structure,
  cross-section semantics, narrative interpretation, pairwise study counts,
  estimates/CI, artifact numerics, RoB and GRADE approval. NOT_ASSESSED:
  author confirmation, PRISMA selection and reference approval (human
  steps), and seven AI rules. Diagnosis of those seven against the saved
  AI answer:
  - METHODS_PROTOCOL, NARRATIVE_STUDY_RESULTS, PAIRWISE_ADDITIONAL_ANALYSES:
    AI said PASS, rejected only because its quotes differed from the source
    in line wrapping (protocol YAML) or Markdown escapes (`\|`). Toolkit
    defect, fixed (see below); a replay of the saved answer with the fix
    accepts all three quotes.
  - PAIRWISE_DIRECTION, MIXED_CONSISTENCY: AI said PASS but cited facts for
    only some pooled analyses (the rule needs every analysis). Prompt now
    names the required facts per rule.
  - STATISTICAL_METHODS_REPORTING: AI gave 6 witnesses; 67 records (23
    distinct passages) were required. Records are now sent once per distinct
    passage and one witness covers identical passages; prompt states the
    exact count.
  - STUDY_AND_PARTICIPANT_COUNTS: AI said NOT_ASSESSED because the
    manuscript never states participant numbers (they exist as per-arm
    totals in the frozen evidence). Manuscript content gap, not fixed.
  Toolkit fixes (generic):
  - `web/R/qc_r40_ai.R`: a call the provider refused outright (HTTP 4xx
    except 408, e.g. 429 no credit) was locked forever as
    OUTCOME_UNKNOWN. Such a slot is now moved aside as `<step>.refused-*`
    (kept for audit) and the call may be sent again; the failure is
    reported as AI_REQUEST_REFUSED. Timeouts, lost connections and 5xx stay
    never-resent.
  - `web/adapter/r40_bound_preflight.R`: quote matching ignores whitespace
    and Markdown backslash escapes (words must still match exactly); shared
    `required_metrics` list drives both the prompt and the fact check;
    distinct statistical passages only.
  - `web/R/statistical_methods.R`: `web_stat_records_distinct()`;
    `web_stat_methods_witnesses()` requires a confirmed witness for every
    distinct passage. `web/R/manuscript_revision.R` sends distinct passages.
  Tests: `qc_r40_phase_c.R` new refusal/resend case PASS (the file still
  stops at the pre-existing pairwise Mock failure, unchanged);
  `r40_dossier.R` PASS (new section 9); `statistical_methods.R` PASS (new
  shared-passage case; harness also loads `required_metrics`);
  `manuscript_finalization.R` PASS; `manuscript_abstract_registration.R`
  PASS. Overlay hashes refreshed (`web/R/manuscript_revision.R`,
  `web/R/statistical_methods.R`). App restarted with paid R/40 OFF.
  Blocker: USD 12 cap reached in practice. Next valid task: PI decides on
  (a) adding participant numbers to the manuscript (from frozen evidence)
  and (b) a higher cap for one more R/40 run (about USD 1.8-2), then
  manuscript approval, Final QC and export. Updated 2026-12-06.
51. 2026-12-06 (later) — PI: add participant numbers; higher cap allowed only
  with an in-app cost notice answered "yes"; minimise cost.
  - New: billed Check manuscript returns a cost notice instead of starting
    (`web_r40_ai_cost_notice`, `web_r40_ai_project_spend` in
    `web/R/qc_r40_ai.R`; `confirmed="yes"` in `web_r40_full_start`,
    `web/R/identity.R`); dialog "This check uses paid AI" with
    "Yes, run the check" in `web/ui/manuscript.R`.
  - New: optional grant `service_tier="flex"` (half price, `web/bin/r40_authorize.R`
    accepts it); served-at-standard responses are recorded at double cost.
  - Abstract revisions (Entered by Claude (AI) on behalf of the PI): v421 used
    totals 1148/2605, rejected by the numeric check (not canonical facts);
    v423 (`1ef999ed26c4969e0f03d0c09cc7eec4`) uses frozen per-arm aggregates
    (RCT 569/579, observational 655/1950).
  - Paid runs (flex, each confirmed by the PI in chat at the in-app dialog):
    v421 USD 0.42 (numeric FAIL, step 2 blocked); v423 USD 0.64 (step 1 cache
    hit). Running total USD 12.73. v423 result: numeric PASS, semantic PASS;
    NOT_ASSESSED only STATISTICAL_METHODS_REPORTING (AI PASS with all 23
    witnesses but omitted `unsupported_claims`) and PAIRWISE_ADDITIONAL_ANALYSES
    (evidence quote taken from Methods records, not R/38 text), plus the three
    human steps.
  - Toolkit defect found, not yet fixed: R/40 builds the across-arm total
    participants fact only when exactly two arm-denominator columns exist;
    original/human_verified/final copies of the same columns block it.
  Tests: phase_c (new cost-notice and flex cases) PASS up to the pre-existing
  pairwise Mock failure; manuscript_finalization (--web and plain),
  r40_dossier, statistical_methods PASS. Overlay hash refreshed
  (`web/ui/manuscript.R`). App running with paid R/40 ON, timeout 1800 s.
  Next valid task: fix the denominator-copy defect and the two acceptance
  issues, then one confirmed flex check; then approval, Final QC, export.
  Updated 2026-12-06.
52. 2026-12-06 (final) — PI: fix the defects, then no further AI run; Claude
  reviews and gives the sign-off.
  - `web/adapter/r40_bound_preflight.R`: STATISTICAL_METHODS_REPORTING accepts
    an omitted `unsupported_claims` only when the reply's top-level `issues`
    list is present and empty; prompt now requires the field and requires
    every evidence_quote except METHODS_PROTOCOL to come from the frozen R/38
    results text.
  - Engine defect (provenance copies block the across-arm total): fixed and
    verified on real data (12 columns -> 2; totals 1148 and 2605), but NOT
    applied: `R/` is hash-pinned and the overlay forbids `R/` entries; a new
    engine ID would need a new release acceptance (`final_qc.R`). Patch kept
    in `docs/pending_engine_changes/` (diff + README) for the next engine
    release. `R/40_...R` restored (sha256 matches the manifest).
  - Review without AI (v423 saved answer + evidence): STATISTICAL_METHODS_REPORTING
    replay with the real `web_stat_methods_witnesses` = all 23 passages
    confirmed for all 67 records, top-level issues empty -> PASS under the
    fixed rule. PAIRWISE_ADDITIONAL_ANALYSES: every leave-one-out statement
    in v423 matches R/38 (Snel [7] 12.3%, I2 down to 75.4 pp; Zhou [12] 26.8%,
    84.8 pp = full I2; Pitta [9] 50.5%, 0 pp; Zhou RRT 55.1%; Zhou mortality
    59.9%, 69.2 pp; AF not performed, 2 trials). Claude's sign-off: v423
    content OK; the recorded R/40 status for those two rules stays
    NOT_ASSESSED until a check is run with the fixed code.
  Tests: statistical_methods (new omitted-field cases), r40_dossier,
  manuscript_finalization (--web and plain), manuscript_abstract_registration
  PASS; phase_c unchanged (pre-existing pairwise Mock failure). App restarted
  with paid R/40 OFF. Cost total USD 12.73.
  Next valid task: PI decides whether the app needs the R/40 record to read
  PASS (one confirmed flex check, about USD 0.6) before manuscript approval;
  then the three human steps, approval, Final QC and export. Updated 2026-12-06.
  Observation: after "Save plan" the version selector stayed on the evidence
  version instead of the new plan version (manual selection needed).
  Run status: extraction finalized (verified research data), RoB prepared,
  AI RoB proposals saved; RoB domain (41) and overall (7) judgements entered
  by Claude after reviewing each AI rationale (agreement; Snel pilot D5 note
  on early stopping).
  Observations (not fixed; architecture): each Human edit copies the full
  project (~38 MB) into a new version (snapshots 14 GB after ~250 versions);
  the evidence page re-renders all Step 2-4 panels per version, and the browser
  tab grew to 6 GB / very slow until reloaded.
  Re-done with the fix: rows reset, Step 3 re-saved with design-specific sets
  (RCT vs observational, Cochrane: not pooled together), synthesis plan saved
  (12 sets; quantitative: AKI RCT 4, AKI observational 3, stage-3 AKI RCT 3,
  RRT observational 3, mortality observational 3, AF RCT 3 incl. 1 without
  data), values re-entered and single-reviewer verified.
  Reference (metafor, RR, REML): AKI RCTs 0.60 (0.40-0.90) I2 75%; AKI
  observational 0.67 (0.43-1.05); stage 3 RCTs 1.37 (0.30-6.30); RRT obs 0.46
  (0.23-0.92); mortality obs 1.00 (0.41-2.47); AF RCTs 1.06 (0.86-1.29).
53. 2026-12-06 — Toolkit rework (PM: "fix all of them"; scope: web toolkit in
  `SRMA-Web-Platform_modify` only, no `R/`, no original repo, no paid AI).
  Plan: `docs/toolkit_rework_2026-12.md` (T7 → T1 → T3 → T4 → T6; T2/T5
  deferred, engine frozen). AI/API cost of this work: USD 0.
  - T7 COMPLETE. `Test-SRMA-Modify.ps1` (modify root) runs each web test with
    its runtime (app R 4.3.3 / scientific R 4.6.1) and env, logs to
    `local-data/modify/test-logs/<time>/` with `summary.csv`. phase_c pairwise
    Mock failure fixed in the test (DOCUMENT_STRUCTURE mock mirrors the Word
    check). Baseline `-All`: 47 PASS / 42 FAIL. The same suite on a scratch copy
    of the original repo: all 42 also FAIL there (legacy b1/b2/c1-c3 fixtures,
    operator-acceptance tests that need arguments, postgres); 6 tests fail
    only in the original (incl. phase_c). No regression from the modify work.
  - T1 COMPLETE. `web/R/manuscript.R`: Abstract and body sentences are built
    from recorded data; the advice/instruction sentences are gone.
    Search: databases in the canonical pre-deduplication records and month of
    the latest hash-verified raw export (`web_c2_9cd_search_record`);
    protocol-enabled sources that were not searched are named in Methods.
    PRISMA: counts from the R/35 audit (`web_c2_9cd_prisma_counts`,
    `web_c2_9cd_prisma_sentence`), only when every count is present and the
    included count equals the verified included studies. Participants by
    design (`web_c2_9b_participants`): frozen per-arm totals of the approved
    analysis with most studies per design; omitted unless one row per study,
    both arm totals, every study of the design covered and designs summing to
    the included count. Abstract Methods states the pooling model; quantitative
    Conclusions state the primary analysis finding and its GRADE certainty.
    Eligibility sentence from the PICO. Missing values: a marked
    `[AUTHOR REQUIRED: …]` field in the (revisable) Abstract; a factual
    statement in body Methods/Results, which cannot be revised in the app.
    Narrative Results: advice sentences removed; `web_c2_9b_results(legacy=TRUE)`
    keeps earlier archives reproducible. `web/adapter/manuscript.R` records
    `prisma_counts` and `figure_titles` in production QC; `web/R/qc_r40.R`
    rebuilds narrative Results from them and accepts the pre-T1 wording.
    Real-data dry run (SGLT2 source, no AI): "Of 222 records screened, 7 studies
    were included (Figure 1). Of these, four were randomized trials (569 … and
    579 …) and three were observational studies (655 … and 1950 …)" — same
    values as the verified v423 text; Methods "PubMed was searched; the last
    search was run in December 2026."
    New test `web/tests/manuscript_generator_text.R` (added to the standard
    set with `qc_r40_worker`). Standard set 8/8 PASS. Overlay hashes refreshed:
    `web/R/manuscript.R`, `web/adapter/manuscript.R`.
  - T3 COMPLETE (code and tests; screen check pending with T6).
    `web/config/r40_ai_models.json` (new, operator-edited): offered model
    snapshot, context, standard and flex prices (flex = PI-approved rates of
    item 51; standard = 2x). `web/R/qc_r40_ai.R`: `web_r40_ai_offers`, project
    budget record `r40-ai-budget/<project>/` (append-only, sha-checked, latest
    wins, capped by `SRMA_R40_MAX_PROJECT_BUDGET_USD`, default USD 50),
    `web_r40_ai_budget_state` enforced in `web_r40_ai_call` before the slot
    is created: billed + reserved maximum of unknown-outcome calls + this
    call's maximum must fit; LIVE needs a recorded budget; a corrupted record
    stops the call. `web_r40_ai_approve` records a 24-hour LIVE approval from
    the app (offered model and option only, configured prices; replaces an
    expired/revoked one, keeping model/option when a step already ran).
    Cost notice now carries budget, cap, outstanding and, without approval,
    the offers. `web/R/qc_r40_full.R`: the author's "yes" records the budget
    and approval, then starts only if the budget covers every remaining step;
    budget/approval states keep the job retryable. `web/R/identity.R`: start
    request accepts model, service_tier, budget_usd. `web/ui/manuscript.R`:
    one dialog (model, processing option with flex preselected, project
    budget, used so far, shortfall warning); hidden inputs never sent; a
    budget stop is explained in the check panel. The command-line grant
    script still works; LIVE now also needs a project budget.
    New test `web/tests/r40_ai_budget.R` (standard set). Updated
    `manuscript_finalization.R --web` mock to the new notice. Overlay hash
    refreshed: `web/ui/manuscript.R`.
    Full suite after T1 (run overlapped the T3 edits): 8 tests failed only
    from the stale overlay hash and in-progress edits; all 8 re-run PASS.
  - T4 COMPLETE (narrowed). Finding: both step prompts are fixed in R/40
    (engine, frozen): system text differs from the first token and the
    shared R/38 evidence sits in different positions, so a shared prefix
    between step 1 and step 2 is impossible without an engine change
    (added to the deferred engine list). Re-checks after a revision already
    keep a long unchanged prefix per step (policy, instructions, R/38
    evidence); the change makes the provider reuse it: `web_r40_ai_call`
    adds a stable `prompt_cache_key` (`srma-r40-` + hash of project and step;
    no personal data) and, from the approval, `prompt_cache_retention`.
    `web_r40_ai_payload` (new, testable) sends both; message content and
    order unchanged. `web/config/r40_ai_models.json`: gpt-5.5
    `prompt_cache_retention: 24h` (OpenAI prompt-caching guide, read
    2026-12-06: gpt-5.5 supports 24h, no cache-write charge; the guide does
    not say whether this combines with flex). Grant validation accepts only
    `in_memory`/`24h`; `web/bin/r40_authorize.R` accepts the optional field.
    Tests: `r40_ai_budget.R` T4 cases; standard set 9/9 PASS.
  - T6 COMPLETE. `web/ui/manuscript.R`: "Check manuscript" shows "Preparing
    the check... This can take about a minute." at once (client-side), and
    "Yes, run the check" disables itself and shows "Starting the check...".
    Pending cost question: `web/R/qc_r40_full.R` writes a marker
    `r40-ai-pending/<hash>.txt` when it asks and removes it on yes or on the
    new Cancel (`r40_cost_cancel` request in `web/R/identity.R`, authorized);
    `web_r40_status` reports `cost_pending`, and the page re-asks after a
    reload or reconnect. A failed status poll during a running job keeps the
    last status and keeps polling. The Revise editor refreshes when the
    section or its sha256 changes; the check panel redraws after a click.
    Cost wording separates "Billed so far" from the reserve of an earlier call
    that ended without a result.
    Tests: `manuscript_finalization.R --web` testServer block (preparing,
    restore once, cancel, failed poll, editor refresh). Standard set 9/9 PASS.
  - Screen check (running app, Version 423, no paid call; "Yes" never
    clicked): preparing state visible; dialog shows "This check: 2 AI
    step(s), at most USD 5.61. Billed so far for this project: USD 12.73. An
    earlier call ended without a result and may have been billed up to USD
    5.61"; after a page reload without answering, the question returned;
    Cancel removed the marker and re-enabled the button.
  - Full suite after T6: 47 PASS / 44 FAIL. The 42 baseline failures are
    unchanged; `inpage_approvals` and `low_priority` failed only because the
    run overlapped the last hash refresh, and both PASS on re-run. No
    regression. All 20 overlay hashes verified.
  - Open items: (a) the v423 R/40 check now shows 19 pending, because the
    web code fingerprint changed; a new check (about USD 0.6) needs PM
    approval. (b) One earlier call (2026-12-05 13:15, step
    `01_numeric_claim_mapping`) has no result and no error record; its USD
    5.61 reserve counts against the budget until resolved from the provider
    usage page. (c) T2, T5 and the step-order change for prompt caching need
    an engine release (deferred).
  Next valid task: PM review of the rework; then decide on the v423 re-check.
  Updated 2026-12-06.
  - 2026-12-08, v423 re-check (PM approved; run in the app, flex, GPT-5.5):
    billed USD 0.96 (step 1 USD 0.42, step 2 USD 0.54; cache hit 3,840
    tokens only). Result: 1 failed, 2 pending (PRISMA_SELECTION,
    REFERENCE_APPROVAL: author approvals), all others PASS including
    GRADE_APPROVAL and NUMERIC_CLAIMS. Failed: STUDY_AND_PARTICIPANT_COUNTS:
    the v423 Abstract said "569 participants assigned ... 579 to control",
    but these are analyzed arm totals (Li 2026: 178 randomized, 164
    analyzed). Wording came from an earlier manual revision, not the
    generator.
  - Fix A (PM approved): Abstract revised in the app to "569 participants
    analyzed in the SGLT2 inhibitor arms and 579 in the control arms ...
    (655 exposed and 1950 unexposed patients analyzed)", reason entered as
    "Entered by Claude (AI) on behalf of the PI". New Version 424 (edited)
    and 425 (Word). Numbers unchanged.
  - Fix B: `web_c2_9b_participants` (`web/R/manuscript.R`) now writes
    "participants analyzed in the intervention arms"; test
    `manuscript_generator_text.R` updated.
  - Fix C (found during Fix A): after "Save and generate Word" the notice
    said the new version was selected, but the version list stayed on the old
    version, because the shared list observer in `web/ui/app.R` reacts to
    `refresh()` and re-selects the browser's current version. `saved()` in
    `web/ui/manuscript.R` and `web/ui/analysis.R` now re-select the new
    version in `session$onFlushed` (the pattern `web/ui/evidence.R` uses).
    Not yet seen live (needs another save).
  - Tests: standard set 9/9 PASS; full suite 49 PASS / 42 FAIL, the same 42
    baseline failures, no regression. Overlay hashes refreshed.
  - Open: Version 425 needs a new R/40 check (about USD 1; PM approval
    required). The v423/v425 Abstract still has older generator sentences
    in Methods and Conclusions ("final executed search details require ...",
    "final author assessment is required"); a new AI draft would use the
    T1 sentences.
  Next valid task: PM decision on the v425 re-check. Updated 2026-12-08.
  - 2026-12-08 (later, PM approved): Abstract Methods and Conclusions
    placeholder sentences replaced in the app with factual sentences
    ("PubMed was searched; the last search was run in December 2026. Effect
    estimates (RR) were pooled using random-effects models (REML estimator;
    Knapp-Hartung confidence intervals)." / primary RCT result "not
    associated with a statistically significant difference ... (low
    certainty of evidence)"). Facts checked: PubMed export 223 records,
    downloaded 2026-12-04; RR 0.60 (0.30-1.21); GRADE low. New Version 426
    (edited) and 427 (Word). Fix C confirmed live: the version list moved to
    Version 427 by itself after saving.
  - v427 R/40 check (PM approved, flex): billed USD 0.98 (0.43 + 0.55).
    Result: 2 failed, 2 pending (PRISMA_SELECTION, REFERENCE_APPROVAL).
    STUDY_AND_PARTICIPANT_COUNTS now PASS.
    (1) CROSS_SECTION_SEMANTICS FAIL: the Abstract date conflicts with the
    body Methods "Information sources" sentence from the older generator
    ("final executed search dates and search strings require confirmation
    from the same-review canonical search record"). That body section is not
    editable in Revise; only a new draft (T1 generator) or an Abstract
    without the date removes the conflict.
    (2) METHODS_PROTOCOL FAIL: protocol plans 2 independent extractors; the
    manuscript discloses single-reviewer verification of all 40 records as a
    deviation. The same text PASSED in the v423 run, so the AI judgment is
    not stable on this item. Needs a PI decision (second-reviewer
    verification or protocol/limitation handling); not a wording fix.
  - Toolkit note: the R/40 AI verdict on an unchanged, disclosed deviation
    differed between two runs; consider treating a disclosed, recorded
    protocol deviation as reportable rather than FAIL (rule design; engine
    side, deferred).
  Next valid task: PM decisions on (1) and (2), then one more R/40 check
  (about USD 1). Updated 2026-12-08.
  - PM decisions 2026-12-08: (1) remove the search date from the Abstract
    (now "PubMed was searched."); done in the app, Version 428 (edited) and
    429 (Word). (2) Keep the disclosed single-reviewer extraction deviation
    as reported (PI decision, recorded in the revision reason).
  - PM rule: do not re-run the paid R/40 check after topic-specific
    manuscript fixes; re-run only when the universal toolkit itself changed.
    Version 429 was therefore not re-checked; its R/40 status shows pending.
    Not a toolkit defect: a new draft from the T1 generator writes the
    search date in both the Abstract and body Methods, so they agree.
  Next valid task: final author approval of Version 429 (PRISMA and
  reference approvals), per PM. Updated 2026-12-08.
  - Blocker found 2026-12-08: final author approval opens only when
    `manuscript_author_ready` is true, i.e. after the R/40 check passes
    (`web/ui/manuscript.R` line ~179). Version 429 has no check (19
    pending), and there is no PI waiver path for an accepted FAIL such as
    the disclosed single-reviewer extraction. Options given to PM: one paid
    re-check (about USD 1; METHODS_PROTOCOL may fail again), or a toolkit
    change adding a recorded PI acceptance for a disclosed deviation (then
    one re-check). PM chose to put approval ON HOLD.
  Next valid task: none until the PM resumes the approval decision.
  Updated 2026-12-08.

**UX-M #2 — Dashboard workflow map and next action: COMPLETE.**
- Defect: the map always showed "Studies" as current, and the next action
  stayed at "Search preparation", after analysis, manuscript, QC or export.
- Fix: `web_project_progress()` in `web/R/service.R` (returned by `web_view`
  as `progress`) computes the furthest valid stage. A stage counts only when
  it is bound to the current result of the stage before it, so newer verified
  evidence moves the review back to Analysis. Read-only; no gate, approval or
  scientific behavior changed.
- `web/ui/app.R`: map and next action use that progress
  (`srma_stage_step()`, `srma_workflow_classes()`); plain-language wording.
- `web/docs/approved-web-overlay.json`: hashes refreshed for `web/R/service.R`
  and `web/ui/app.R` only.
- New test `web/tests/dashboard_progress.R`: PASS (stage sequence, plan
  re-approval, imported review, invalidation, targets, real Shiny render).
- Regression vs pre-change baseline (R 4.3.3 `--vanilla`): identical.
  qc_researcher_review, qc_autolink, qc_workflow_integration PASS.
  b1_ui, b1_review_ui, b1_pipeline_ui, qc_researcher_review_rc1, c1_extended
  fail identically before and after (pre-existing; not caused by UX-M).

**UX-M #1 — Current review / version bar and readable version names: COMPLETE.**
- Defect: the review and version were shown only on the Dashboard; other
  pages gave no indication, saves silently switched the version, and versions
  were named only "Version N".
- `web/R/service.R`: `web_view` versions now carry `label`, built once by
  `web_version_label()`, e.g. "Version 12 · Study data ready · 2026-11-21"
  (stage from evidence/analysis/manuscript records or plan origin).
- `web/ui/app.R`, `web/ui/evidence.R`, `web/ui/manuscript.R`,
  `web/ui/analysis.R`: every version selector/label uses that `label`.
- `web/ui/app.R`: `srma_context_bar()` shows Review, Version and a Change
  button on every review work page (hidden on Dashboard and Settings). It
  does not poll; when a save moves to a new version it shows "Updated to your
  latest save".
- Overlay hashes refreshed for exactly the four changed pinned files
  (`service.R`, `app.R`, `ui/evidence.R`, `ui/manuscript.R`);
  `web/ui/analysis.R` is not hash-pinned.
- New test `web/tests/context_bar.R`: PASS. `dashboard_progress.R`: PASS.
  Regression (9 tests) identical to the pre-change baseline.

**UX-M #4 — Approvals on the page where the work is done: COMPLETE.**
- Defect (dead end): the Analysis page told users to approve the analysis
  plan under Human Review Required, while that page said such items "will be
  handled in their dedicated workflow screens" and only listed them in a
  table. No screen could approve an `analysis_plan` gate.
- `web/ui/analysis.R`: after loading a saved plan, an in-page "Approve plan /
  Reject plan" panel with a required reason, using the existing
  `decide_gate` request. Service validation (stage, current evidence,
  rationale) is unchanged; nothing is auto-approved.
- `web/ui/app.R`: `srma_approval_page()` / `srma_approval_name()` /
  `srma_approval_target()` map each approval to its page. Human Decisions now
  lists other approvals with an "Open" button to that page; the Dashboard's
  next action goes straight to the page where the pending approval is made.
- `web/ui/evidence.R`: wording now says to approve each stage on that page
  (its in-page approval already existed).
- Overlay hashes refreshed for `web/ui/app.R` and `web/ui/evidence.R`.
- New test `web/tests/inpage_approvals.R`: PASS. `dashboard_progress.R`,
  `context_bar.R`: PASS. Regression (9 tests) identical to the baseline.
- Not covered by an end-to-end test: approving a real analysis plan through
  the canonical scientific runtime (requires R 4.6.1; not available here).

**UX-M #5/#6 — Plain research wording; raw records folded away: COMPLETE.**
- About 140 UI sentences rewritten across `web/ui/app.R`, `evidence.R`,
  `analysis.R`, `manuscript.R`, `final_qc.R`, `synthesis_nav.R`,
  `download_center.R`, `narrative_source_review.R` (canonical, immutable,
  worker, gate, artifact, operator, lineage, checksum, R/xx script numbers
  removed). Scientific meaning kept, e.g. pooled analyses still require
  independent human verification of the numbers. Menu label "Results &
  Artifacts" is now "Results" (internal tab value unchanged).
- New shared helpers in `web/ui/app.R`: `srma_summary_list()`,
  `srma_details()`, `srma_json_details()`, `srma_format_number()`,
  `srma_version_name()`.
- JSON/hash displays replaced by readable summaries with a folded "Technical
  details" section: analysis plan, Final QC sources, release check, manuscript
  plan; PDF SHA-256 folded; job IDs no longer shown in status text.
- Analysis results table: readable labels (e.g. "Pooled effect", "Tau²",
  "P value"), display-only rounding to 3 decimals and "<0.001"; stored
  values unchanged. The constant "operator acceptance of the exact canonical
  runtime" line under every analysis warning list was removed.
- `web/tests/c1_extended.R`: four expected strings aligned with the new text
  (that test needs the canonical runtime and fails here before and after).
- New test `web/tests/plain_language.R` (wording scan + rendered summaries):
  PASS. All earlier UX-M tests PASS. Regression (9 tests) identical to the
  baseline. Overlay hashes refreshed for the changed pinned UI files only.
- Not covered: error messages raised by server code in `web/R/*.R` (e.g.
  validation messages) still contain some technical wording; the Final QC
  external-acceptance codes and Settings > Service Status are left for #7.

**UX-M #8 + #7 — Step-based pages, automatic loading, administrator info folded: COMPLETE.**
- Analysis (`web/ui/analysis.R`): five numbered steps (choose study data, set
  up plan, approve plan, run, review and approve results) with a banner naming
  the current step. Study data and the saved plan/result load automatically
  when the page opens or the version changes; "Reload" also refreshes the
  approval state. Input IDs and stored values (e.g. PRIMARY) are unchanged.
- Final check (`web/qc/runtime.R`, the page actually shown for Final QC):
  three step cards (check, review and approve, download); the Korean-labelled
  operator fold is now "Administrator tools". Its review cards are unchanged.
- Service Status (`web/ui/deployment.R`) and Downloads
  (`web/ui/download_center.R`): one plain sentence for researchers; database,
  sign-in, runtime and provider acceptance folded under "Administrator
  information".
- Shared UI components moved from `web/ui/app.R` to new
  `web/ui/components.R`, sourced once by `web/load.R`, so page modules,
  `web/qc/runtime.R` and tests use one definition (found when `qc_autolink`
  failed because runtime.R could not see `srma_step`).
- New test `web/tests/steps_admin.R`: PASS (also caught Reload not
  refreshing approval state; fixed). All earlier UX-M tests PASS.
  Regression (9 tests) identical to the baseline; `qc_researcher_review`
  output identical between original and copy. `c6_static.py`,
  `c7_static.py` PASS (`PYTHONUTF8=1`); `c4_static.py` fails in both copies
  (missing git base commit).
- Overlay hashes refreshed for `web/ui/app.R` only (other files changed here
  are not hash-pinned).
- Open decision: Final check texts are Korean (~210 strings in
  `web/qc/runtime.R`, `web/R/qc_confirmation.R`) while every other page is
  English. Needs a PM decision on the UI language.

**UX-M language — English-only UI: COMPLETE (PM decision 2026-11-30: option 1,
English, minimal wording, meta-analysis terminology).**
- About 180 Korean UI strings translated in `web/qc/runtime.R` and
  `web/R/qc_confirmation.R` (e.g. risk of bias, certainty of evidence
  (GRADE), PRISMA flow diagram, comparator, indirectness, eligibility for
  pooling, not reported). Concatenated fragments were rewritten for English
  word order (e.g. "Source PDF · p. 5").
- Kept on purpose: two regular expressions (runtime.R lines 1535, 1539) that
  match Korean wording inside AI findings; they read data, not UI.
- Saved review records are unaffected: item IDs are hashed from internal keys,
  not from display text.
- Tests aligned to the English text: `web/tests/qc_researcher_review.R` (6
  strings), `web/tests/qc_decision_package.R` (3). Both PASS, as in the
  original copy.
- `web/tests/plain_language.R` now also fails if Hangul appears in UI code.
- 18 QC/manuscript tests run side by side on the original and this copy:
  identical results. Regression (9 tests) identical to the baseline. All UX-M
  tests PASS. No hash-pinned file changed in this step.

**UX-M launcher for this copy: COMPLETE (outside `repo/`, not product code).**
- `SRMA-Web-Platform_modify/Start-SRMA-Modify.ps1`, `Stop-SRMA-Modify.ps1`
  and double-click wrappers `Start SRMA (modify).bat`,
  `Start SRMA (modify) with original data.bat`, `Stop SRMA (modify).bat`.
- Own data folder `SRMA-Web-Platform_modify/local-data/modify`; port 3839 or
  the next free one; automatic local sign-in (development mode, loopback);
  Worker and App hidden with logs in `local-data/modify/logs`; R 4.6.1
  scientific runtime and pdftotext set when present.
- Prepares the database once before App and Worker start (first run showed
  both creating the same tables at once). Stop ends the whole process tree
  (first run left an orphaned R child).
- Optional one-time copy of the original `local-data/ux-v1.0.1`: refuses if
  the original database is in use or the copy already has data; never writes
  to the original.
- Verified: fresh start, page served on 3839, empty error logs, double-start
  refused, stop leaves no App/Worker R processes. The copy-original-data path
  was not executed (it copies the user's real data; left to the user).

**UX-M low-priority items: COMPLETE.**
- Hidden tabs "Project Overview", "Workflow Progress", "Current Action" and
  their four outputs removed from `web/ui/app.R` (unreachable). The
  `input$run` handler stays, commented, because `web/tests/run.R` and
  `web/tests/b1_security.R` test submit/CSRF through it. `web/tests/b1_ui.R`
  now asserts the tabs are absent.
- Wizard: one vocabulary. New review strip "1. Research question / 2. Toolkit
  drafts the plan / 3. You approve the plan / 4. Protocol registration"; the
  edit form ends with "Check & save" ("Saving creates a new version, and the
  review plan needs approval again") instead of "Review & create".
- Archive: type ARCHIVE (any case); messages say "archived". Server messages
  in `web/R/service.R` say "archiving/archived"; the internal API token
  "DELETE" and the audit event name are unchanged.
- Notices: errors from failed requests are red; other messages are neutral
  (were all orange). `output$notice` stays text; colour is sent separately.
- Security & Audit table: stored text is HTML-escaped (was rendered raw) and
  columns are named Time, Action, User, Item, Details.
- Wording scan in `web/tests/plain_language.R` now uses the R parser; it
  found and this step fixed 13 more strings in `web/ui/app.R`,
  `web/qc/runtime.R`, `web/ui/deployment.R` that the line regex had missed.
- New test `web/tests/low_priority.R`: PASS. All UX-M tests PASS.
  Regression identical to the baseline; 12 related tests identical between
  original and copy. Overlay hashes refreshed for `web/ui/app.R` and
  `web/R/service.R`.
- Observed, pre-existing (same in the original): right after archiving, the
  "Review archived" notice can be replaced by "This project is not
  accessible." while the page switches to the next review. Seen in the test
  harness; needs a browser check with the launcher.

**UX-M manuscript download fix (2026-12-01): COMPLETE.**
- Symptom: Manuscript page, Version 49 ("Manuscript for approval"):
  Generate failed at once (full red bar) and Download Editable DOCX stayed
  disabled.
- Cause (data, not code): the launcher's `-CopyOriginalData` used
  `robocopy /XD logs`, which skipped all 97 nested `logs` folders
  (`snapshots/*/results/logs`, `jobs/*/logs`). `web_c2_view` then failed on a
  missing `agent_screening_decisions.csv`, and the page silently showed the
  generic "Select a finalized Evidence Version…" message.
- Fixed: the 97 folders were copied from the original data (only added,
  nothing overwritten; original untouched). `Start-SRMA-Modify.ps1` now
  skips only the top-level `logs`. Version 49 opens with its DOCX (checked
  by calling `web_c2_view` directly; browser check pending).
- `web/ui/manuscript.R`: a saved manuscript version that cannot be opened
  now says so plainly ("This manuscript version could not be opened… ask
  your administrator…"); the detail goes to the App log. Other generic
  messages reworded without "Evidence Version"/"PLAN". A FAILED message is
  cleared when the version changes. Overlay hash refreshed.
- New test `web/tests/manuscript_load_problem.R`: PASS. `plain_language`,
  `context_bar`, `steps_admin`: PASS. `manuscript_revision` and `c2_ui` fail
  as at baseline (archive isolation; missing shiny under `--vanilla`).

**Next:** PM review of the modified UI in the browser (launcher above);
then decide what to carry back to the main repository.
**Previously next:** remaining low-priority items
(hidden tabs, wizard step mismatch, archive wording, audit-log HTML escape,
success/error notice colours) and the launcher with its own `SRMA_WEB_DATA`.
**Open items:** launcher that runs this copy with its own `SRMA_WEB_DATA`
(not yet created; do not start this copy against the original data folder);
pre-existing failures in the five tests above are not yet investigated.
No commit, push or tag.

Last updated 2026-12-01.

# 6.3.17 — GitHub RC Publication Complete

| Milestone | Status |
|---|---|
| Task 6.3.16 | ACCEPTED / CLOSED |
| Task 6.3.17 | GITHUB RC PUBLICATION COMPLETE |
| PR #1 | MERGED |
| RC1 | APPROVED FOR WINDOWS LOCAL EVALUATION |
| Universal Toolkit | RC FEATURE FREEZE |
| Production Deployment | NOT_VERIFIED |
| Individual Manuscript Submission | PROJECT-SPECIFIC |

The last completed task was the verified merge of
[PR #1](https://github.com/youngdo69/srma-web-platform/pull/1). The approved
integration commit `f57c98a455bb3fa6206363793bd25bd914babc52` is the second
parent of the normal merge commit
`f46be81c3382c198bc738728c82db1864348c967`, now the tip of the default branch
`web/block-c7`. Before and after the merge, the verified diff was 39 additions,
40 modifications, zero deletions and zero out-of-scope paths. The merged tree
matched the approved integration tree and retained the existing baseline files.
No GitHub CI check runs, commit status contexts or mandatory status checks were
present before the merge. Previously accepted tests were reused.

The [RC1 pre-release](https://github.com/youngdo69/srma-web-platform/releases/tag/v6.3.16-rc1)
and tag `v6.3.16-rc1` remain bound to the standalone snapshot
`a5b39b2fac14c6f3680abefb0613699076a58ea3`. Its downloaded ZIP matched the
approved SHA-256 `ef8219d65222e8247cc5b570303d47e774de60b3eba5ca3d800476a8922c276a`.
Existing Stable Tags are unchanged.

Windows local evaluation may proceed. Chrome manual acceptance and PostgreSQL
production acceptance remain NOT_VERIFIED. Live R/40, Scientific Validation
and Human Final Approval remain project-specific. Existing feature limits
remain documented in the release. No follow-up development task is scheduled.

Last updated 2026-11-25.

# 6.3.17 — Initial GitHub RC1 Publication Preflight

**Initial preflight stopped before staging.** On 2026-11-25,
the approved Windows local evaluation RC was confirmed at base
`51cd58d6c8d15516a4255ac9ec6c059bab93ad8a`. All 261 source files
matched the approved Source Manifest and the current working tree. All 268
ZIP members, the companion documents and the detached SHA-256 matched the
accepted package. The scoped ZIP inspection found no protected filenames or
credential-pattern hits.

**Remote verified.** GitHub repository `youngdo69/srma-web-platform` is
public. Push permission is present. GitHub reports `web/block-c7` as its
default branch. It and `main` both pointed to
`54d49d98e6949d466bae656f6c01818ef2676d76`. The approved base is 11 commits
ahead. The planned release branch, RC tag, pre-release and draft PR did not
exist at preflight.

**Blocker and next action.** Keeping the base tree would retain 292 paths
outside the approved source and supporting documents. The projected PR would
change 15 out-of-scope paths, including the excluded project status and
roadmap. Publishing only the approved ZIP paths on that ancestry would
remove 279 files from the PR target. The exact source bytes also include 93
line-ending-only differences against base Git blobs. Nothing was staged or
published during that initial preflight. PM Change Order 6.3.17-R1 then
authorized a standalone publication branch and a separate integration branch.

Last updated 2026-11-25.

# 6.3.16 — Universal Toolkit Release Candidate Finalization

**Task 6.3.16 — ACCEPTED / CLOSED.** The PM approved the existing
`srma-6.3.16-rc1` package for Windows local evaluation on 2026-11-25. The
current development status is **RC FEATURE FREEZE**. The last completed task
was the 6.3.16 source, functional, publication and safeguard audit and exact
archive verification. No reproducible P0 Universal Defect was found in the
audited scope.

**Candidate.** `srma-6.3.16-rc1` is based on
`51cd58d6c8d15516a4255ac9ec6c059bab93ad8a` on
`feature/rc28-25-9bcd-6-3-13`. The source manifest identifies the pre-existing
tracked and untracked changes included and excluded. Both existing stable tags
and the two lockfiles were preserved. The engine and development overlay
matched all 123 effective SHA-256 entries. No application source, scientific
calculation, approved evidence, DOCX, approval, or existing database was
modified by this task.

**Completed outputs.** `outputs/cache/srma-6.3.16-rc1/` contains the source ZIP,
detached SHA-256, exact-source and validation manifests, function acceptance
matrix, publication QC report, release notes, Windows guide and rebuild script.
All 268 archive members passed SHA-256 and CRC checks. Independent rebuild of
the extracted package was byte-identical. Archive SHA-256
`ef8219d65222e8247cc5b570303d47e774de60b3eba5ca3d800476a8922c276a`.

**Evidence reused and added.** The accepted 6.3.15 isolated Shiny E2E and scoped
security, QC and DOCX tests were reused without repeating them. The extracted
candidate passed pinned Web R 4.3.3 and Scientific R 4.6.1 probes, fresh SQLite
migration and quick check, an idle Worker iteration and loopback Shiny HTTP
startup. The development overlay was refused in production mode. Existing
Narrative-only Word evidence was reused. Desktop Microsoft Word visual checks
of generic Pairwise and Mixed samples passed for the reviewed layout. Native
combined Mixed Web auto-drafting remains outside the supported scope. Complex
inline, equation and citation editing remain limited.

| Acceptance | Result |
|---|---|
| Universal Software | CONDITIONAL PASS |
| Scientific integrity safeguards | PASS in the audited source and fixture scope |
| Manuscript publication QC | CONDITIONAL PASS for the checked source and Word samples |
| RC1 | APPROVED FOR WINDOWS LOCAL EVALUATION |
| Production Deployment | NOT_VERIFIED |
| Individual Manuscript Submission | PROJECT-SPECIFIC |

**Deferred and next action.** Windows local evaluation may proceed with the
frozen source snapshot, package, manifests and validation evidence. Chrome
manual user acceptance, PostgreSQL Production Acceptance, organization
authentication and operational restore remain NOT_VERIFIED. Live R/40 and
final manuscript approval follow each project's own scientific workflow and
submission gates. Missing scientific inputs remain with the affected project.
No further development task is scheduled. Future code changes require a
documented reproducible Universal Defect or explicit PM authorization. Stable
release, deployment, Commit, Push, tagging and replacement of approved
artifacts require separate PM authorization.

Last updated 2026-11-25.

# PM Governance Rule — 2026-11-24

The final PM Directive governing the separation of Universal Software
Development and Project-specific Scientific Validation is in effect in
`AGENTS.md` and `PROJECT_ROADMAP.md`. The governance update is complete. New
Toolkit code changes require a reproduced shared defect or an explicitly
PM-approved reusable feature requirement. Each proposal records the gap in the
existing implementation, cross-project applicability, minimum change, targeted
test with a project-neutral fixture, and expected AI, API, and validation costs.

**Universal Toolkit.** At the 6.3.15 Phase D checkpoint, Phase C isolated
E2E had passed. Outstanding Chrome, PostgreSQL, and R/40 operational checks
retain their recorded status. Use an eligible
project-neutral test environment and evidence that meets the same input and
approval contracts. Software Acceptance and Release Candidate approval depend
on software and operational evidence.

**Research projects.** Pending scientific inputs, R/40 results, and manuscript
approvals remain in each project's existing Web workflow and Human Decision
process. Actual manuscript submission gates retain their recorded status. The
researcher's decisions and source provenance govern project results.

# RC28.25.9BCD.6.3.15 Phase D — Operational Acceptance

### In progress — Desktop Word and request boundary verified

Universal Software E2E remains PASS on the accepted Phase C evidence. The full fixture and prior suites were not rerun. A disposable copy of the existing Shiny App responded over loopback and Chrome connected, but the Windows browser control stopped because it could not establish the active URL confidently. The Manuscript editing, approval, and download sequence was not completed in Chrome. No user manual result was supplied. Chrome Web Acceptance and PostgreSQL Acceptance remain NOT_VERIFIED. No dedicated PostgreSQL test database or local PostgreSQL server was available. The disposable Shiny listener was stopped after the checks.

Desktop Word Acceptance passed for the existing three-page Narrative-only fixture. Microsoft Word opened the exact Phase C approved download copy in editing mode. At 100 percent zoom, the structured abstract labels, unnumbered section headings, Statistical Analysis paragraphs, body citation and References, table columns within the page, and full Figure display were observed. Pairwise or Mixed rendering of statistical glyphs and confidence intervals was not exercised by this file. Complex equations, inline formatting changes, and citation changes remain outside the editor's supported scope.

The exact canonical R runtime probe passed. Read-only preflight of the three current frozen local manuscript candidates found exact registered DOCX hashes and zero approved files matching the native R/38 and R/39 dossier names. Missing approved Protocol, dossier and Statistical Methods inputs prevented native execution on the affected candidates. The approved narrative no-pooling route remained not applicable to quantitative checks. No eligible live source set was available for a complete deterministic execution or receipt. R/40 Operational Readiness and Live Scientific Validation remain NOT_VERIFIED, and final submission stays blocked for the inspected manuscripts. SQLite and WAL hashes matched before and after. No production approval, Scientific R calculation, provider request, commit, push, or tag change occurred.

Fixed the public `manuscript_revision_save` request contract. The UI's `section` field now reaches the existing validated revision handler. `web/tests/manuscript_revision_request.R` passed with a real authenticated isolated session and verified legacy requests and rejection of forged actor fields, invalid CSRF and invalid sessions. Universal Manuscript Finalization Acceptance remains NOT_VERIFIED. The remaining software checks cover Chrome on a disposable app, a dedicated PostgreSQL environment, and native R/40 execution in an eligible test environment. Live scientific validation follows each project's separate approval process. Last updated 2026-11-24.

# RC28.25.9BCD.6.3.15 Phase C — Manuscript Finalization Acceptance

### In progress — Isolated end-to-end acceptance passed

The Phase C fixture uses real Shiny server handlers, versioned SQLite snapshots, artifact storage, the Web Worker, the canonical Word renderer, and Final QC. The positive scenario loads frozen narrative Evidence and a previously approved original, edits Statistical Analysis, regenerates Word, binds a selective R/40 receipt to the revised Word, records the author and Final QC decisions, and downloads the exact approved bytes before the browser acknowledges the automatic version selection. The fixture exercises the production submission predicate with synthetic external acceptance records in a disposable store. The SQLite configuration alone remains ineligible for release. Scientific R calculations and provider calls are outside this fixture.

`web/tests/manuscript_acceptance.R` passed. It verified unchanged approved rule reuse, not-applicable pooled checks, and separate blocking for an unassessed or failed Methods check, wrong inputs, wrong Word checksum, wrong version, Mock receipt, missing author confirmation, failed Word generation, unsupported formatting or citation edits, and approved QC invalidation after a new revision. A registered quantitative execution produced Pairwise and Mixed Methods from the approved plan, execution metadata and hash-bound influence diagnostics. Conflicting model settings and mismatched registry data were rejected. The downloaded Word passed deterministic checks for structured Abstract labels, section order, table width, reference location, embedded figure SHA-256 and revised text. The test drove Shiny handlers and the actual download handler in the same session.

Phase C fixes the Shiny section initialization and approved download handoff, executes Final QC in the existing scientific runtime, and sizes Word tables and figures using document margins. The last completed task is isolated acceptance. Desktop visual Word review, Chrome, the live canonical Registry and actual PostgreSQL and provider acceptance are still separate from this result. Next, verify an eligible approved dossier and deployment under the existing acceptance policy. No live evidence, production database, scientific calculation, tag, commit or push was changed. Last updated: 2026-11-24.

# RC28.25.9BCD.6.3.15 Phase B — Manuscript Finalization and Initial R/40

### In progress — Phase B implementation verified with isolated manuscripts

New Word generation registers a canonical render source consisting of frozen Markdown, the citation map, a section and paragraph index, and separate table data and figure checksums. The same R/41 renderer produces the review DOCX from that source on a new manuscript version without provider calls. The Manuscript screen supports plain-prose revisions to eligible sections, comparison, and the existing automatic download handoff. Legacy archives without the render source retain the supported Statistical Analysis edit route. Editing complex inline formatting, equations, citation numbering, or complete structured Methods is outside the current editor scope. Scientific analysis changes continue through the existing Analysis approval workflow.

The existing R/40 Worker now runs an initial or full revision inspection when an eligible manuscript has no compatible approved baseline. The Worker verifies and stages the approved R/38 and R/39 inputs in a private attempt directory. For revisions it checks the original citation-token correspondence, stages the exact revised Markdown and derived token view, and preserves the registered original files. Compatible Methods-only revisions can reuse unaffected approved checks. Other revisions with wider dependencies use the full native route. Word structure and text are checked against the exact archive, with the approved scientific R runtime available when Web R lacks XML support. Required gaps and unavailable authorization remain NOT_ASSESSED. The existing operator approval, cost limits and receipt journal control semantic checks. The final author decision and Submission Gate remain separate and version-bound.

Targeted `web/tests/manuscript_finalization.R` passed. It used the shared Word renderer for figure, table and bibliography preservation, invoked the pinned R/40 with no prior approval and zero provider dispatch, exercised both R/40 semantic steps with a mock authorization, verified that a mock receipt cannot clear submission, and checked Worker status persistence. `--web` passed Shiny section comparison, starting first validation, showing author approval after the readiness change, and the approved DOCX handoff. Last completed work is this isolated targeted validation. Live publication acceptance still needs an eligible real dossier, all applicable R/40 checks, and the existing Human approval and submission checks. No real study data, approved archives, scientific scripts, dependency locks, database schema, or tags were changed. No paid AI, pipeline run, Commit or Push. Last updated: 2026-11-23.

# RC28.25.9BCD.6.3.15 — Universal Manuscript Revision and Selective R/40

### In progress — Statistical Analysis revision and review DOCX verified in isolation

The existing Manuscript screen now compares the original and proposed Statistical Analysis wording, records the revision type and reason, and saves an immutable draft with reviewer, parent version and section checksums. Word generation uses the existing Worker and produces a separate review artifact. Its acceptance automatically binds the new download on the same screen. The revision verifies the registered Markdown, Word file and citation map. It changes only the matching plain Word paragraphs and verifies preservation of the remaining Word package and document body. Changing the scientific analysis leads to the existing Analysis workflow.

The revised archive links to the original R/39 dossier and unchanged R/38 inputs. Rules that can reuse an explicitly approved compatible result are scoped to the unchanged archive inputs. The selective Worker uses the existing R/40 authorization and cost journal for new semantic checks. Missing supported numeric context, incomplete evidence or unavailable approved baseline results remain NOT_ASSESSED and block submission. Each revised archive requires its own final author decision. No real manuscript, approved evidence, scientific engine, database schema or existing release tag was changed.

Targeted `web/tests/manuscript_revision.R` passed with temporary SQLite versioning and audit, duplicate/stale requests, simulated Worker acceptance, same-screen Shiny download binding, a mock R/40 authorization and model-mismatch result, and submission blocking. `--word` passed with a real Word document on scientific R, including source preservation, unchanged table/figure/reference content and failure on a wrong parent hash. Web overlay SHA-256, pinned manifest and R parse checks passed. Live selective R/40 and publication acceptance remain unverified. Archives with unsupported Methods formatting, changed citations, missing approved baseline, or unverified new numeric assertions remain outside the successfully verified route. Next, validate an eligible approved original dossier and a revision in the authorized native environment. No paid AI, full pipeline, Commit or Push. Last updated: 2026-11-23.

# RC28.25.9BCD.6.3.14 — R/40 Source Binding and Submission Gate

### Publication-grade Statistical Methods — In progress, core integration verified offline

The Web manuscript workflow now collects Statistical Methods from the matching approved protocol, frozen synthesis, and approved R/27 executions. It checks the recorded measure, model, variance estimator, inference, weights, heterogeneity, software and output provenance. Narrative and pooled methods use separate records. Diagnostic prose requires recorded execution. The existing Methods editor saves wording in a new manuscript plan version, while the existing Analysis workflow remains the route for scientific changes. Protocol settings with no verified implementation or execution remain pending. The optional AI Methods action uses the existing provider flow and bounded source records.

The R/40 input contract and Worker require statistical provenance and an exact-manuscript semantic check. Missing evidence, incomplete witnesses, and conflicting analysis metadata prevent final approval. No legacy receipt can bypass the new required checks. Targeted `web/tests/statistical_methods.R` passed using generic narrative, pairwise and mixed fixtures and a local mock response for the real Worker bridge parser. The changed Web overlay hashes matched. No live AI, real R/40 run, analysis rerun, scientific data write, Commit or Push was performed. Version 47 retains its prior blocked status.

The supported protocol input is `protocol.statistical_methods`. Narrative methods require an approved non-pooling rationale, comparison method and `PRESERVE_UNREPORTED` handling. Pairwise methods require group-specific effect direction and reference group, `AVAILABLE_VERIFIED_INPUTS` handling, and a recorded two-sided significance threshold. Mixed synthesis also needs the allocation criteria. Reported-effect direction needs matching execution rows. Optional diagnostics need hash-bound outputs. Existing archives without sufficient provenance remain `NOT_ASSESSED`. The native R/39 contract still requires a newly bound dossier when an already archived DOCX changes. Selective re-rendering and partial native R/40 replay after an archived Methods revision remain unimplemented. Next, verify an independently approved, complete dossier through native Worker execution under the existing authorization policy. Last updated 2026-11-23.

### Phase D P5-UX RC1 — Hotfix accepted, project review with the researcher

The first desktop acceptance found that the study-card builder discarded the scope and PDF references from saved PICO QC and put the same excerpt on every study card. The opinion record could also copy that excerpt into its source candidates. Version 47 had zero dispositions. Cards now separate checksum-verified study and outcome rows from unstructured notes. Existing QC excerpts require a matching study scope, applicable outcome ID, registered PDF path and SHA-256. The same server-side binding identifies saved opinions and guards creation of an Evidence revision. An unverified study source allows deferral only. Existing approvals remain in their canonical workflows. The reused-approval details resolve the exact signed-in project's immutable decision snapshots.

The PM accepted the mapping fix and its isolated tests. The focused RC1 fixture and read-only Version 47 review verified separate study evidence, protected decision writes, source and DOCX checksums, QC 20/BLOCKED, zero dispositions, pending manuscript author approval, Selection 32 and Harmonization 35, and SQLite `quick_check` using a read transaction. The original Evidence 40, DOCX, approvals and saved QC were preserved. No AI call, pipeline execution, Commit or Push.

The local app on port 3838 was started before the RC1 files changed. The RC1 Shiny preview on port 8876 loaded the corrected modules and read the registered Version 47 evidence through a read-only SQLite connection. No manual Chrome result has been recorded. Automated E2E remains NOT_VERIFIED.

The PM ended development and repeat validation centered on individual studies, pages, and outcomes. The accepted generic RC1 implementation and isolated test evidence are retained. The remaining project-specific review belongs to the researcher and does not queue Toolkit development. The next Toolkit change requires a shared architectural cause and a project-neutral fixture. Advancement to Human Scientific Approval remains subject to the previously requested manual result. Version 47 submission remains BLOCKED pending scientific decisions and required R/40 checks. Last updated: 2026-11-23.

### Phase D P5-UX — In progress, integration verified and desktop-browser check pending

Final QC now presents a Researcher Review & Approval dashboard with progress, reused approvals, unresolved checks and submission status. Version 47 returns nine review cards, including one source-bound card for each of its two studies. Study Selection 32 and Outcome Harmonization 35 are reused. The cards provide previous/next navigation, versioned evidence and PDF page links, private drafts, a submission preview, and saved decision history. An approval opinion does not change the Canonical approval. Protocol, registration and other formal evidence decisions use the existing gates.

The authenticated server stores drafts separately and binds a submitted opinion to the current project, manuscript, Evidence Version, reviewer, source, prior decision, revision, rationale, and attachment checksum. Stale forms, repeated submissions and outdated correction selections are checked. A study correction uses the existing new-Evidence-Version workflow and requires independent verification. Final manuscript approval revalidates scientific readiness inside the write transaction. Its gate, audit event and new manuscript version commit together. This change does not alter the scientific engine, calculation rules or database schema.

The new targeted suite `web/tests/qc_researcher_review.R` passed, including Shiny reactions, draft separation, modified and deferred opinions, authority and evidence checks, cross-reviewer conflicts, draft correction handoff, author approval and rollback on late verification or import failure. A running loopback Shiny fixture also passed the WebSocket input and persistence flow, including a session reconnect, PDF delivery, the submission preview and saved opinions. Desktop Chrome verification remains pending because the browser access host was unavailable and the native browser switched to user input during navigation. The last completed verification is the running Shiny fixture and the live read-only scope check.

The read-only Version 47 check found zero decision records and 18 required NOT_ASSESSED checks. Final submission and author approval remain blocked. Existing QC 20, Evidence, DOCX and SQLite/WAL hashes were preserved. No new worker job, native dossier, AI call, Commit or Push. The current verification status and next action are recorded in the RC1 entry above. Actual Protocol and registration evidence, outcome and comparator decisions, applicable RoB and GRADE, PRISMA and remaining citation judgments are still pending. Last updated: 2026-11-23.

### Phase D P5-H — Technical work accepted, researcher approval stage

The PM accepted the P5 technical work and verification. The next action belongs to the principal investigator in Version 47 Final QC. Review the Protocol, registration, primary endpoint relationship and search evidence first, then outcome and study eligibility, RoB and GRADE, and the remaining PRISMA and citation decisions. Existing decision routes and approved sources continue to apply.

Scientific decisions are pending and Version 47 submission remains blocked. A genuine decision triggers versioned recording and reassessment of the affected sources and QC through the existing R/38, R/39 and R/40 workflow. Preserve Study Selection 32 and Harmonization 35 if a new Canonical Version is needed. Final manuscript approval follows completion of the required scientific validation. Resume work and report only after at least one genuine decision is finalized or a concrete defect is found in the approval workflow. Last updated: 2026-11-22.

### Phase D P5 — In progress, awaiting research decisions in Version 47 Final QC

The current read-only check found zero new Human Confirmation records and the manuscript author gate still pending. Version 47 remains the latest version. The approved Selection 32, Harmonization 35 and six frozen study results in Evidence 40 are available for reuse. The Version 7 screening definition, frozen PICO and search settings, approved PubMed execution, current Narrative plan, and PROSPERO draft and in-progress record remain in their original scopes. The approved complete Protocol, dated amendment history, completed PROSPERO registration evidence and approval of the full executed search remain pending. The frozen configuration contains one primary field naming multiple endpoints and four secondary entries. The endpoint definition and priority require the researcher’s decision.

A targeted read of the relevant pages in the two existing hash-verified PDFs clarified the outstanding outcome question. Shimoda 2025 reports a two-year competing-risk comparison of T-TEER with isolated surgical tricuspid repair. Its reintervention outcome includes post-index surgical repair, replacement or transcatheter repair, including concomitant procedures. The paper reports an sdHR of 8.03 (95% CI 2.87–22.48) and 35 patients reintervened overall (physical PDF pp. 2–4, 7). Compatibility with the planned definition and arm-specific extraction remain pending. Wilde 2023 compares TEER with a mixed minimally invasive surgical group that includes replacement. The saved search and targeted page review did not locate a reintervention result. Reporting status and comparator eligibility still require judgment. The prior count of six confirmed outcomes and the Human-finalized versions were preserved.

Two-source study-design and ROBINS-I candidates are available in the P3 package. Final RoB domain judgments and applicable outcome-specific GRADE decisions are pending. The PRISMA flow already reconciles with two selected studies and its formal approval remains pending. The reference evidence for 35 base, 49 expanded and 25 cited records is reusable, including both selected studies. Only the remaining citation selection and relevance review is open. The researcher can continue in Version 47 Final QC using the existing review routes.

The P4 rule IDs, causes and statuses were confirmed current: 3 native PASS, 0 FAIL, 18 required NOT_ASSESSED, 6 NOT_APPLICABLE. The 18 still group as Protocol 3, Scientific Evidence 6, Reporting 6, Human Approval 1 and AI Execution 2. The nine prior Web checks remain separate evidence. The required input contract is not ready, R/38 was not generated, R/39 reuse remains unverified against the native contract, R/40 is not complete or registered, and Version 47 submission remains blocked. The last completed technical task is P4. Next: wait for the genuine decisions, record them in their existing gates, and reassess only the affected sources and rules. Preserve Selection 32 if an eligibility change requires a new Canonical Version. No source-code change, repeated PASS tests, pipeline run, new AI call, Commit or Push. QC 20, DOCX, frozen Evidence and SQLite/WAL hashes were preserved. Last updated: 2026-11-22.

### Phase D P4 — Human decision workflow verified in isolation; scientific approval pending

Verified the Version 47 Final QC context and its existing Human Decision Package against the live database in read-only mode. There are no new Human Confirmation entries, and the manuscript author gate is pending. Selection 32, Harmonization 35, the six frozen study results, the prior scope-limited search authorization and the P3 evidence remain available. Formal PRISMA approval and citation selection remain pending. Full Protocol and amendment evidence, completed registration, complete search approval, primary reintervention/comparator disposition and applicable final RoB/GRADE remain outstanding.

The Web contract now binds complete Protocol configuration review and registration to their separate existing gates and exact configuration bytes. The Version 2 in-progress registration cannot clear the submission requirement. Correction proofs require the original append-only record, the matching source/version and PDF excerpt, and an independently verified row in the current Evidence. A later disposition or replacement of the same correction invalidates that correction's proof while keeping unrelated approval records. The full R/40 receipt remains tied to its exact contract. Revising a finalized scientific result still uses normal canonical versioning.

Targeted `web/tests/qc_p4_decision_lineage.R` and the live read-only readiness check passed. The live Native R/40 matrix has 3 PASS, 0 FAIL, 18 required NOT_ASSESSED and 6 NOT_APPLICABLE. The 18 blockers are grouped by Protocol 3, scientific evidence 6, reporting 6, Human approval 1 and AI execution 2. The nine historical Web receipts remain separate from the formal native Registry. No dossier or native receipt was registered. R/38 is blocked by missing approved inputs. R/39 remains a reuse candidate pending the native contract, and there is no new R/39 budget authorization. R/40 inspection can precede final author approval when scientific input is ready. Version 47 final submission is still blocked.

The rule-level causes, owners and release conditions are in `outputs/cache/phase-d-p4-version47-20261122/version47-r40-blocking-matrix.csv` (SHA-256 `9c0d6ad5be5fd7e1627e64ebb1c7c22f63bf43451e81f3d9514e78349f7fa6fd`). The live snapshot is `version47-readiness.json` in the same directory (SHA-256 `ef3309996438482f03b7faede8dfac256d9d8cbd7e8870a92f07c0f7ec5633d9`). Next: collect and bind authentic Protocol, registration and search evidence, resolve the outstanding primary endpoint and comparator decisions, finalize applicable RoB/GRADE, and conclude PRISMA/citation review before reassessing native dossier readiness. Existing frozen Evidence, DOCX, QC 20, SQLite/WAL and approval history were preserved. No paid AI call, engine job, Registry write, Commit or Push. Last updated: 2026-11-22.

### Phase D P3 — Human Decision Package ready, evidence finalization in progress

Final QC for Version 47 now presents the Protocol and registration review, the outstanding Primary Outcome and mixed-comparator questions, RoB and GRADE, and the remaining PRISMA and citation decisions together. It uses the existing decision history and links into the existing configuration, Evidence and manuscript review screens. PRISMA judgment can be recorded independently in the existing confirmation history. Formal approval still follows the flow artifacts' Registry state. GRADE requires real outcome-specific evidence and approval under the existing source contract.

P3 deliverables are in `outputs/cache/phase-d-p3-version47-20261122/`. `version47-human-decision-package.md` (SHA-256 `bf1f46ec097a5de9e3d9293330e8dae844a91a4c7ca185966d4d1b815011d0d1`) records the decisions for the principal investigator. `version47-source-manifest.json` (SHA-256 `90bf8f55871aba6befd2ac4955a6d014dc320f59f7bec0d7f859b579534b7b47`) binds the sources, approval history, Protocol draft, candidates, P2 receipts and observed gate state. The two registered Evidence 40 PDFs were read after checksum verification (10 and 3 physical pages). One contains reintervention evidence and the other had no matching outcome in the searched text. Both have source-backed candidates for confirming study design and selecting the applicable RoB tool. Study Selection 32, Harmonization 35, two selected studies and six finalized outcome records remain unchanged. PRISMA reports two included studies and remains unreviewed. The reference counts describe different sets: 35 in the frozen base, 49 in the expansion and 25 cited. Both included studies are linked. Version 7 screening definition and Version 2 search authorization were reused in their approved scopes. The complete Protocol, amendment trail, aligned search approval and registration completion evidence remain missing. The PROSPERO record was still in progress.

Targeted `web/tests/qc_decision_package.R` and the read-only Version 47 package verification passed. Checks covered scoped registration evidence, draft/approval separation, deduplication, existing PRISMA decision persistence in a temporary directory, package rendering, exact input hashes and submission denial. The nine P2 deterministic Web results were linked as historical receipts without replaying checks. The P2 executable digest was reproduced from the pre-P3 sources; the current UI changes alter the full Web digest. The current native matrix has three required input checks passing, 18 required checks not assessed, six inapplicable pooled checks and no failed checks. No exact-scope approved native receipt is registered. Existing QC 20 and its BLOCKED result, DOCX, frozen Evidence and SQLite/WAL were unchanged. No new AI calls, engine job, Registry writes, Commit or Push.

Next: obtain the actual complete Protocol and registration proof with the search history, resolve the primary reintervention and comparator scope, finalize applicable RoB/GRADE records and complete the outstanding PRISMA and citation judgments. R/38 remains blocked and no dossier was produced. Keep the Version 46 R/39 reuse candidate pending the native contract, then reassess the need for separate authorization. The Human Decision Package is ready. Actual native R/40 validation and Version 47 final submission are still blocked. Last updated: 2026-11-22.

### Phase D P2 — Source recovery partial, Version 47 submission blocked

Validated ten exact Version 46 Web job artifacts against the producer, source and content binding for the Version 47 draft. The database retains the Version 47 manuscript review as pending. Evidence 40, Human-finalized Selection 32 and Harmonization 35 remain intact. The six frozen narrative study-level rows were independently matched to the selected records and original registered PDF hashes. The verified search execution, original manuscript, citation mapping and 49-record archived library remain usable in their existing scope. The current map cites 25 records and covers both included studies. Five historical Web text checkpoints matched the exact source, references, historical R/39 digest and default-model cache key. That record does not establish the historical number of provider calls or a native R/39 production job.

Recovered the native R/35 source registry, exclusion summary and flow PDF in an isolated R 4.6.1 workspace using the exact nine Evidence 40 inputs and the existing Human-finalized selection reconciler. The regenerated flow audit is byte-for-byte identical to the Version 46 archive. The local export also contains the six verified narrative input rows. These recovery copies have no new source version, approval or Registry entry. Their hashes, original/staged input hashes, the gap matrix and validation receipts are recorded in `outputs/cache/phase-d-p2-version47-20261122/version47-recovery-and-qc.json`. The producer accepted no new registration or author decision.

Targeted checks passed. The four historical Web checks were run once against rehashed current inputs to create a current receipt since no checksum-bound prior Worker artifact was registered. Five supplemental checks passed for archived Methods replay, PRISMA selection integrity, included-study citation coverage, exact embedded figure bytes and the six study-result rows in Word. The ruled native R/40 checks still have `NOT_ASSESSED` items. Negative tests rejected incomplete producer provenance, a changed source fingerprint and tampered staged Markdown. Native R/39 `--preflight` on copies of the real Web archive stopped at the six missing native R/38 inputs. The actual bound R/40 Worker preflight found no ready native input and the live submission gate remains blocked.

Next: bind the original full approved Protocol and actual registration evidence, address the unresolved primary outcome and the applicable final RoB/GRADE records, approve the verified PRISMA and remaining citation judgments, then register eligible outputs and continue author review. The confirmed narrative plan has no pooled run, with final Protocol-level applicability still pending. No native R/38 or R/39 dossier was created. Native R/39 has seven baseline model steps plus conditional repair/retry; defer the execution decision and its cost contract until exact approved inputs exist and reuse has been ruled out. Existing QC 20, Evidence, Version 46/47 archives, SQLite/WAL and approvals were preserved. No source-code change, Registry write, new AI call, Commit or Push. Last updated: 2026-11-22.

### Phase D P1-R — Compatibility verified, Version 47 input recovery in progress

R/38 2.2 adds a version-bound source intake for Narrative-only and Mixed synthesis while retaining the legacy quantitative requirements. It requires the approved Protocol, selected studies, harmonized outcomes, approved search/PRISMA, applicable final R/37 RoB and applicable certainty evidence. Narrative rows must match exact frozen Human reviews. Only the pooled-statistics requirement becomes `NOT_APPLICABLE` for a verified no-pooling protocol and synthesis plan. Mixed still requires the approved R/27 files, effect/CI/heterogeneity values and quantitative aggregate files for its executed groups. The new source contract writes its approvals, source version references and hashes in a fresh staging directory. R/39 `--preflight` verifies all six frozen R/38 files and stops before writing, checking credentials, contacting PubMed, or calling a provider. A previously undefined CSV helper in native R/39 was replaced with its existing `readr` dependency. The scientific source manifest and Web overlay base digest were updated. Historical engine, source and approval records were preserved.

Targeted `tests/r38_r39_input_contract.R` passed on R 4.6.1. It covered positive Narrative-only and R/39 preflight, required Protocol/RoB/study-result rejection, quantitative regression, both branches of Mixed, and rejection of a replaced frozen input. A separate read-only Version 46–47 check verified source, Evidence 40, final selection/harmonization, archived content, reference and manifest hashes. Version 46 is the production PLAN and its Web Markdown, citation map and DOCX are exact parents of the Version 47 draft. Their registry status remains `UNREVIEWED`. Native R/38/R/39 dossiers remain `NOT_ASSESSED` and the live submission gate rejects incomplete inputs. Whole-manifest and overlay verification passed in an isolated registry. Original Evidence, DOCX, SQLite/WAL and the 20 non-PASS findings were unchanged.

Next: bind the approved full Protocol and registration evidence under the existing Human Gate, recover applicable approved RoB/assessment sources and stage the exact dossier inputs. Use the non-billable R/39 preflight before requesting any native generation authorization. Native generation has seven baseline model stages with conditional repair and transport retries. The model/rate and spend ceiling require separate PM approval. No actual dossier was generated or approved. No pipeline, provider, Commit or Push ran against Version 47. R/40 actual validation remains incomplete. Version 47 submission remains `BLOCKED`. Last updated: 2026-11-22.

### Phase D P1 — Source audit complete, input recovery blocked

The read-only Version 47 audit checked 47 version manifests, 253 registered artifacts and 47 project-scoped job workspaces. Evidence 40 continues to bind Human-finalized Study Selection 32 and Outcome Harmonization 35. The selected configuration matches the Version 7 screening approval at SHA-256 `0ba4fb5d08078050befb0a815d55b741762caa6eced3fb6a811220cf13d4728b`. It contains eligibility and search settings, one primary and four secondary outcome labels, the RoB 2 and ROBINS-I methods and the GRADE framework. The available configuration and registry supplied no approved full Protocol, amendment record or approved protocol-level analysis plan. The confirmed Evidence 40 synthesis plan is narrative only. The Version 2 gate rationales recorded registration in progress for search generation and retrieval. The approved Version 2 PubMed execution and the hash-verified PROSPERO draft remain reusable within their scope. Actual registration completion and an exact registry record were not established.

No registered or retained exact-path canonical R/38 or R/39 dossier was found. The Version 46 Web archive used by Version 47 passed hash verification, including the archived Markdown, citation map and Word file. That job exports Web manuscript artifacts. The pinned R/40 contract requires four canonical R/38 and six R/39 files. The pinned R/38 producer declares quantitative execution/results and final RoB files as readiness inputs even for this confirmed narrative-only case. The native R/39 producer requires the frozen R/38 package and would run paid drafting steps. There was no safe in-scope producer invocation or approved replacement to register. Next: the research owner supplies the original approved Protocol, applicable amendments and real registration evidence through the existing Human Gate. The scientific-engine owner identifies an approved narrative-compatible dossier producer or recovers the exact approved native dossiers. Any new paid drafting requires separate PM authorization and versioned output.

Targeted read-only source and integrity checks passed. The original 20 non-PASS QC findings, `BLOCKED` decision, Evidence, DOCX and SQLite/WAL were preserved. Phase C software acceptance is unchanged. Actual full R/40 validation remains incomplete and Version 47 submission remains blocked. No code change, dossier generation, pipeline execution, AI call, commit or push was made. Last updated: 2026-11-22.

### Phase C — In progress

**Software implementation COMPLETE for the requested Mock-verified scope. Version 47 R/40 VALIDATION remains INCOMPLETE and SUBMISSION remains BLOCKED.** The last completed task was the Phase C Worker and final submission integration. Delivered `qc_r40_ai.R`, `qc_r40_execute.R`, the operator authorization command, the pinned-engine bridge, and the scoped Final QC and Human Confirmation integration.

The bound Worker can inspect a frozen draft before author approval. It retains verified deterministic findings even when the native dossier or model steps are unavailable. With the corresponding approved source artifacts, it executes the pinned R/40 code, stores rule-level results and evidence fingerprints, and passes eligible verified results to the existing submission gate. An approval-only manuscript version can reuse its parent's result and saved Scientific QC after exact frozen content, source, Word, gate and policy checks. The final gate still requires author approval and the applicable scientific approvals.

Phase C adds scoped operator cost authorization, revocation, durable reservations, provider identity, observed token usage and cost calculated at approved rates. Completed model responses survive Worker retries. An uncertain dispatch is retained for operator reconciliation. A missing grant, changed input or lost lease cannot authorize a call. Paid transport remains disabled without separate operator enablement and authorization. PubMed checks can replay an exact approved R/39 XML archive without an external request. Narrative-only, Pairwise and Mixed use different rule requirements and evidence. Mixed requires independent narrative and pooled witnesses.

Version 47 acceptance remains blocked. This phase ran the newly available draft inspection against copies of the archived input files, without registering work in the live database. Lineage, citation integrity, DOCX integrity and narrative numeric replay passed. The bound full Protocol and R/38 and R/39 dossiers are still unavailable. The Human Confirmation view points to the missing PRISMA and reference approvals using the earlier verified sources. No paid call was authorized. The original QC 20, BLOCKED status, Evidence, DOCX and SQLite/WAL hashes were preserved. Next: existing scientific and manuscript approvals, canonical dossier registration and separately authorized production acceptance. No Git commit or push.

Targeted `web/tests/qc_r40_phase_c.R` PASS on Web R 4.3.3 with the pinned R/40 engine exercised under R 4.6.1 using synthetic inputs and a Mock provider. Verified all three synthesis routes, PubMed XML replay, rejection of unsupported Mixed quotes, deterministic failure before provider dispatch, grant and cap controls, usage and cost records, revocation, uncertain requests, interrupted-worker replay, durable result reading, and unchanged author-approval lineage. Mock receipts are excluded from the final gate. Earlier PASS suites, production AI and the complete pipeline were not run. The original scientific engine, dependency lock, Web database schema and adapter overlay check passed.

Last updated: 2026-11-22.

### Phase B — In progress

Added an Advanced-only Worker inspection for an exactly bound, current author-approved manuscript. It reuses the accepted Web deterministic checks. The pinned R/40 preflight stages the approved configuration and rehashed registered dossier files in an isolated attempt. Registered R/27 summaries and study effects can also be staged when the approved results and producing jobs identify exact, noncolliding files. The subprocess blocks both provider transports. The rule matrix records applicability, scientific result, execution and source independently. Full receipt reuse requires the exact source, approval, QC-policy, engine and ruleset fingerprint, plus hash-verified evidence for every outstanding required check. Worker execution alone leaves full R/40 validation pending. Existing Human Confirmation, affected-output regeneration, DOCX download and final review retain their existing paths.

Version 47 read-only acceptance: Evidence 40 is intact and binds the approved Study Selection from Version 32 and Outcome Harmonization from Version 35. The finalized narrative plan makes pooling inapplicable. The screening definition approval carries from Version 7. Version 2 has historical protocol-registration gate approvals for the same configuration hash, but the bound configuration contains neither a full protocol nor registration fields. The registry has a verified PROSPERO draft and no exact approved registration source. The Version 47 manuscript review is pending. No R/38, R/39 or R/40 artifact was found in this project’s registry or in the project-version manifests searched for the declared dossiers. PRISMA matches the two finalized studies and remains `UNREVIEWED`. The 35-reference library passes integrity checks and remains `HUMAN_SELECTION_REQUIRED`. The original 20 non-PASS Scientific QC findings, blocked gate, approved Evidence, DOCX and SQLite/WAL were preserved.

Targeted verification passed in `web/tests/qc_r40_phase_b.R`. It covered evidence applicability, receipt reuse, source and ruleset invalidation, the submission block, R/27 input identity, isolated Worker execution and a zero-call retry. A synthetic dossier ran the pinned R/40 script on R 4.6.1 and generated its native fact registry before the first semantic request was blocked. This fixture does not establish canonical runtime acceptance for Version 47. Earlier PASS suites were not repeated.

Status: **Implementation PARTIAL / R/40 validation NOT COMPLETE / Version 47 submission BLOCKED.** Next: bind or produce the exact R/38 and R/39 dossiers after the existing scientific and manuscript approvals, supply the locked scientific runtime to the Worker, and establish an enforceable per-scope cost authorization and persistent provider checkpoint before enabling semantic calls. Pairwise has targeted R/27 input coverage and still needs end-to-end acceptance. Mixed synthesis selects both rule sets and stays pending on the combined checks. No provider jobs ran for Version 47. No Git commit or push.

Last updated: 2026-11-22.

### Step 0 and Step 1 handoff

The Web follow-up is **In progress**. Step 0 audit and Step 1 source binding are implemented. The deterministic Worker, version-scoped approvals, Human Confirmation and existing Final QC gate were already implemented and verified. Before this change the standalone receipt lacked an explicit binding to the complete input and approval set. A full CLI execution route remains absent and depends on verified R/38 and R/39 dossiers and governed provider execution.

The Final QC submission path now derives the ten declared inputs from the pinned R/40 script and requires matching approved R/38 and R/39 artifact bytes, registered version and producer job provenance, approved Protocol, exact study-selection and required harmonization decisions, approved analysis or documented no-pooling rationale, author review, and pinned QC policy. The full receipt must match this input digest. The 6.3.13 deterministic route and historical receipts remain available. Implementation, full R/40 validation and submission eligibility are reported independently.

Focused `web/tests/qc_r40_input_contract.R` and read-only Version 47 checks passed. Version 47 has Evidence Version 40 with verified study selection and outcome harmonization. Its approved narrative plan makes pooled analysis inapplicable. The full Protocol, manuscript approval, R/38 and R/39 dossiers, and standalone receipt are pending. Its original 20 non-PASS findings and submission `BLOCKED` result remain in force. No AI or scientific jobs ran and the hashes of original approved evidence, DOCX and SQLite/WAL remained unchanged.

Next work is to supply the missing approved inputs and establish the explicit authorization and cost controls for any full R/40 semantic execution. Full R/40 validation and Version 47 submission acceptance remain open.

Last updated: 2026-11-22.

# RC28.25.9BCD.6.3.13 — Scientific Verification and Human Confirmation

The scoped Web follow-up on `feature/rc28-25-9bcd-6-3-13` from `51cd58d6c8d15516a4255ac9ec6c059bab93ad8a` remains **In progress**. The latest validated work covers read-only PDF verification and a new Evidence draft with downstream lineage tracking.

Completed outputs: `web/R/qc_confirmation.R`, authenticated dispatch in `web/R/identity.R`, module loading in `web/load.R`, Final QC controls in `web/qc/runtime.R`, and targeted fixtures in `web/tests/qc_confirmation.R`. The four decisions append review records scoped to the manuscript, evidence, saved QC result and reviewer. The recorded impact identifies which existing source workflows need to rerun. A decision leaves Canonical Evidence and the final submission gate intact.

Verification: controlled PDF page and numeric boundary checks, cross-scope rejection, four disposition types and history integrity PASS. Read-only Version 47 inspection linked both primary candidates to exact PDFs; neither candidate had a uniquely parseable page location. The isolated Shiny session exercised authenticated loading, CSRF rejection, defer and history display with the stored BLOCKED report unchanged. No AI or scientific pipeline jobs ran.

The existing operator Poppler dependency was restored for the pinned Web R verification session. Both registered Version 47 primary-study PDFs resolved inside the approved snapshot and matched their SHA-256 records. Extracted text from 10 and 3 physical pages yielded primary-outcome candidates on pages 1, 3, 4 and 6 in the first PDF and pages 1 and 2 in the second. There were no separately registered supplementary PDFs. Candidate text and physical page references preserve the source without attributing ambiguous event counts or denominators to a group.

An authenticated Modify can put the reviewer’s note and selected source excerpt into a new unverified version through the existing Evidence editor. The save checks the current parent under the existing transaction. Advanced tracks affected Outcome, Analysis, Tables, Figures and Manuscript and shows only Worker jobs linked to descendant Evidence in the same project. A completed Worker job does not confer approval. The pending Confirm, proposed correction and defer records do not create Evidence versions. Focused PDF and in-memory SQLite draft/Worker fixtures passed. The live read-only check preserved 20 original non-PASS QC findings, the BLOCKED decision, selected Evidence, PDFs, DOCX and SQLite/WAL checksums. No AI or scientific pipeline jobs ran.

Workflow integration extends the page-level comparison to explicitly named cohorts, time points and count pairs. Repeated counts, multiple time points and values across layout columns require review. Source matches are distinct from independent evidence verification.

Adaptive QC now reads the bound configuration, approved screening definition, Human synthesis decisions, and registered exact-version analyses. Its separate applicability record selects outcome-level narrative or canonical pairwise checks, applicable reporting guidelines, and the RoB tool required by the verified study design. The existing pairwise validator covers binary and continuous outcomes and supported reported estimates, including HR for time-to-event. The native RoB route covers individually randomized trials and nonrandomized comparative intervention studies. PRISMA 2020 flow evidence and a subset of SWiM coverage can be checked from frozen sources, with full checklist compliance kept pending. Methods outside these capabilities include original and reconstructed IPD, NMA, diagnostic and prognostic synthesis, other advanced methods, and the cluster/crossover RoB variants. Detection does not confer a scientific result. Exact-version R/40 import remains the supported proof route. The isolated adaptive and gate fixtures passed, and read-only inspection of Version 47 retained its original 20 non-PASS findings and submission block.

After independent verification and the existing exact analysis-plan approval, a correction-linked plan can queue the canonical analysis, table and figure job. Only plans containing the affected row qualify. A completed job is checksum-checked and registered as a new result for Human review. The existing deterministic Word builder can queue from approved sections using matching approved quantitative sources. Worker registration recovers completed follow-up jobs and keeps queue, execution, result registration and scientific approval distinct. The Web-only overlay hashes cover the changed evidence and submit modules. Focused offline fixtures verified affected-row scope, idempotent queueing, guarded Word eligibility, and the separate approval states. The frozen scientific engine manifest and overlay validation passed.

The next step for Version 47 is independent verification of primary-result definition, time point, events/denominators and cohorts, plus mixed-comparator and RoB decisions. Applicable registration/search provenance, GRADE, PRISMA and reference approvals remain pending. Its narrative production builder can call the AI provider. Standalone R/40 requires provider semantic QC, has no approved Worker action, and exact-version R/40 proof is an input to Final QC. Automatic narrative production and standalone R/40 dispatch remain pending, and submission is still blocked. The live read-only audit left Version 47 unapproved for follow-up and preserved its original QC report, Evidence, DOCX and SQLite/WAL. No jobs, AI calls, Git commit or push were made against the live project.

Independent R/40 integration is partial. The new deterministic Worker action reuses current author-approved manuscript inputs and the existing Web inspection routines, including exact archived narrative Results reconstruction from the frozen study values. It publishes an unreviewed subset receipt with independent registration, execution and verification states. An approved standalone receipt is reused only after checking registry approval, file hash and exact project, Evidence, Manuscript, DOCX and frozen Analysis scope. Final QC still requires standalone proof where applicable. The full CLI needs the frozen R/38 and R/39 dossiers and two credentialed model steps, including numerical claim mapping. Implement a separate authorized, enforceably budgeted route before enabling full execution. The Web R library also lacks optional `xml2` for full pairwise DOCX XML inspection. The new isolated Worker regression and engine/overlay checks passed. Version 47 remained read-only and blocked before any job could be registered.

PM accepted the existing adaptive QC coverage for the 6.3.13 code handoff. The closing change requires matching protocol approval before configuration can select a review domain, planned synthesis, or protocol-only R/40 requirement. An explicit unapproved R/40 requirement blocks submission pending protocol approval. An approved method that lacks its required validator remains NOT_ASSESSED and blocks submission. The focused protocol-requirement regression and Git diff check passed. Previously passing suites were not repeated. The approved code scope is ready for PM commit authorization. Full R/40 execution and Version 47 scientific submission remain pending. No commit or push was made.

Last updated: 2026-11-21.

# RC28.25.9BCD.6.3.12 — Scientific QC Evidence Recovery

Current phase: scoped Web follow-up on `feature/rc28-25-9bcd-6-3-12` from `srma-web-rc28.25.9bcd.6.3.11-stable`. Status: local implementation verified, PM review pending. Version 47 scientific submission remains blocked.

Last completed: reconnected the exact-configuration screening approval, scoped PubMed execution proof, frozen database imports, and hash-verified PROSPERO draft. The search execution authorization is separate from artifact review. A draft supplies no registration approval. The bound primary outcome inventory contains two candidate rows pending review and zero matching human-verified rows.

Outputs: `web/qc/runtime.R` and `web/tests/qc_primary_inventory.R`. Targeted offline tests and read-only Version 47 recovery passed, including mismatched search hash and wrong project/version rejection. Existing 20 QC findings, BLOCKED, DOCX, evidence snapshots and SQLite remain protected. No AI calls, pipeline execution, commit, push or tag.

Next: PM review. Research decisions pending include mixed comparator applicability, primary outcome source review and RoB adjudication. Verify the remaining search documentation, registration, applicable GRADE, exact-version R/40, and actual PRISMA/reference approval before submission. Production release and broader testing remain deferred.

Last updated: 2026-11-21.

# RC28.25.9BCD.6.3.11 — Canonical Evidence Auto-Linker and Final QC review

Current phase: scoped Web Final QC follow-up on `feature/rc28-25-9bcd-6-3-11`, based on the verified `srma-web-rc28.25.9bcd.6.3.10-stable` tag.

Status: In progress. The audit fixes separate evidence integrity from approval and connect required, exact-version Scientific QC to submission. Acceptance of the live Version 47 manuscript remains blocked on scientific evidence and decisions.

UI stabilization and release verification: the user confirmed the Version 47 saved QC and submission block, collapsed Advanced menu, and existing DOCX download in the corrected browser instance. Read-only verification matched both Windows junction targets to the approved Canonical data store and confirmed that the out-of-root smoke aliases remain rejected. The original Version 47 and Evidence manifests and registered DOCX checksum matched. The pinned Web R 4.3.3 lock omits the optional diagnostic xml2 dependency. The focused diagnostic test showed download integrity PASS and XML NOT_ASSESSED. A separate read-only XML check with the scientific lock's R 4.6.1 and xml2 1.6.0 parsed the exact stored DOCX and rejected malformed XML. Existing browser PASS checks and the pipeline were not rerun. No AI calls. Stable code tagging is separate from Version 47 scientific submission approval.

Completed outputs: approval provenance and submission checks in `web/qc/runtime.R`, integration in `web/R/final_qc.R` and `web/R/final_qc_checks.R`, the existing archived narrative author-review entry in `web/R/manuscript.R` with its Web-only overlay checksum, and focused fixtures in `web/tests/qc_autolink.R`. Existing repository policy and the scoped roadmap remain in effect.

Validation: pinned Web R 4.3.3 parse, offline approval inheritance, cross-project/version rejection, applicability and gate regressions PASS. Read-only Version 47 inspection matched the 20 original non-PASS findings and BLOCKED result to the historical digest, verified DOCX and frozen Human Evidence, and observed submission blocking for integrity-verified but unapproved PRISMA and references and the missing mandatory science. The archived narrative author-review input reached the write boundary under a test double. SQLite and WAL hashes matched before and after. No AI calls or pipeline runs.

Research decisions and sources pending: mixed-comparator applicability, approved RoB, verification of the missing primary outcome, protocol/registration and search provenance, applicable certainty assessment, exact-version R/40, and actual PRISMA/reference approval. Existing DOCX download remains available.

Current next task: resolve the required scientific and approval items, then verify the production submission path on the accepted manuscript. Production acceptance and release are deferred.

Last updated: 2026-11-21.

# WEB-017 Production Release / Final Integration — 2026-09-30

Status: COMPLETE — final integrated Web source ready for transfer.
Completed: production-mode fail-closed preflight; exact-code/lock external acceptance binding and protected acceptance import; loopback-only production Shiny boundary; TLS/organization reverse-proxy example; production environment example; production checklist; operations runbook; final integrated source documentation.
Scientific source/locks: unchanged by WEB-015–017; canonical scientific engine was not broadly rerun.
Validation: WEB-015/016/017 targeted static contracts PASS; SQLite auth-audit immutability probe PASS; final `git diff --check` PASS; no canonical scientific source or dependency-lock changes in WEB-015–017.
Production operation: actual PostgreSQL/canonical-runtime acceptance remains an operator-environment action and production startup remains fail-closed until those exact-code acceptance records are imported. Individual review final-package release still requires its own current Human-approved Final QC.
Final delivery: complete integrated source ZIP plus self-contained Git bundle; intermediate deltas are not required for the user to assemble the final source.
Next: no further planned WEB task; operator deployment/acceptance only.

# WEB-016 Beta Deployment / production-environment integration — 2026-09-30

Status: COMPLETE (code/integration boundary; real operator environment acceptance remains external).
Completed: fail-closed beta startup; PostgreSQL requirement; trusted organization-authentication proxy; persistent storage/schema preflight; proxy-user provisioning; health/preflight commands; systemd examples; user-facing Service Status. `SRMA_WEB_MODE=production` remains explicitly blocked until WEB-017.
Scientific source/locks: unchanged and not retested.
Validation: `python3 web/tests/c6_static.py` PASS; `git diff --check` PASS.
External acceptance: actual PostgreSQL/reverse-proxy/canonical-runtime acceptance remains operator-environment work.
Next: WEB-017 Production Release / Final Integration.

# WEB-015 Security & Audit — 2026-09-30

Status: COMPLETE (Web-only targeted validation).
Completed: user-facing Security & Audit panel; sanitized project audit export; append-only authentication audit events; sign-out-all; download auditing; secret redaction; immutable auth-audit triggers.
Scientific source/locks: unchanged; no canonical scientific rerun.
Validation: `python3 web/tests/c5_static.py` PASS; `git diff --check` PASS.
Next: WEB-016 Beta Deployment / production-environment integration.

# C4 / WEB-014 implementation checkpoint — 2026-09-29

C4 / WEB-014 implementation complete in the Chat PM/implementation environment on branch `web/block-c4`, based directly on approved C3 `255932c68ced6cfd3416e96dea1b9c79e26db8ff`. Scope: user-friendly Download Center, immutable release manifest/package record, authoritative WEB-013 release gating, current/historical output presentation, authorized individual downloads and release-package construction. No scientific engine calculations or prior broad R suites were repeated; canonical scientific source and dependency locks are unchanged.

User-facing behavior: reviewed individual outputs remain available even while final-package creation is blocked; historical versions are clearly labeled; mandatory operating-environment blockers are shown in plain language; optional provider checks are separated. Production `SRMA_FINAL_PACKAGE.zip` creation requires exact current WEB-013 `RELEASE_ELIGIBLE=TRUE` and is rechecked immediately before package publication.

Focused validation: `web/tests/c4_static.py` PASS; final `git diff --check` and delivery integrity are performed once at packaging. Runtime Shiny/R smoke was not repeated in this Chat container because no R executable is installed and the user explicitly prioritized Web UX over repeated canonical R validation. External gates remain authoritative and unchanged.

Next: PM delivery review, then WEB-015 Security & Audit. WEB-015/016/017 not implemented in this task.

# C3 final implementation checkpoint — 2026-09-29

C3 / WEB-013 IMPLEMENTATION COMPLETE. Phase: authorized Web Platform C3, ready for PM/Reviewer review. Last completed: recovered Final-QC integration, targeted positive/negative tests, Human Gate, UI, immutable-state and upstream invalidation verification. Existing C3 recovered at dee5b6e; partial work protected in 85479f0; positive integration/code-binding checkpoint dfbc408. Canonical baseline remains C2 153b8fb236a6084cb5c64489aa0a66a60efc23cc.

Outputs: immutable QCVersion and exact-version Human Final-QC Gate; deterministic canonical audit; release eligibility with external gates; user/operator/recovery docs; web/evidence/c3; C3-001 development delta and PM report prepared by the finalization workflow. Target HEAD and packaging integrity are recorded in the external manifest/report after this commit, not self-referentially here.

Final local positive manuscript/QC/Human path PASS; required faults blocked; failed QC cannot be waived; immutable decisions and independent-process persistence PASS; new manuscript/analysis/evidence invalidates eligibility with history intact. Four shared regressions rerun, three unchanged prior C3 B1 pipeline regressions reused; affected B2/C1/C2 exercised through actual canonical development pipeline. Initial test fixture and wrong SQLite invocation failures are retained and explained, not counted as final PASS. Scientific 98-file source manifest and both locks unchanged. No known remaining local WEB-013 implementation defects.

SCIENTIFIC RELEASE QC ACCEPTANCE PENDING — CANONICAL RUNTIME AND MANDATORY EXTERNAL ACCEPTANCE. Development R 4.3.3/SQLite and cached genuine reference metadata do not establish R 4.6.1 locked, live-provider or PostgreSQL acceptance. RELEASE_ELIGIBLE remains FALSE. Carry-forward gates: POSTGRESQL_EXTERNAL_ACCEPTANCE_PENDING; CREDENTIALED_ACCEPTANCE_PENDING; CANONICAL_RUNTIME_ACCEPTANCE_PENDING; CREDENTIALED_AI_ACCEPTANCE_PENDING; CREDENTIALED_MANUSCRIPT_ACCEPTANCE_PENDING. Actual manuscript claim support, Methods/protocol and visual review still require explicit Human decisions.

Next: PM/Reviewer acceptance and separately provisioned external acceptance only. No Human decision blocks local implementation completion. Deferred: WEB-014/Download Center, production release, push/merge/tag/deployment. Prior checkouts preserved.

# C3 starting checkpoint — 2026-09-27

In progress: WEB-013 Final QC. Clean isolated checkout at approved C2 153b8fb. Last complete: C2. Next: canonical QC integration, immutable decision/Human queue/release gates, targeted tests. All five external gates remain pending; no WEB-014 or deployment.

# C2 final implementation checkpoint — 2026-09-27

Status: C2 / WEB-012 IMPLEMENTATION COMPLETE, ready for PM/Reviewer acceptance. Isolated web/block-c2 from approved C1 045ce28. Immutable ManuscriptVersion, source/reference/artifact binding, explicit plan and author-review gates, manual sections and credential-gated AI boundary, protected canonical numerical insertion, citation/pre-check, editable canonical Word generation and authenticated UI/downloads implemented. Actual development E2E, stale-job/edit/version rejection, Human approval/non-inheritance, upstream evidence/analysis invalidation, security, syntax, source protection and seven affected regressions PASS. PROJECT_STATUS updated; canonical source and both dependency locks unchanged.

Last completed: final targeted C2 replay and four-page DOCX visual inspection. Outputs: web/docs/C2_*.md, web/evidence/c2, C2-001 incremental delivery and separate PM report. Next: PM review and external acceptance before WEB-013; no WEB-013/014 or release packaging started. No known remaining local C2 implementation defect. Limitations: deterministic checks do not replace semantic Human review; development canonical figures carry upstream rendering warnings; automatic canonical prose remains English. No private fixture/database/runtime tree delivered.

POSTGRESQL_EXTERNAL_ACCEPTANCE_PENDING; CREDENTIALED_ACCEPTANCE_PENDING; CANONICAL_RUNTIME_ACCEPTANCE_PENDING; CREDENTIALED_AI_ACCEPTANCE_PENDING; CREDENTIALED_MANUSCRIPT_ACCEPTANCE_PENDING. Local R4.3.3/SQLite/cached real reference tests are not exact R4.6.1/provider acceptance. None for WEB-012 implementation completion (Human decisions). No push/merge/tag/deployment.

# C2 starting checkpoint — 2026-09-27

In progress: WEB-012 Manuscript Builder. Isolated srma-c2/web/block-c2 starts clean at approved C1 045ce28. Canonical audit completed; implementation next. Prior C1 is unchanged. PostgreSQL, credentials, canonical runtime and AI/manuscript provider acceptance remain external pending. WEB-013/014 and deployment deferred.

# C1 final checkpoint — 2026-09-27

Status: C1 / WEB-011 IMPLEMENTATION COMPLETE; ready for PM/Reviewer acceptance before WEB-012. Baseline approved B2 17edbfd. Final code/test checkpoints 0a53db5 / 1240f3f. Source and locks unchanged; previous checkouts protected. Final E2E/security/UI/numeric consistency/durability and affected regressions PASS. No known remaining local implementation defect. Next: PM review and operator acceptance only; do not begin WEB-012. Outputs: web/docs/C1_*.md, web/evidence/c1, C1-001 incremental delivery and separate PM report.

CANONICAL SCIENTIFIC ACCEPTANCE PENDING: exact R4.6.1 and locked packages unavailable locally. POSTGRESQL_EXTERNAL_ACCEPTANCE_PENDING; CREDENTIALED_ACCEPTANCE_PENDING; CANONICAL_RUNTIME_ACCEPTANCE_PENDING; CREDENTIALED_AI_ACCEPTANCE_PENDING. No push/merge/tag/deployment. No Human methodological decision needed for implementation completion.

# C1 integration checkpoint — 2026-09-27

WEB-011 integration and targeted tests PASS in development R4.3.3/SQLite. Implemented immutable AnalysisVersion, explicit analysis_plan/analysis_results gates, canonical R27/R28/R28B/R33 orchestration, canonical numeric registry, PDF/CSV/XLSX consistency, authenticated UI/downloads, primary/linked sensitivity, stale-evidence rejection and audit. Source/locks unchanged. Final fresh E2E, security/UI, source/syntax checks and seven affected B1/common regressions PASS; B2 extended regression PASS. Sealed closed SQLite state independently reopened with integrity OK and persisted invalidation event. Existing scratch WAL sidecars made reused test paths unreliable; no production workaround or database dump is delivered.

Last completed: final integration/self-review. Next: local commits and C1-001 incremental package/PM report. No known remaining local implementation defect. Four external gates remain pending, including exact R4.6.1/metafor5.0-1 scientific acceptance. WEB-012 and deployment remain out of scope.

# C1 starting checkpoint — 2026-09-27

In progress: WEB-011. Clean isolated srma-c1/web/block-c1 verified at approved B2 17edbfd; all 40 B2 after-hashes PASS. Last completed: approved B2. Next: analysis lineage, explicit plan/result gates, canonical statistics/figures/tables, targeted regression. Exact R4.6.1 unavailable in bounded probe; development R4.3.3 only. All four external gates remain pending. No canonical scientific source/lock changes planned; WEB-012 deferred.

# B2 v1.1 final implementation checkpoint — 2026-09-27

Status: B2 IMPLEMENTATION COMPLETE; ready for PM review before WEB-011. Baseline fb303704, new isolated srma-b2-v11 / web/block-b2; selectively reviewed salvage, all previous checkouts unchanged. WEB-009 screening/fulltext/explicit immutable inclusion and WEB-010 schema-driven extraction/independent verification/canonical RoB/analysis-ready evidence implemented. Final canonical manual E2E, B2 security/revision/AI-negative/Shiny tests and seven affected B1/state/contract regressions PASS. All scientific source and both locks unchanged; 98 manifest hashes PASS. No known remaining local implementation defect.

Last completed: B2 UI/security/canonical integration and self-review. Evidence: web/evidence/b2; contracts/user guide/operator acceptance: web/docs/B2_*.md. Next: PM/Reviewer review; no WEB-011 work authorized in this mission. Deferred gates: POSTGRESQL_EXTERNAL_ACCEPTANCE_PENDING; CREDENTIALED_ACCEPTANCE_PENDING; CANONICAL_RUNTIME_ACCEPTANCE_PENDING; CREDENTIALED_AI_ACCEPTANCE_PENDING. Real provider and R4.6.1/PostgreSQL tests not executed. No models/figures/manuscript, push/merge/tag/deployment. No Human decision required for B2 implementation completion.

# B2 v1.1 review/security checkpoint — 2026-09-27

PASS: canonical manual E2E including PDF registry, independent extraction verification and both RoB instruments; targeted access/upload/version/revision/credential-negative tests; actual Shiny Human decision save. Added field provenance and downstream invalidation, retained production scientific-runtime gate. Source unchanged. Remaining: AI review UX/operator script, uncertainty guard, affected B1 regression and final self-review.

# B2 v1.1 adoption checkpoint — 2026-09-27

In progress: reviewed selective port into new srma-b2-v11 from approved fb303704. Last complete: B1 acceptance. Existing B2 work protected; current source is undergoing fresh targeted validation. Next: fix review findings, canonical manual E2E, UI/security tests. External PostgreSQL, credentialed B1/B2 AI and canonical runtime acceptance pending. No WEB-011.

# B1 isolated candidate re-verification — 2026-09-27

Candidate checkout: /workspace/scratch/284d178eb86f/srma-b1-canonical-candidate; branch web/b1-acceptance. Restored recovery bundle baseline, verified all 64 before-hashes, applied complete delta and verified all 64 after-hashes. Full tree matched 636e730; restored preserved B1 candidate 2bbe205, with identical tested implementation. This documentation-only checkpoint records fresh syntax/diff and five targeted B1 regressions, all PASS. Scientific manifest 98/98; 97 non-lock files unchanged; 79 existing lock records plus 27 additions. Both protected Block A and existing checkout with B2 work remain byte-for-byte unchanged. No B2 implementation performed in this mission. Evidence: web/evidence/reacceptance.

Current phase: B1 CANONICAL CANDIDATE, PM acceptance pending. Last completed: isolated reconstruction/re-verification. Next: PM/Reviewer acceptance and external gates only. POSTGRESQL_EXTERNAL_ACCEPTANCE_PENDING; CREDENTIALED_ACCEPTANCE_PENDING; CANONICAL_RUNTIME_ACCEPTANCE_PENDING. No known local implementation defect found; no source changes or broad test rerun.

# B1 canonical reconstruction candidate — 2026-09-27

Status: B1 CANONICAL CANDIDATE; PM acceptance pending.
Current task: reconstruction/final acceptance only. No WEB-009/B2 authorization.
Recovered original baseline 148cb68 from the PM-authorized self-contained bundle.
Applied all 64 B1-001 files after exact before-hash validation; every after-hash passed.
Reconstructed implementation commit: 636e730e228010b7c67db185f23c00c38c3298db. Historical target 851ba15 was not recoverable.
Targeted pipeline, manual-input, approval UI, request-policy and security tests PASS on development R/SQLite; 53 Web R files parse.
Scientific integrity: 97 unchanged non-lock files; 79 existing package records preserved, 27 approved additions.
External gates: POSTGRESQL_EXTERNAL_ACCEPTANCE_PENDING; CREDENTIALED_ACCEPTANCE_PENDING; CANONICAL_RUNTIME_ACCEPTANCE_PENDING.
No actual implementation defect found. Development runtime startup configuration warnings remain; no canonical-runtime acceptance claimed.
Next: PM/Reviewer acceptance and external gates only. Existing Block A checkout preserved unchanged.
Evidence: web/evidence/reconstruction. Implementation bytes unchanged from delivered/tested payload; this status/evidence update is documentation only.

Historical status follows.

# B1 Completion Mission v1.2 — 2026-09-27

Status: B1 IMPLEMENTATION COMPLETE; external acceptance pending. This supersedes the historical recovery status below. B2 and WEB-009 remain unauthorized.
Current phase: B1 implementation complete, awaiting PM review and external acceptance.
Last completed task: version-scoped canonical initialization/manual concepts → explicit human review → immutable activation → guarded search/PubMed handoff → manual database inputs → canonical preflight.
Completed outputs: web/R/pipeline.R; canonical initialization adapter; provenance migrations 004–005; authenticated review/search UI; operator acceptance command; new integration tests; web/docs/B1_COMPLETION_REPORT.md and evidence/completion-001.
Dependency change: PM-approved additive lock preserves all 79 existing records and adds 27. Dedicated commit e3ce298; line endings normalized in 4da521f; scientific source manifest updated. 97 other scientific files unchanged.
Verification: local development R 4.3.3/SQLite regression suites PASS, including 27 integrated groups, actual canonical decision patches/activation, UI review, manual preflight worker, version/query/artifact isolation, two-worker process test and editable DOCX table API smoke. Synthetic orchestration fixtures are not scientific QC or PubMed acceptance evidence.
External acceptance: POSTGRESQL_EXTERNAL_ACCEPTANCE_PENDING; CREDENTIALED_ACCEPTANCE_PENDING; canonical R 4.6.1/106-package renv synchronization and full scientific dependency acceptance pending. Actual R11/R16 negative acceptance could not run because development rentrez/dotenv/httr2 are missing. No real PubMed records retrieved. Development R41 namespace inventory lacks openxlsx. No clean restore/START_HERE/canonical DOCX/manuscript PASS claimed.
Current next task: PM review; operator scientific-runtime, PostgreSQL and credentialed acceptance using web/docs/B1_EXTERNAL_ACCEPTANCE.md. No deployment.
Remaining implementation defects: none known after local verification; credentialed and PostgreSQL behavior remain externally unverified.
Deferred: WEB-009+, B2, production OIDC selection, push/merge/tag/deployment.
Delivery: numbered incremental package B1-001 based on recovery commit 148cb68; full replacement contents only for changed/new files, with hash manifest. Original repository and recovery archive preserved.
Last updated: 2026-09-27.

Historical records follow; their PASS/FAIL statements are not current-session evidence.

# Current B1 recovery checkpoint — 2026-09-27

Status: INCOMPLETE. No B2 authorization.
Last completed recovery work: strict request-field policy and authenticated human-review UI; six final local regression tests PASS.
Outputs: web/docs/B1_RECOVERY_REPORT.md, B1_RECOVERY_CHECKPOINT.md, web/evidence/recovery, two new tests.
Verification: development R 4.3.3/SQLite only; 98 frozen hashes unchanged, 27-group suite and independent-worker vertical path PASS. Clean Web restore remains incomplete after isolated R repair and 120-second timeout. No actual PostgreSQL PASS.
Blockers: root-only PostgreSQL environment; missing canonical R 4.6.1/runtime and provider credential. Search concept preparation and generated-output/version handoff remain implementation gaps.
Next: establish runtime/PostgreSQL prerequisites, finish WEB-008 upstream integration, prove actual QC/PubMed/end-to-end. Search/retrieval remain disabled; scientific lock proposal unapplied.
Human review records explicit decisions only. New versions do not inherit approvals.
Deferred: WEB-009+, production OIDC, push/merge/tag/deployment.
Original old workspace preserved; reconstructed history explicitly identifies source-snapshot imports.
Last updated: 2026-09-27.

Historical delivery status follows; it is not current-session verification.

# Active B1 status — 2026-09-27

Phase: Autonomous Block B1, stopped before WEB-009.
Status: In progress — partial implementation delivered for PM review; full B1 acceptance NOT achieved.
Current task: B1 evidence and PM handoff; acceptance blocked/partial as detailed below.
Last completed tasks: WEB-006 dashboard; WEB-007 canonical wizard; manual-import and canonical scientific preflight path.
Completed outputs: authenticated identity/service boundary; dashboard; immutable canonical configuration save/edit/resume; safe manual uploads; actual TASK-018 preflight; guarded runtime validation; test evidence.
PostgreSQL: BLOCKED. Actual 16.2 binaries installed, but initdb rejects root and ordinary non-root identity changes are unavailable. No PostgreSQL execution PASS claimed.
Web clean restore: PASS under R 4.3.3; all 56 locked packages verified in a fresh library, no Block A package borrowing; clean suite and independent-worker vertical test PASS.
Scientific runtime: Original R 4.6.1 lock restored; all 79 exact packages load. DOCX maintenance UPDATE_READY: conservative proposal preserves all 79 original package records and adds 27 (106 total); namespace, DOCX/table and START_HERE environment-only validation PASS. Raw utility snapshot removed 12 original packages and is not recommended. Canonical root lock remains unchanged.
WEB-005: IMPLEMENTED — VALIDATION PENDING (real PostgreSQL evidence required).
WEB-006: PASS. WEB-007: PASS.
WEB-008: FAIL / partial. Saved strategy display, safe manual import and actual canonical preflight work. Credential-free R/11 returns review required and R/16 blocks before EFetch. Successful credentialed QC/retrieval and complete upstream Web integration are not demonstrated.
Block B1 end-to-end: FAIL. No claim of complete new-project-to-PubMed-to-preflight workflow.
Enabled operations: validate_search and validate_database_inputs only. Preflight requires verified separate scientific runtime at submission and worker execution.
Human gates: preserved; automated artifacts UNREVIEWED; no downstream merge/dedup/screening starts.
Next: PM review; real PostgreSQL test environment; controlled dependency proposal decision; secure provider credential configuration; finish search/upstream integration and revalidate B1 before B2.
Deferred: WEB-009 and later, production OIDC selection/deployment, public hosting, paid infrastructure.
Last updated: 2026-09-27.

Prior Block A record follows.

# Active platform status — 2026-09-27

Phase: Autonomous Block A — completed under PM Revised Mission v1.1.
Current task: Complete; stopped before WEB-005.
Status: PASS for Environment bootstrap, WEB-000–004 and the real vertical slice.
Last completed platform task: WEB-004 background worker and real engine-backed vertical slice.
Completed outputs: web/ application, adapter, schema, service, worker, storage port, tests and evidence.
Validation: 27 integrated test groups; direct canonical smoke; 98-file source integrity; 78 R-file syntax; adapter/state tests; Shiny HTTP/assets and UI action; disconnected app with two concurrent workers and one engine attempt; two verified downloads.
Next: PM review of Block A report; Block B only under a subsequent mission.
Blockers: none for the revised bounded Block A mission.
Limitations: SQLite exercised; PostgreSQL runtime untested. Canonical full renv restore unverified; supplied lock lacks officer/flextable. Local development only; no authentication or production readiness claim.
Deferred: WEB-005 and later. Scientific operations other than diagnostic search validation remain disabled; canonical Human Gates unchanged.
Last updated: 2026-09-27.

Historical status retained below; it does not describe current platform progress.


# Historical Reference Review Status

## Project

Universal SR-MA Harness

## Reference Review

Effects of SGLT2 Inhibitors on Outcomes in Patients Undergoing Cardiac Surgery

## Current Phase

Phase 2 — Complete the current reference review

## Current Task

Complete independent title and abstract screening.

## Status

In progress

## Last Completed Task

Created and validated:

`R/18_prepare_screening_workbook.R`

## Completed Outputs

- `results/screening/title_abstract_screening_workbook.xlsx`
- `results/logs/screening_workbook_report.txt`

## Validation Status

- Workbook created successfully: Yes
- Reviewer sheets present: Yes
- Conflict-resolution formulas present: Yes
- Validation lists present: Yes
- Human screening completed: No

## Next Planned Task

After Reviewer 1 and Reviewer 2 complete screening:

`R/19_import_screening_decisions.R`

Expected functions:

- import both reviewer sheets
- validate missing decisions
- compare decisions
- calculate agreement
- calculate Cohen's kappa
- identify disagreements
- generate conflict-resolution outputs

## Blockers

- Reviewer 1 screening is not complete.
- Reviewer 2 screening is not complete.

## Deferred Work

- Full universalization of R/11–R/18
- Multi-agent screening
- Shiny frontend
- One-command pipeline

## Important Decisions

- Human reviewers will be used for study screening.
- The current review will be completed through final manuscript before
  full universalization.
- A minimal configuration layer may be introduced to prevent new
  topic-specific hardcoding.

## Last Updated

2026-12-23

## Updated By

Jason / coding agent
