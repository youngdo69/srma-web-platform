# Network Meta-Analysis (NMA) — Implementation Plan

Status: **APPROVED by the PM on 2026-12-19** (all recommendations in §10). Phase 0 is done (§11). Benchmark papers chosen (§12). Phase 1 is done (§13), including the Cipriani 2018 benchmark (§14). Phase 2 is done (§15). Phase 3 is done (§16). Phase 4 is done (§17). Phase 5 (Linde 2015 replication, Decision 4) is in progress: pilot first (§12.5).
Workspace: `SRMA-Web-Platform_nma` (branch `feature/nma`). The pairwise copy `SRMA-Web-Platform_modify` stays the stable reference.
Date: 2026-12-19.

This plan follows the PM Governance Rule (PROJECT_ROADMAP.md, 2026-11-24). Every new feature proposal must state six things. Sections 1–6 give them in that order.

---

## 1. Feature need

Researchers often need to compare three or more treatments for the same condition. Many of those pairs were never compared head to head in a trial. A network meta-analysis combines:

- **direct evidence**: trials of A vs B;
- **indirect evidence**: A vs C and B vs C, which together inform A vs B.

The result estimates every pair, ranks the treatments with their uncertainty, and checks whether direct and indirect evidence agree.

Today the toolkit cannot do this. The goal stays the same as for the whole platform: a universal web toolkit, written in plain language, that works for any topic.

## 2. Limitation of the current implementation (checked in code)

| Area | Current behavior | File |
|---|---|---|
| Data extraction | Each outcome row holds exactly two arms: `intervention_*` and `comparator_*`. A third arm cannot be recorded. | `config/data_extraction_schema.yml` (`outcome_data`), R/25, R/26 |
| Analysis engine | Pairwise only. R/27 reads one intervention/comparator pair per study. | `R/27_run_universal_meta_analysis.R` |
| Web analysis | One fixed pairwise method set (`web_c1_methods()`: random effects, REML, Knapp-Hartung). The plan must match it exactly. | `web/R/analysis.R`, `web/adapter/analysis.R` |
| Packages | Only `meta` 8.5-0 and `metafor` 5.0-1 are installed. `netmeta` and `gemtc` appear only in install-script lists. They are not in `renv.lock` (106 packages, R 4.6.1). | `renv.lock`, `R/bootstrap/03_install_advanced_packages.R` |
| Final QC | The QC policy already describes NMA checks (connectivity, consistency, multi-arm correlation, ranking uncertainty, PRISMA-NMA). No NMA validator exists, so these checks would show `NOT_ASSESSED`. | `web/qc/prompts/SCIENTIFIC_PUBLICATION_QC_MASTER_v1.md` §6, `web/qc/runtime.R` |
| Integrity pins | New web files must be hash-pinned: the approved overlay must exactly equal the allow-list in `web/R/service.R`. The overlay may **never** cover `R/`, `config/`, `renv.lock` or other scientific files. These are pinned only by the engine manifest, so a new engine script or a lock change creates a new engine release (new manifest fingerprint). | `web/R/service.R` (header comment, `baseline_allowed`, `analysis_allowed`), `web/docs/engine-source-manifest.json`, `web/docs/approved-web-overlay.json` |

## 3. Applicability across projects

NMA is a standard method in any field that compares several interventions: drugs, procedures, devices, behavioral programs. Nothing in this plan depends on a disease, drug or outcome.

Everything topic-specific comes from each project's inputs:

- treatment names and network nodes;
- the reference treatment;
- outcomes and effect measures;
- possible effect modifiers.

Pairwise reviews keep working unchanged. A pairwise comparison is simply a network with two nodes.

## 4. Minimum code change (design)

### 4.1 Principles

1. **Pairwise stays untouched.** R/27, `web_c1_methods()` and the pairwise web flow are not changed. NMA is a separate route chosen per outcome.
2. **One numerical authority.** A new engine script computes all NMA numbers, tables and figures. The web layer only displays them and checks them, as it does for R/27 today (`web_c1_numeric_contract`).
3. **Researchers decide, the toolkit checks.** Treatment nodes, the reference treatment and the transitivity judgment are Human Decisions with recorded rationale. Connectivity, multi-arm handling and consistency tests are automatic checks.
4. **Fail closed.** A disconnected network, missing arm data, or a numeric mismatch between outputs stops the run with a plain-language message. No numbers are guessed or imputed.
5. **Plain English on screen.** Methodological terms are allowed only with a short explanation (§7). Raw records stay in developer mode (`SRMA_WEB_SHOW_TECHNICAL=1`).

### 4.2 Version 1 scope

| In scope (v1) | Out of scope (later, separate approval) |
|---|---|
| Frequentist NMA with the `netmeta` package (graph-theoretical method, random effects) | Bayesian NMA (`gemtc`/JAGS, `multinma`) |
| Binary outcomes (OR, RR), continuous outcomes (MD, SMD), and reported contrasts (for example HR with CI) | Component NMA, dose-response NMA, NMA meta-regression |
| Multi-arm trials with the correct within-trial correlation | Individual participant data NMA |
| Network graph, league table, estimates vs a chosen reference, forest plot | Automated CINeMA certainty rating. v1 records the researcher's certainty judgment per comparison instead. |
| Consistency: global design-by-treatment test, and direct vs indirect split (`netsplit`) | Comparison-adjusted funnel plot as a confirmatory test. It is available only as an explicitly requested exploratory output. |
| Ranking with P-scores, always shown with uncertainty and a caution note | Treatment recommendations based on ranking alone |

### 4.3 Data model

- **Arm-level outcome table** (new, additive): `study_id`, `arm_id`, `arm_label_as_reported`, `treatment_node`, `n`, `events` (binary), `mean`/`sd` (continuous), `outcome`, `timepoint`, `source_location`, verification fields.
  - The existing two-arm rows convert loss-free: two arm rows per study.
  - Old projects keep their current files. The converter runs only when a review uses the NMA route.
- **Contrast-level table** (new, additive): for studies that report only effects. Fields: `study_id`, `treatment_1`, `treatment_2`, `effect_measure`, `effect`, `lower_ci`, `upper_ci`, `source_location`.
  - Multi-arm studies that report only contrasts need all contrasts, or the study is flagged for the researcher.
- **Treatment dictionary** (Human Decision): maps each reported arm label to a network node. Examples: doses merged or kept apart, placebo vs usual care.
  - Stored with rationale, versioned like other decisions.
- No change to existing database tables is planned. NMA plans and results are stored in the existing version and artifact records, as for pairwise analyses.
  - If a new table proves necessary, it will be an additive migration (021) with an immutability twin, following migrations 019/020.

### 4.4 New and changed files (expected)

| File | Change |
|---|---|
| `R/27N_run_network_meta_analysis.R` | **New** engine script: `netmeta::pairwise()` → `netmeta()`, `netsplit()`, `decomp.design()`, `netrank()`, `netleague()`, `netgraph()`, forest. Writes CSV/XLSX tables, PDF/PNG figures and an execution summary. |
| `config/data_extraction_schema.yml`, R/25, R/26 | Arm-level and contrast-level extraction (additive). R/25/R/26 are manifest-pinned, so a coordinated manifest update is needed. Alternative: implement the arm-level step in the web layer (preferred, see §6). |
| `web/R/nma.R` | **New**: NMA plan, Human Decisions (nodes, reference, transitivity), connectivity pre-check, result view. |
| `web/adapter/nma.R` | **New**: runs R/27N in the worker and checks that all outputs agree. This is the NMA version of `web_c1_numeric_contract`. Phase 1 added the output check (`web_nma_numeric_contract`); the worker connection follows in Phase 3. Like `web/adapter/analysis.R`, it is not in the overlay; whether to pin it is decided in Phase 3. |
| `web/ui/nma.R` | **New**: step-based screens (§7). |
| `web/R/manuscript.R`, `web/adapter/manuscript.R` | NMA Methods/Results text built from engine outputs only. Adds the PRISMA-NMA items and the NMA tables and figures to the Word file. |
| `web/qc/runtime.R`, `web/R/qc_r40_*.R` | NMA validator: numbers in the text must match R/27N outputs. The policy §6 checks move from `NOT_ASSESSED` to real checks. |
| `web/R/service.R`, `web/docs/approved-web-overlay.json` | Add the new **web** files to the allow-list and the overlay. |
| `web/docs/engine-source-manifest.json`, `web/docs/engine-baseline.json` | Add `R/27N` to the engine manifest (new engine release); keep the previous fingerprints recorded, as done for the lock in Phase 0. |
| `renv.lock` | Done in Phase 0: `netmeta` 3.7-0 and 8 dependencies added; the 106 existing records are unchanged byte for byte. |
| `web/tests/nma_*.R` | **New** project-neutral tests (§5). |

## 5. Targeted tests (project-neutral fixtures)

The fixtures are published example datasets shipped with `netmeta`. They are not this project's data.

| Test | Fixture | What it proves |
|---|---|---|
| `nma_engine_binary.R` | `smokingcessation` (binary, includes multi-arm trials) | R/27N reproduces `netmeta`'s published estimates and the league table within 1e-10, and multi-arm correlation is handled |
| `nma_engine_continuous.R` | `Senn2013` (continuous, MD) | Continuous route, reference choice, P-scores |
| `nma_engine_linde2015.R` | `Linde2015` (benchmark ②, §12.2) | Real published review: 8 three-arm trials, studies without response data left out (59 of 66), OR vs placebo equal to `netmeta` within 1e-10 and close to the published values (§12.2 tolerance) |
| `nma_engine_cipriani2018.R` | Cipriani 2018 public dataset (benchmark ①, §12.3, §14); CC BY 4.0, trimmed copy with attribution in `web/tests/fixtures/` | Large network (21 drugs + placebo, many multi-arm trials): efficacy and acceptability ORs close to the published values; the run finishes in an acceptable time |
| `nma_connectivity.R` | Synthetic network with two separate parts | Fails closed with a plain message naming the separate sub-networks |
| `nma_arm_conversion.R` | Synthetic two-arm and three-arm studies | Two-arm rows convert loss-free; missing arm data are flagged, never imputed |
| `nma_numeric_contract.R` | Output of the binary run | Tables, workbook, figures and result record agree; any change is detected |
| `nma_ui_plain_language.R` | Rendered NMA screens | No developer terms on screen (extends `plain_language.R`) |
| `nma_manuscript_numbers.R` | NMA result + generated text | Every number in the NMA text traces to an R/27N output |
| Regression | Existing standard set (9 tests) + `manuscript_acceptance` | Pairwise route unchanged |

Validation stays scoped. There is no full-pipeline rerun and no paid AI call in any test.

## 6. Expected AI, API and validation cost

| Item | Expected cost |
|---|---|
| Development and tests | No paid AI. All engine tests use offline fixtures. |
| Arm-level data extraction in a real review | Uses the existing AI extraction step. Extraction output grows with the number of arms in multi-arm studies; the exact cost is measured in Phase 3 on a fixture before any real review. Studies are reused from saved results where possible. |
| R/40 AI numbers-and-citations check | Unchanged per manuscript run (paid only with explicit approval, under the current rule) |
| External APIs | None new (PubMed use unchanged) |

**Preferred path for extraction:** add the arm-level step in the web layer (`web/R/nma.R`), reading the human-verified extraction and asking the researcher only for missing third-arm values. This avoids changing manifest-pinned R/25/R/26.

---

## 7. Screens and wording (plain language)

NMA appears under **Analysis** as a choice per outcome: "Compare two treatments" (current) or "Compare several treatments (network)". The network route has five steps:

1. **Choose the treatments.** Group the reported arms into treatments, for example "Drug A 10 mg" and "Drug A 20 mg" kept separate or merged. The toolkit suggests groups; the researcher decides and gives a reason.
2. **Check the network.** A picture of which treatments were compared in trials. A message if some treatments are not connected to the rest.
3. **Check that the studies are similar enough.** A table of possible effect modifiers by comparison (for example age, follow-up). The researcher records a judgment on whether indirect comparisons are fair.
4. **Run the analysis.** One button. A progress message while it runs.
5. **Read the results.**
   - Estimates against the reference treatment.
   - A league table of all pairs.
   - "Do direct and indirect evidence agree?", with a plain verdict and the test result.
   - Ranking with the caution: "Rankings are uncertain; read them with the estimates and their confidence intervals."

On-screen terms keep short explanations:

| Term | Explanation shown |
|---|---|
| Network | which treatments were compared in trials |
| Indirect evidence | comparison through a shared third treatment |
| Inconsistency | direct and indirect results disagree |
| P-score | chance-like summary of how often a treatment ranks better; not a probability of being best |

## 8. Phases and exit criteria

| Phase | Work | Exit criterion |
|---|---|---|
| 0. Approval and environment | PM approves this plan. Additive dependency proposal for `netmeta`, installed in an isolated R 4.6.1 library. | PM approves the lock diff. `netmeta` loads with the existing `meta` 8.5-0, or a compatible version is approved. |
| 1. Engine | `R/27N`, the fixture tests (including benchmarks ② and ①, §12), the numeric contract | `nma_engine_*`, `nma_connectivity` and `nma_numeric_contract` PASS |
| 2. Data | Arm-level table, converter, treatment dictionary (web layer) | `nma_arm_conversion` PASS; existing pairwise tests unchanged |
| 3. Web workflow | Steps 1–5 (§7), worker job, version records | Browser walk-through on a fixture project; `nma_ui_plain_language` PASS |
| 4. Manuscript and QC | NMA text, PRISMA-NMA items, Word tables and figures, supplement, QC validator. Coverage follows the benchmark ③ checklist (§12.4). | `nma_manuscript_numbers` PASS; QC §6 checks report real results; every §12.4 item is produced or marked "not in v1" |
| 5. Cross-topic check | One real NMA question chosen by the PM, run through the web app. Candidate: a replication of benchmark ② or ③ (§12.5). | Manuscript draft produced; numbers check PASS; results compared with the benchmark; issues logged |
| 6. Merge back | PR `feature/nma` → `main` | Standard set + NMA tests PASS, no conflicts, PM approval |

Each phase ends with a `PROJECT_STATUS.md` entry. Fixes found in `_modify` are brought in with `git pull modify main`.

## 9. Risks and how they are handled

| Risk | Handling |
|---|---|
| `netmeta` needs a newer `meta` than 8.5-0 | Phase 0 checks this first. An upgrade of `meta` is a separate PM decision, because it touches the pairwise engine. |
| Treatment grouping changes results | Human Decision with rationale, versioned; the results page shows which grouping was used. |
| Readers over-trust rankings | Rankings never appear without estimates and CIs. No "best treatment" wording in generated text. |
| Disconnected or sparse networks | Fail closed with a plain message; the researcher may analyse the parts separately. |
| Integrity pins block new files | New web files go into the overlay and the `service.R` allow-list. New engine files and the lock go into the engine manifest. Both are made in the same commit as the file and checked by a fresh-clone start test. |
| A lock change makes Final QC mark existing reviews' analyses as "not from the current environment" | `web/R/final_qc_checks.R:280` requires each analysis's recorded lock fingerprint to equal the current one. Any lock change, even an additive one, therefore affects reviews analysed before it. This matters when `feature/nma` merges into `main`. Proposed fix before Phase 6, for PM decision: compare the R version and the versions of the packages each analysis actually used (stored in its result record) with the current lock, instead of the whole-lock fingerprint. **Resolved 2026-12-20 (PM approved):** `web_c3_analysis_runtime_current` in `web/R/final_qc_checks.R` does this; records without a package list keep the whole-lock comparison; test `final_qc_runtime_match`. |
| Divergence from `_modify` | Regular `git pull modify main`; NMA code lives in new files where possible. |

## 10. Decisions needed from the PM

1. Approve v1 scope (§4.2): frequentist `netmeta` only, Bayesian later.
2. Approve adding `netmeta` (and dependencies) to `renv.lock` after the Phase 0 check.
3. Approve the preferred extraction path (web layer, §6) over changing R/25/R/26.
4. Choose the real NMA question for Phase 5 (any topic with three or more treatments).
5. Certainty in v1: researcher-recorded judgment per comparison (recommended), or wait for a CINeMA-style tool.

### Decisions recorded (2026-12-19)

The PM approved all recommendations:
- Decision 1: frequentist `netmeta` only in v1.
- Decision 2: `netmeta` added to `renv.lock` after the Phase 0 check.
- Decision 3: third-arm extraction in the web layer.
- Decision 5: researcher-recorded certainty per comparison.

Decision 4 (recorded 2026-12-19): Phase 5 replicates benchmark ② Linde 2015 through the web app. The PM approved the AI extraction cost of a 3–5 study pilot first; the cost of the full replication is estimated from the pilot and approved separately.

## 11. Phase 0 result (2026-12-19)

- **Version choice.** The current CRAN `netmeta` 3.9-0 needs `meta` 9.0-0 or newer, and adds `BigDataStatMeth` with HDF5/RCurl dependencies. The newest archived version that works with the installed `meta` 8.5-0 is **`netmeta` 3.7-0** (2026-09-17; `meta (>= 8.5-0)`). The pairwise engine therefore does not change. A later upgrade to `meta` 9 is a separate PM decision.
- **Lock.** `renv.lock` now holds 115 records instead of 106.
  - Added: `netmeta` 3.7-0, `abind` 1.4-8, `colorspace` 2.1-4, `ggrepel` 0.9.8, `igraph` 2.3.4, `magic` 1.6-1-1, `mvtnorm` 1.5-0, `plyr` 1.8.9, `reshape2` 1.4.5.
  - The 106 existing records are unchanged byte for byte. `Matrix`, `MASS`, `lattice`, `nlme` and `boot` come with R.
  - `renv::status()` shows the new packages as installed and recorded.
- **Pins.** The following were updated:
  - the engine manifest entry for `renv.lock` (new engine release);
  - `engine-baseline.json` (`approved_lock_sha256`, plus `previous_approved_lock_sha256` and a note);
  - the overlay's `base_manifest_sha256`.
- **Function check** (built-in example data):
  - `smokingcessation`: 24 studies, 4 treatments, 2 three-arm trials; random-effects OR vs A: B 1.52, C 2.08, D 2.47.
  - Whole-network design-by-treatment Q = 4.66 (df 7, p = 0.70); direct-vs-indirect split (6 comparisons); P-scores; 4×4 league table.
  - Network graph and forest figures.
  - `Senn2013`: 26 studies, 10 treatments.
  - A two-part network is detected (2 sub-networks).
  - These numbers show that the functions run. Exact reference values are fixed in the Phase 1 tests.
- **Regression.** The NMA app starts with the new engine fingerprint, the worker starts without errors, and the standard test set passes 9/9.

## 12. Benchmark papers (PM decision, 2026-12-19)

Three published NMAs act as **answer keys**, not templates. The toolkit must reach their numbers from their data, and must be able to produce the kinds of methods, tables, figures and supplement items they report. Their text and figures are not copied into the toolkit or its outputs.

### 12.1 Roles

| # | Paper | Role | Why |
|---|---|---|---|
| ② | Linde K, et al. *Ann Fam Med* 2015;13:69-79. doi:10.1370/afm.1687 (PMC4291268) | Engine check, first | Its data ship with `netmeta` (`Linde2015`). Small enough for a fast offline test, with multi-arm trials. |
| ① | Cipriani A, et al. *Lancet* 2018;391:1357-66 (PMC5889788, CC BY 4.0) | Engine check at scale | Very large network with a public dataset. Tests speed and many multi-arm trials. |
| ③ | Ho EK-Y, et al. *BMJ* 2022;376:e067718 (PMC8965745, CC BY-NC 4.0) | Methods, tables, figures and supplement reference | Frequentist, PRISMA-NMA, CINeMA, RoB 2. Its reporting is the checklist for Phase 4 (§12.4). |
| ④ | Palmer SC, et al. *BMJ* 2021;372:m4573 (PMC7804890) | Not used | No data available ("No additional data available"). One idea is kept for later: absolute effects per 1000 people by baseline risk. |

**Correction to the earlier comparison table.** ② Linde 2015 is a **Bayesian** analysis (WinBUGS, NICE DSU code), like ①. Our v1 engine is frequentist. Checks against the published numbers are therefore "close enough" checks with a stated tolerance. Exact checks (1e-10) compare R/27N with `netmeta` run directly on the same data.

### 12.2 Benchmark ② — Linde 2015 (verified facts)

From the paper:
- 66 studies, 15,161 patients; 9 nodes: TCA, SSRI, SNRI, NRI, low-dose SARI, NaSSA, rMAO-A, Hypericum, placebo.
- The response NMA used 59 studies. Effect measure OR. Inconsistency checked by comparing consistency and inconsistency models (DIC). Pairwise analyses in RevMan 5.2. No ranking, no GRADE/CINeMA.

From `netmeta` 3.7-0 on the shipped `Linde2015` data (checked 2026-12-19):
- 66 studies, 8 three-arm. Seven studies have no response data and are left out by `netmeta` (study ids 14, 18, 21, 27, 51, 130, 131). That leaves 59 studies and 9 treatments, the same as the paper.

Response, OR vs placebo (95% interval):

| Node | Paper (Bayesian, Table 3) | `netmeta` random effects |
|---|---|---|
| TCA | 1.75 (1.42-2.15) | 1.72 (1.42-2.09) |
| SSRI | 1.69 (1.40-2.04) | 1.68 (1.40-2.01) |
| SNRI | 1.75 (1.24-2.47) | 1.74 (1.25-2.42) |
| NRI | 1.42 (0.81-2.49) | 1.42 (0.84-2.40) |
| Low-dose SARI | 1.80 (1.17-2.76) | 1.78 (1.18-2.70) |
| NaSSA | 1.13 (0.78-1.62) | 1.14 (0.82-1.60) |
| rMAO-A | 1.06 (0.67-1.66) | 1.05 (0.69-1.62) |
| Hypericum | 2.03 (1.63-2.53) | 1.99 (1.58-2.49) |

The largest difference is 0.02 on the log-OR scale (Hypericum). **Proposed tolerance for the published-value check:** absolute log-OR difference ≤ 0.05 for each node, and each point estimate inside the published interval. The test also checks the 7 left-out studies by id, so a silent change in exclusion is caught.

A second outcome, dropout due to adverse effects (Table 4), is added to the same test once the first outcome passes.

### 12.3 Benchmark ① — Cipriani 2018

- 522 trials, 116,477 patients, 21 drugs plus placebo; 243 trials (47%) have more than two arms. The primary analysis uses the 474 trials at licensed doses.
- Bayesian (OpenBUGS); the primary outcomes were also run with `netmeta` (version 0.9-6) by the authors.
- Outcomes: efficacy (response) and acceptability (dropout for any reason), both OR.
- Published examples, OR vs placebo:
  - efficacy: amitriptyline 2.13 (1.89-2.41), reboxetine 1.37 (1.16-1.63);
  - acceptability: agomelatine 0.84 (0.72-0.97), fluoxetine 0.88 (0.80-0.96), clomipramine 1.30 (1.01-1.68).
- Data: Mendeley Data, doi:10.17632/83rthbp8ys.2.
  - **Before use:** check the dataset's licence and whether it may be stored in a public repository.
  - If it may not be stored, the test downloads nothing automatically. It runs only when a researcher has placed the file locally, and is skipped otherwise, with a plain message.
- Tolerance: as in §12.2. The full value table is fixed in the test after the first run, from the dataset and the paper only.

### 12.4 Benchmark ③ — Ho 2022: checklist for Phase 4

Used as a list of what a complete NMA report contains. Only the structure is used; no text, tables or figures are copied (CC BY-NC).

| Item | In the toolkit |
|---|---|
| Node definition table (what each treatment includes) | From the treatment dictionary (§4.3), with the researcher's rationale |
| Transitivity table (setting, duration, age, sex, outcome scales by comparison) | Step 3 screen (§7), exported to the supplement |
| Outcomes at several time points | One NMA per outcome and time point, chosen by the researcher |
| Continuous outcomes: SMD; change scores with a stated correlation; median/IQR conversion | Stated as assumptions in Methods; values imputed only with a recorded researcher decision |
| SMD shown again as a mean difference on a familiar scale | Optional, only when the researcher gives the scale and its SD source |
| Forest plot vs the reference, with number of studies and patients | R/27N output |
| League table of all pairs | R/27N output |
| Ranking (P-score; Ho used SUCRA) with rank plots | P-score with uncertainty and the caution note (§7) |
| Global inconsistency (design-by-treatment) and local inconsistency (direct vs indirect) | `decomp.design()`, `netsplit()` |
| Sensitivity analyses when inconsistency is found | Researcher-chosen reruns, each saved as a version |
| Comparison-adjusted funnel plot | Exploratory only (§4.2) |
| Risk of bias (RoB 2) per study | Existing risk-of-bias step |
| Certainty per comparison (CINeMA domains) | Researcher-recorded judgment in v1 (Decision 5) |
| PRISMA-NMA checklist | Filled from the review's records in the supplement |
| Registration (PROSPERO) and data availability statement | Existing registration and end-matter fields |

### 12.5 Phase 5 candidates

Decision 4: ② Linde 2015 replication (PM, 2026-12-19).

**Pilot (approved: AI cost of 3–5 studies).** Included studies whose full text is open in PubMed Central:

| Linde id | Study | Arms in the NMA | Full text |
|---|---|---|---|
| 24 | Mynors-Wallis 1995, BMJ (PMID 7873952) | TCA vs placebo (the problem-solving arm is not part of the network) | PMC2548821 |
| 31 | Hollyman 1988, J R Coll Gen Pract (PMID 3076905) | TCA vs placebo | PMC1711591 |
| 55 | Philipp 1999, BMJ (PMID 10591711) | TCA vs hypericum vs placebo (three arms) | PMC28296 |

Blashki 1971 (PMC1795147) is also open, but the PDF site refused automated download; it can be added by hand. The answer key for each study is the arm-level `Linde2015` data in `netmeta`: AI extraction, human verification and the arm table are compared with it study by study. The PDFs are kept in `local-data/linde-pilot-pdfs` and are not committed.

### 12.6 Copies of the papers

The PM supplied the four PDFs on 2026-12-19. They are **not** stored in git, because the repository may be public and not all licences allow it (② licence not stated, ③ and ④ non-commercial). A local copy is kept outside the repository at `SRMA-Web-Platform_nma/benchmarks/`. The plan cites the papers by DOI and PMC id.

## 13. Phase 1 result (2026-12-19)

- **Engine.** New `R/27N_run_network_meta_analysis.R`, pinned in the engine manifest (now 109 entries; new engine release, ID `snapshot-2ba9d877fe5791c1` on a fresh database). The overlay's `base_manifest_sha256` was updated. R/27 and the pairwise route are unchanged.
  - Input contract: `nma_spec.json` (every setting is stated, no hidden defaults), arm data (`nma_arm_data.csv`) and/or reported comparisons (`nma_contrast_data.csv`).
  - Supported: OR and RR (binary), MD and SMD (continuous), HR (reported comparisons). The between-study variance method can be REML, DL or ML.
  - Outputs: 8 tables (CSV plus one workbook with the same values), network graph and forest plot (PDF and PNG), a result summary with the fingerprint of every output, and a plain report.
  - Fails closed with plain messages (status `INPUT_PROBLEM` or `NOT_CONNECTED`), and then writes no tables or figures. Examples: separate parts of the network (named), data for some arms only, duplicate arms, a missing reference treatment, fewer than three treatments, incomplete comparisons for a multi-arm study.
  - A study with no data for the outcome, or no estimable effect (no events in any arm), is left out and listed with the reason.
- **Finding: multi-arm studies under REML.** `netmeta` uses the arm counts to build the within-study correlation of multi-arm studies for REML and ML. Effects and standard errors alone are not enough: on `smokingcessation`, tau² is 0.450 with arm counts and 0.427 without. R/27N therefore passes the arm data to `netmeta`. When reported comparisons are used, it states the limitation in the result.
- **Output check.** `web_nma_numeric_contract()` in `web/adapter/nma.R` confirms:
  - every output exists and still has its recorded fingerprint, with nothing extra;
  - CSV and workbook agree within 1e-12;
  - the estimates match the league table, and the league table is symmetric;
  - P-scores lie between 0 and 1;
  - the summary numbers match the tables.
- **Tests** (all PASS, scientific runtime, no paid calls):
  - `nma_engine_binary`: `smokingcessation`, DL and REML, OR and RR; exact against `netmeta` (1e-10); reference values B 1.5162, C 2.0822, D 2.4653.
  - `nma_engine_continuous`: `Franchini2012` arm data (MD, SMD); `Senn2013` as reported comparisons (MD); HR.
  - `nma_engine_linde2015` (benchmark ②):
    - 7 studies without response data are left out (14, 18, 21, 27, 51, 130, 131), leaving 59 studies and 9 treatments;
    - exact against `netmeta`;
    - every published OR is within the tolerance. The largest log-OR gap is 0.021.
  - `nma_connectivity`: 17 fail-closed cases.
  - `nma_numeric_contract`: catches edited values, CSV/workbook mismatch, extra or missing files, and summary mismatch.
  - Regression: standard set 9/9 PASS. The NMA app starts and the worker starts cleanly.
  - `baseline.R` fails here and in `_modify` alike. It compares the 4 overlay-replaced web files with the original manifest, so it was already failing before this change. R/27N itself matches.
- **Not done: `nma_engine_cipriani2018`.**
  - The dataset page (Mendeley Data, doi:10.17632/83rthbp8ys.2) shows licence CC BY 4.0.
  - Its file list could not be read automatically, so the column layout is unknown. The file must be downloaded in a browser first.
  - The test will be written against the real file, and only after that.
- **Next: Phase 2.** Arm-level table, converter from the two-arm extraction, and treatment dictionary, all in the web layer.

## 14. Benchmark ① result: Cipriani 2018 (2026-12-19)

- **Data.** The PM downloaded the public file. The dataset page shows CC BY 4.0.
  - A trimmed copy is kept as a test fixture: `web/tests/fixtures/cipriani2018_arms.csv`, with five columns, 522 studies and 1,199 arms.
  - Its source, licence and changes are recorded in `cipriani2018_SOURCE.md`.
  - The full file stays outside git in `SRMA-Web-Platform_nma/benchmarks/`.
- **What the data needed: three researcher decisions, all recorded in the test.**
  1. Reported names carry doses ("fluoxetine 20mg") and mixed case, giving 91 names. They map to 22 drugs, as in the paper.
  2. Dose arms of one drug in the same study are combined by adding participants and events.
  3. Six responder counts are not whole numbers (counts worked back from percentages, for example 19.012). They are rounded. One study lacks dropout counts for some arms, so it is left out of the acceptability analysis.
  
  In each case R/27N first stops with a plain message naming the study and arm. The test checks this.
- **Engine change.** If REML or ML does not converge, R/27N now stops with status `NOT_ESTIMABLE` and asks for a recorded choice of another method. It never switches method silently.
  - This happens for efficacy in this network.
  - Messages about invalid counts now name the study and arm.
- **Result.**
  - **Efficacy:** 473 studies (the paper reports 432); every estimate inside the published 95% credible interval; largest log-OR gap 0.095.
  - **Acceptability:** 462 studies (paper: 422); largest log-OR gap 0.071.
  - **Exact agreement:** R/27N matches `netmeta` within 1e-10.
  - **Why the tolerance is looser than for Linde:** the study counts differ from the paper's figure, and the published model is Bayesian.
- **Run time.** About one minute per analysis of this size, and the test takes about 6 minutes. It is run on demand, not in the routine set. Phase 3 must show progress for runs of this length.
- **Later feature (not v1).** Combining arms of the same treatment inside the toolkit. In v1, the toolkit stops and the researcher decides.

## 15. Phase 2 result (2026-12-19)

New `web/R/nma.R` (web layer, base R; not yet loaded by the app or pinned, which is decided in Phase 3). The functions are:
- **`web_nma_label_suggestions()`:** suggests arm names per row from the study characteristics, and adds a note when a study has several comparisons.
- **`web_nma_convert()`:** turns human-verified two-arm rows into arms and reported comparisons.
  - Values are copied as verified text and never recomputed.
  - An arm shared by several rows (for example one placebo group compared with two drugs) is kept once, and only if its numbers are identical. Otherwise the researcher is told.
  - A row is used with both arms or not at all.
  - Reported effects must use the analysis measure and have a stated interval level.
- **`web_nma_suggest_dictionary()` and `web_nma_check_dictionary()`:** build and check the treatment list.
  - Every reported name gets exactly one treatment.
  - One spelling per treatment.
  - A reason is required for every grouping or renaming.
- **`web_nma_build_inputs()`:** creates the engine inputs with provenance (row, report, source location).
  - Arms of one study that would collapse into the same treatment are not pooled silently.
- **`web_nma_write_inputs()`:** writes the R/27N input folder.

Tests:
- `nma_arm_conversion` (web runtime, synthetic data).
- `nma_web_to_engine`: `smokingcessation` stored as 26 two-arm rows, with the three-arm studies as two rows sharing an arm. It goes through the web layer and R/27N, and equals `netmeta` on the original arm data (REML, 1e-8). All other NMA tests and the standard set 9/9 also PASS.

The pairwise route is unchanged.

**Next: Phase 3.** Web workflow: the five screens (§7), a worker job running R/27N, and version records with plain progress messages.

## 16. Phase 3 result (2026-12-19)

The network route now runs in the web app as its own page, **Analysis → Network analysis**, with the five steps of §7.

**Records and approvals**
- New table `nma_versions` (migrations 021 and 022, SQLite and PostgreSQL), immutable like `analysis_versions`. Kept separate so the pairwise consumers (manuscript, Final QC, release) are not changed.
- Stages: plan → result → approved. Each plan and each result needs a reasoned Human approval (gate types `nma_plan`, `nma_results`).
- A network version is not an evidence revision: the "study data changed" rule (`web_c1_current`) ignores it, so pairwise work stays available.
- Version names: "Network analysis plan", "Network analysis results", "Approved network results".

**Plan checks** (`web/R/nma.R`): rows verified, included and risk-of-bias assessed (same rules as pairwise); one outcome, time point and design; at least three treatments; a connected network (the parts are named otherwise); a reference in the network; a direction for the outcome; REML by default, any other method needs a reason; a recorded similarity (transitivity) judgment with what was checked; a reason for unselected rows. The derived engine inputs are fingerprinted in the plan.

**Run** (`web/adapter/nma.R`, worker job `run_network_meta_analysis`): the inputs are rebuilt from the exact study data version and must equal the approved fingerprint; R/27N runs in the scientific runtime; `web_nma_numeric_contract` checks all outputs; every output file is hashed and checked again when the result is saved. Progress message: "Running the network meta-analysis… large networks can take a few minutes."

**Screens** (`web/ui/nma.R`): only the steps that apply to the selected version are shown. Step 1 suggests arm names from the study details and groups names into treatments (reason required); step 2 draws the network and names disconnected parts; step 3 shows study characteristics by comparison and records the similarity judgment; step 4 approves and runs; step 5 shows estimates against the reference, the forest plot, a league table (network estimates below the diagonal, head-to-head only above), the consistency verdict with the design-by-treatment test and the direct/indirect split, and the ranking with the caution of §7.

**Pinned files:** `web/adapter/engine_entry.R` (manifest) and `web/R/service.R`, `web/R/adapter.R`, `web/ui/app.R` (overlay) were re-pinned; engine `snapshot-2dbbea89547ba021`. `web/R/nma.R`, `web/adapter/nma.R` and `web/ui/nma.R` follow the unpinned pattern of their pairwise counterparts.

**Tests**
- `nma_service`: the real service end to end (plan, refusals, approval, worker, R/27N subprocess, saved result, approval, immutability). One labelled seam: the evidence-context lookup returns a fixed context for a real imported version recorded as READY, because reaching READY now needs the AI screening provider. The older synthetic B2 fixtures (`b2_e2e`, `c1_fixture`) fail for the same reason; this is not caused by this work.
- `nma_ui_plain_language`: the four term explanations of §7 are on the page; no developer wording; plain messages, version names and approval pages.
- Browser walk-through: a demo instance (`web/tests/fixtures/nma_demo_app.R`, own port and data folder) was driven in headless Chrome through all five steps to an approved result.
- All NMA tests, inpage_approvals, context_bar, dashboard_progress, plain_language, steps_admin and the standard set 9/9 PASS.

**Not yet:** the dashboard progress and the manuscript still count only pairwise results; NMA reporting (PRISMA-NMA, the Ho 2022 checklist) is Phase 4.

**Next: Phase 4.** Manuscript, QC and the Ho 2022 checklist (§12.4).

## 17. Phase 4 result (2026-12-19)

The approved network results now produce a checked report: **Analysis → Network analysis**, step 6 "Prepare the report".

**Deviation from §4.4 (recorded):** the report is a standalone, deterministic NMA report package. It does not go through the pairwise manuscript pipeline (`web/R/manuscript.R` and the R/40 AI review), so that pipeline, its pinned files and its paid checks are unchanged. Merging NMA into the main manuscript is later work (Phase 6).

**Certainty at approval (Decision 5):** approving the results now requires a certainty rating (High, Moderate, Low or Very low) for every comparison with the reference, with a reason below High. It is stored in the approved version (`result_review$certainty`), shown in the estimates table and used in the report.

**Report job** (`build_nma_report`, worker, scientific runtime; `web/adapter/nma_report.R`): runs only from an approved, current network version. It checks every output hash again, then writes:
- `nma_report.docx`: Methods and Results text, Tables 1–5 (treatments, estimates with certainty, league table, heterogeneity and consistency, ranking), Figures 1–2, and the supplement tables.
- `nma_supplement.xlsx`: S1 study characteristics by comparison, S2 studies with risk of bias, S3 direct/indirect split, S4 PRISMA-NMA items (Hutton et al. 2015), S5 the §12.4 checklist, S6 the QC results.
- `nma_report_text.md` and `nma_report_checks.json`.

**Number trace:** the text is built only from segments (literal text without digits, numbers read from a named results table cell, counts derived from the tables, plan values, known names, and cross-references). A check recomputes every number, confirms each name and label, and confirms the text equals its segments. The job stops if any check fails (`NUMERIC_CONSISTENCY_FAILED`) or an output changed (`ARTIFACT_INTEGRITY_FAILED`).

**QC §6:** 14 checks with real results (PASS, FAIL, WARNING, NOT_ASSESSED, NOT_APPLICABLE). They cover connectivity, direct and indirect comparisons, the transitivity judgment, effect modifiers (S1), multi-arm correlation, consistency, model choice, ranking with uncertainty, no recommendation from rank, the league table, risk of bias, certainty, the number trace and PRISMA-NMA. The page shows them in plain words.

**§12.4 checklist coverage (S5):**

| Item | Coverage |
|---|---|
| Node definition, transitivity table, forest plot, league table, inconsistency | Produced |
| Ranking | Produced: P-score, shown with a caution |
| Risk of bias | Produced when it is recorded |
| Certainty | Produced: the researcher's judgment |
| PRISMA-NMA | Produced: S4 |
| Time points | Supported: one plan per outcome and time point |
| Sensitivity reruns | Supported: researcher-chosen reruns, each saved as a version |
| Continuous outcomes | Partly: SMD is supported; no conversion or imputation |
| Familiar-scale SMD, comparison-adjusted funnel plot, registration and data availability section | Not in v1 |

**Not in v1:** the dashboard and the main manuscript still count only pairwise analyses. Counting an NMA as "analysis done" would point to a manuscript step that cannot use it.

**Tests**
- `nma_manuscript_numbers` (sci): smokingcessation through R/27N to the report. It checks:
  - the trace passes;
  - tampering is detected (changed text, changed table value, untraced number, unknown name);
  - the QC §6 statuses;
  - the docx, xlsx and json files;
  - a changed output stops the build.
- `nma_service`, extended:
  - certainty refusals: missing, incomplete, no reason, invalid rating, wrong treatment;
  - no report before approval or from a plan;
  - the worker builds the report: 4 files, numbers PASS, no QC FAIL, certainty sentences in the text.
- Browser walk-through: the demo instance (`NMA_DEMO_START=results`) went through certainty rating, the plain error for a missing reason, approval, the report job (about 24 s), the number check message, the QC table and the downloads.
- All NMA tests, inpage_approvals, context_bar, dashboard_progress, plain_language and steps_admin pass, and the standard set passes 9/9.

**Next: Phase 5** needs PM decision 4.


## 18. Phase 7 plan: NMA in the main manuscript and in R/40 (2026-12-20, draft for PM approval)

**PM direction (2026-12-20):** the toolkit is universal only when an NMA review ends the same way as a pairwise review: an AI-written, complete manuscript checked by R/40. R/40 needs NMA rules (PRISMA-NMA, transitivity and consistency reporting, ranking wording). The toolkit must also tell networks with closed loops apart from networks without them.

### 18.1 Network geometry (closed loops or not)

The toolkit already handles part of this:
- The report says "The network had no closed loops, so inconsistency could not be assessed" when the design-by-treatment test has no result (`web/adapter/nma_report.R`).
- QC marks consistency NOT_APPLICABLE in that case.

It does not yet classify the network explicitly. Phase 7.1 adds a classification, computed from the approved engine inputs. No engine change is needed: it counts independent loops in the comparison graph, and a loop formed only by one multi-arm trial does not count.

| Class | Meaning | What changes |
|---|---|---|
| No closed loops (star or chain) | Every comparison between active treatments is indirect only | Inconsistency cannot be assessed. The text must not claim that consistency was tested. Transitivity becomes the key assumption, and the page asks for it more firmly. Certainty: incoherence cannot be judged. |
| Loops only inside multi-arm trials | Loops exist, but only within single trials | Same as above: within-trial loops are consistent by construction. |
| Closed loops from independent studies | Direct and indirect evidence can be compared | The global test and the direct/indirect split are required and reported. "No evidence of inconsistency" is never written as "consistent". |

For every comparison the toolkit also labels the evidence as direct only, indirect only, or mixed. The labels come from the direct/indirect split table. They appear on step 2 (network), step 5 (results), in the report and in the R/40 facts.

### 18.2 Phases

| Phase | Work | Paid AI |
|---|---|---|
| 7.1 | Geometry class and per-comparison evidence type: step 2 and 5 screens, report text, QC §6, certainty prompt. Tests use project-neutral fixtures: a star network, Linde 2015 and Cipriani 2018. | None |
| 7.2 | Manuscript route NETWORK, plus MIXED (pairwise and network outcomes in one manuscript). The manuscript source takes the approved network versions. Methods and Results are deterministic, built from the existing number-traced segments. The Word file gets the network graph, league table, forest plot, ranking and the PRISMA-NMA supplement. The AI writes the Title, Abstract, Introduction, Discussion and Limitations from verified references, as for pairwise, with NMA rules in the prompt: no recommendation from rank, indirect evidence named, consistency wording by geometry class. | Drafting, through the existing cost dialog |
| 7.3 | Evidence package for R/40: frozen NMA facts (estimates and CIs against the reference, league cells, P-scores, global test, split results, geometry class, transitivity judgment, certainty). They are written as a hashed file in the R/38 dossier and bound like the other inputs. It starts with a probe of whether the pinned R/40 numeric step accepts NMA numbers. If it does not, NMA numbers are checked by the web number trace, and the pinned step checks only the pairwise numbers. | None |
| 7.4 | R/40 ruleset `r40-submission-matrix-v3` with profile NMA. The rules are listed in 18.3. Each rule is deterministic where possible; the semantic part runs in the existing bound AI step. | Checks, through the existing cost dialog |
| 7.5 | Acceptance: tests, then one paid end-to-end run on the NMA pilot archive (the PM approves the cost at the dialog). | One run |

### 18.3 R/40 NMA rules

| Rule | Checks |
|---|---|
| NMA_PRISMA | PRISMA-NMA items (Hutton 2015) present: geometry description, network figure, inconsistency methods, ranking methods, and the treatment-node definitions. |
| NMA_GEOMETRY | The text matches the computed class and the counts of treatments, studies, comparisons and loops. It makes no claim of a consistency test for a network without loops. |
| NMA_ESTIMATES_CI | Every network estimate and CI in the text, tables and figures equals the approved result (number trace and AI quote check). |
| NMA_DIRECT_INDIRECT | "Head-to-head" or "direct" claims appear only where direct evidence exists. |
| NMA_TRANSITIVITY | The reported transitivity judgment and effect modifiers match the recorded Human Decision. |
| NMA_CONSISTENCY | Inconsistency statements match the global test and the split. Absence of evidence is not stated as proof. NOT_APPLICABLE for networks without loops. |
| NMA_RANKING | Ranking is stated with its uncertainty. A P-score is not called a probability of being best. No recommendation is made from rank alone. |
| NMA_CERTAINTY | The certainty per comparison equals the approved ratings. |
| NMA_DIRECTION | The direction and interpretation of each comparison match the outcome direction in the plan. |

### 18.4 Decisions for the PM

1. **Where the change lives.** Recommended: only in the web layer. The pinned R/38–R/40 scripts stay unchanged, so no new engine release or engine acceptance is needed. The alternative is a new engine release with NMA support inside R/38 and R/40.
2. **MIXED route in this phase.** Recommended: yes. Real reviews often have pairwise outcomes and one network outcome.
3. **Cost.** No paid call until 7.2's first draft and 7.5's check. Each is approved at the in-app dialog.

### 18.5 Phase 7.1 result (2026-12-20)

PM approved §18.4 as recommended: web layer only, MIXED route in scope.

**Classification** (`web_nma_geometry` in `web/R/nma.R`). It is computed from each study's treatments (its design):
- before the run, from the plan inputs (step 2);
- after the run, from the R/27N studies table of the version, read and hash-checked by the results view (`web_nma_result_geometry`), together with the direct/indirect split.

| Quantity | Definition |
|---|---|
| Independent loops | Edges − treatments + parts of the comparison graph |
| Inconsistency df | Sum over distinct designs of (treatments − 1), minus (treatments − parts) |

Classes: no closed loops (star, with its centre, or chain), loops only inside multi-arm studies, and closed loops formed by different studies.

**Evidence per comparison.**
- Indirect only: no study compares the pair.
- Direct only: every directly compared pair when there are no loops between different designs.
- Closed-loop networks: read from the engine's split. A proportion direct below 1 is "Direct and indirect", so the labels agree with Supplementary Table S3.

A design-based rule was compared with netmeta's split and disagrees for multi-arm designs:
- netsplit reports a "mixed" proportion for loops inside a single three-arm trial.
- A pair in two designs can have a tiny indirect share (0.9998).

The engine split is therefore authoritative for closed-loop networks. Networks without such loops are fixed to direct only.

**Where the class shows**
- **Step 2:** a plain sentence. A star network names its centre.
- **Step 5:**
  - an Evidence column in the estimates table;
  - the consistency verdict for networks without loops;
  - in the certainty step, an Evidence column and a note that incoherence cannot be judged.
- **Report Methods:** the geometry description. The inconsistency methods are stated only for closed-loop networks; otherwise the text says inconsistency could not be assessed and the indirect comparisons rest on transitivity.
- **Report Results:**
  - the counts of comparisons with the reference by evidence type;
  - a class-specific sentence (star-shaped with its centre, no loops, loops only within multi-arm studies, or N independent loops followed by the tests).
  - All numbers stay traced.
- **Table 2:** an Evidence column.
- **QC §6:** a new check, "Network geometry agrees with the analysis": the inconsistency df must equal R/27N's design-by-treatment df, and the treatment count must match. "Consistency assessed" now follows the class.

**Checks against the engine**
- The df equals netmeta's `decomp.design` df for star, chain, multi-arm-only, triangle, AB+ABC and ABC+ABD networks.
- Linde 2015: 9 loops, df 19, 21 designs. Its study 130 has no responses and is excluded by the engine; the view uses only the used studies.

**Fixed along the way:** step 5's direct/indirect table did not render when a comparison had no indirect estimate. `vapply` over character values gave the data frame empty row names. That P value is now blank.

**Tests**
- New `nma_geometry` (sci), 6 parts:
  1. classes from designs;
  2. agreement with R/27N df and split;
  3. report text, trace, Table 2 and QC per class;
  4. a df mismatch fails QC;
  5. plain screen sentences;
  6. the hash-checked view path refuses a changed table.
- `nma_manuscript_numbers` now also sources `web/R/nma.R`, as the worker does.
- 12 NMA tests and the standard 9 pass.
- Browser check on the NMA pilot archive: step 5 shows the Evidence column and the verdict; a rebuilt report passes 24 traced numbers and the new geometry check.

**Next: Phase 7.2.** NMA in the main manuscript (NETWORK and MIXED routes).

### 18.6 Phase 7.2 result (2026-12-20)

An approved network meta-analysis now enters the main manuscript, alone (network route) or after pairwise analyses (mixed route). Code: the "Network results in the main manuscript" section of `web/R/nma.R`, with hooks in the pinned `web/R/manuscript.R`, `web/adapter/manuscript.R` and `web/ui/manuscript.R` (overlay hashes refreshed).

**Which networks.**
- The manuscript sources list the approved networks built on the chosen study-data version. Only the latest approved version per group, outcome and time point is listed.
- A network needs its finished report (Network analysis, step 6). Otherwise the Manuscript page says to prepare it, and saving the plan stops with the same plain message.
- Choosing a network-analysis version in the Version bar moves the Manuscript page to the study-data version it used.
- Generate includes every listed network. The plan field `networks` is optional, so older plans stay valid.

**Freezing.** When the plan is saved, these files are copied into the plan, each one hash-checked:
- the 8 engine tables and 2 figures, against the approved result's output hashes;
- the report text, checks and supplement, against the report job's artifact checksums.

The report checks must agree with its text: the text hash matches, all numbers PASS, the network id is the same, and QC §6 has no FAIL. Reading the frozen files re-checks every hash and rebuilds the text from its traced segments.

**In the manuscript**
- **Methods:** "### Network meta-analysis", the report's Methods text. Its table and figure references are renumbered. In a network-only review the pairwise statistics paragraph is left out.
- **Results:** "### Network meta-analysis results", the report's Results text, after any pairwise syntheses.
- **Tables:** five tables follow the existing ones: treatments; estimates against the reference with evidence type and certainty; league table; heterogeneity and consistency; ranking. Each title names the outcome; the time point is added only when the outcome name does not already state it.
- **Figures:** the network graph and the forest plot against the reference.
- **Supplement:** the report's supplementary workbook as `network_supplement.xlsx`. Its tables are cited as Supplementary Table S1–S6, or N<i>-S<k> when there are several networks.
- **Abstract:**
  - Methods: a deterministic sentence.
  - Results: the estimates against the reference, with the study and treatment counts.
  - Conclusion: which treatments differed from the reference, and that the rankings were uncertain and do not by themselves support a recommendation.
- **Title and keywords:** "and network meta-analysis" (network route) and "network meta-analysis".
- **AI Introduction/Discussion:**
  - The context route is NETWORK_META_ANALYSIS or PAIRWISE_AND_NETWORK_META_ANALYSIS.
  - Added rules: indirect evidence is named as such; a ranking is no recommendation; a P-score is not the probability of being best; never "consistent" when consistency could not be assessed; transitivity is stated when inconsistency cannot be assessed.
- **Numeric check:** the numbers the AI prose may repeat are the report's traced numbers plus its fixed significance threshold.

**Tests**
- `nma_service` has a new section 7, covering:
  - the catalog and freezing, including a refused wrong id;
  - renumbered tables and figures;
  - the text with no stray report heading or reference;
  - every digit in the text is traced;
  - the abstract, title and numeric sources;
  - a changed frozen CSV is refused;
  - the time point is not repeated.
- 12 NMA tests, the standard 9 and the manuscript/R/40 tests pass, apart from `manuscript_revision`, which fails the same way on the committed code. `manuscript_acceptance` failed once while its files were being edited mid-run and passes on a clean re-run.
- Browser check (pilot): choosing Version 67 moves to Version 64. The page reads "Your approved study data and approved network results (Network meta-analysis: Response to treatment at approximately 6 to 8 weeks) are ready." Generate was not clicked: it is a paid AI step.

**Not yet covered:**
- networks in the narrative route;
- the R/38 dossier facts for networks (Phase 7.3);
- R/40 NMA rules (Phase 7.4);
- the first AI draft end to end (Phase 7.5, with cost approval).

**Next: Phase 7.3.**

### 18.7 Phase 7.3 result (2026-12-20)

**Probe: the pinned R/40 numeric step.** No change to R/38 or R/40 is needed for network numbers.
- R/40 turns every line of R/38's `results_factual_blocks.md` that contains a number into a fact. The AI numeric mapping and the audit then compare manuscript sentences with those facts.
- Neither R/40 nor the web input contract checks the hash of that file against the R/38 state. The web contract binds the dossier job's artifacts by checksum, and a Human approves them.
- So network facts appended to that file are checked by the unchanged R/40 numeric step. A deterministic test reproduces R/40's number pattern: every number of the manuscript's network Methods, Results and abstract is one of the appended facts.

**Network facts** (`web_nma_dossier_facts` in `web/R/nma.R`). They come from the manuscript's frozen network records, each file hash-checked again. Numbers use the report's own format. One block per network covers:
- size: studies, treatments, directly compared pairs, multi-arm studies, participants;
- the computed geometry, independent loops and inconsistency df;
- the model, effect measure, reference and outcome direction;
- the transitivity judgement, a Human decision, with its note;
- each estimate against the reference, with its CI, P value, evidence type and certainty rating and reason;
- every league cell;
- P-scores and ranks, stated as not a probability of being best;
- heterogeneity;
- the design-by-treatment and split tests (closed-loop networks only), or the statement that inconsistency could not be assessed;
- the evidence-type counts;
- the report's own number-traced Methods and Results text, without table references.

The same facts are kept as a table, `nma_facts.csv` (network, kind, item, metric, value, text), for the network rules of Phase 7.4.

**R/38 evidence package** (`web/R/r40_dossier.R`)
- **Mixed review:** a synthesis group analysed only by an approved network is left out of the staged synthesis plan that R/38 reads. Pairwise R/38 groups need a pairwise analysis. The binding records the left-out groups and the original evidence hash. Pairwise-only bindings are unchanged.
- **After R/38 succeeds:** the network block is appended (UTF-8) to `results_factual_blocks.md` and `nma_facts.csv` is added to the dossier job. The provenance records the networks, the original R/38 file hash, and the block and facts hashes.
- **Network-only review:** R/38 has no groups. The job stops with a plain message; the full check for network-only reviews comes in Phase 7.4.
- **Producer change:** the producer code changed, so earlier R/38 dossiers are no longer current. They are prepared and approved again before the next manuscript check.

**Tests:** `nma_service` has a new section 8 covering:
- the fact kinds and wording;
- the R/40 number probe;
- which groups leave the R/38 plan;
- the append, with the hashes recorded.

`nma_service`, `nma_geometry`, `nma_manuscript_numbers`, `r40_dossier`, `qc_r40_input_contract`, `manuscript_acceptance`, `r40_grade_carry_forward` and the standard 9 pass. A real mixed R/38 run has not been done: there is no mixed project yet.

**Next: Phase 7.4.**
- the R/40 network rules;
- the network-only route, since the pilot archive is network-only.

### 18.8 Phase 7.4 result (2026-12-20)

**NMA profile** (`web/R/qc_adaptive.R`)
- Each approved network frozen in the manuscript is an `NMA` method entry. Its validator is `WEB_NETWORK_CONSISTENCY`, and its validation passes when the approved result was frozen.
- A synthesis-plan group analysed by a network is that network's entry, not a pairwise plan.
- NMA declared any other way stays blocked, as before: an analysis labelled NMA, or a protocol plan without a frozen network.

**Statistical methods register** (pinned `web/R/statistical_methods.R`, overlay refreshed)
- Each network adds four records in the report's wording: model, software, inconsistency (by geometry class) and ranking.
- R/40's STATISTICAL_METHODS_REPORTING checks them against the Methods.
- They are left out of the pairwise statistics paragraph, so the text is not repeated.

**Input contract** (`web/R/qc_r40_inputs.R`)
- A new `networks` item. Each network version is still approved, its frozen files match the manuscript snapshot, and the report's traced text re-verifies.
- In a network-only manuscript, `analyses`, `r38` and `r39` are NOT_APPLICABLE, with the reason recorded, and outcome harmonization is not applicable when no outcome was harmonized.

**Rule matrix `r40-submission-matrix-v3`** (`web/R/qc_r40_full.R`): the nine rules of §18.3.
- NMA_PRISMA is deterministic. It checks the title, the geometry description, a network figure, the node definitions, the inconsistency methods and the ranking methods.
- Two deterministic guards can only fail:
  - ranking stated as a probability of being best, a best treatment or a recommendation (negated sentences excepted);
  - consistency claimed for a network without closed loops.
- The other rules are semantic, with exact quotes. For mixed reviews they run in the pinned R/40 AI step, and the evidence quotes come from the network fact block in the R/38 Results blocks.
- NMA_CONSISTENCY is NOT_APPLICABLE when no network has closed loops.
- In a network-only review the pairwise rules are NOT_APPLICABLE.
- NMA counts as supported only when the networks item passes.

**Network-only Web route** (`web/R/qc_r40_network.R`)
- The pinned R/38 has no network groups, so the pinned R/40 cannot run. This route keeps R/40's contract.
- Deterministic checks:
  - every number in the network text is a network fact;
  - citations follow first-citation order, match the citation map and come from the verified library;
  - every table and figure is cited in the text;
  - no internal identifiers appear.
- Any deterministic failure stops before the AI steps, so nothing is spent.
- AI step 01 maps every other numeric sentence to network facts. Numbers must match the cited facts, and literature numbers need a citation.
- AI step 02 checks cross-section semantics and the semantic rules, each PASS needing exact manuscript and evidence quotes.
- Both steps use the existing journal, approval, budget and cost dialog. The result has the same shape as R/40's, marked `route = WEB_NETWORK`.

**Title:** mixed reviews also name the network meta-analysis (PRISMA-NMA item 1).

**Tests**
- New `nma_r40` covers:
  - guards and PRISMA items;
  - citations, coverage and identifiers;
  - the profile and the methods register;
  - the v3 matrix;
  - the network-only route end to end with a mock transport. One case shows that an untraced number blocks the AI, and another that a wrong mapped number is a finding.
- A bug found by the test is fixed: headings joined to the following sentence had dropped it from the numeric mapping.
- `qc_adaptive` and `qc_protocol_requirements` pass with the stricter rule for unfrozen NMA.
- Still failing, all identically on the committed code (pre-existing): `qc_r40_phase_b` (the known status check), `qc_p4_decision_lineage`, `qc_pdf_followup`, `qc_researcher_review_rc1` and `manuscript_revision`.
- All other NMA, manuscript, QC and R/40 tests and the standard 9 pass.

**Next: Phase 7.5.** On the pilot: approve the protocol, save the manuscript plan (free), then generate the draft and run the check after the PM approves the cost.

### 18.9 Phase 7.5 result (2026-12-20)

The pilot (3 trials; TCA, Hypericum, placebo; one 3-arm trial) was run end to end in the Web app: manuscript plan, paid draft, network report and paid R/40 checks on the network-only route.

**Defects found and fixed generically** (commits 5f09715, 96ca0e8, 608b31e)
- References: too few records matched the topic. Relevance now also accepts a record that matches the first topic concept and one other concept (not animal-only), for Human review; the queries always pair concepts with the first block.
- Draft submission failed with no pairwise analysis (missing watermark). Generation also accepts approved networks.
- The Version bar moved a network version to its evidence version on every page; it now moves only on the Manuscript page, and always when the page is opened.
- Wording: the title names the review once ("a systematic review and network meta-analysis"); PICO words are lower-cased in the rationale; the two-tool risk-of-bias wording is used only with two tools; network-only manuscripts get a risk-of-bias paragraph without numbers; the table sentence names the network tables; a time point already in the outcome name is not repeated; each certainty rating states its reason.
- R/40: the network gate may sit on the result's parent version; the citation check accepts the reference-library object; the dossier is not applicable to network-only manuscripts.
- R/40 evidence: the frozen PRISMA counts, the Human-recorded registration and amendment decisions, the risk-of-bias tool and the executed search record (databases, last search date, rebuilt from the signed search records) are supplied as evidence.
- R/40 numeric mapping covers the Abstract, Results and Discussion only, as in the pinned R/40; guideline editions and item numbers are names, not results.
- R/40 semantics: a Protocol deviation the Methods disclose, with what was done, is correctly reported (PRISMA 2020 item 24c); only an undisclosed or misstated deviation fails METHODS_PROTOCOL. Rule definitions are unchanged.

**Last check (Version 71, job 9b2a3ddc, flex, USD 0.149)**
- All deterministic checks, numeric claims, study counts, statistical methods reporting and eight of the nine NMA rules PASS; the disclosed extraction deviation is no longer a finding.
- METHODS_PROTOCOL was NOT_ASSESSED: the last search date had no evidence. Fixed in 608b31e; not yet re-checked.
- NMA_TRANSITIVITY: the AI judged PASS but its manuscript quote joined two passages, so the exact-quote check withheld the PASS (a one-off AI quoting slip; the earlier run passed it).
- PRISMA_SELECTION, REFERENCE_APPROVAL, GRADE_APPROVAL and INPUT_HUMAN_CONFIRMATION wait for the Human approvals of the release stage.
- R/40 cost on the pilot so far: about USD 0.58 over seven runs.

**Tests:** new cases in `reference_concept_queries`, `nma_service` and `nma_r40`; the NMA, manuscript, QC and R/40 tests and the standard 9 pass. `manuscript_revision` and `qc_r40_phase_b` still fail as before (pre-existing).

**Next:** one more paid check after the PM approves the cost; then the release approvals (PRISMA, references, certainty) for a network-only review.

### 18.10 Display language (2026-12-20)

The PM asked for an English/Korean mode before the final check. Korean mode translates only what the researcher reads on screen: labels, guidance, status, notices and confirmation dialogs. Manuscripts, generated files and file names stay English, because they are the review's outputs.

- `web/ui/i18n.R` adds the header switch and a browser-side translator. It keeps each original English text, so switching back restores the page exactly. Manuscript text is marked as not to be translated.
- `web/ui/i18n_ko.json` holds the Korean dictionary: exact texts, patterns for sentences with numbers or names, and phrase fragments.
- Test: `web/tests/ui_language.R`.

### 18.11 Final R/40 check (2026-12-20)

The first final run of Version 71 passed every content rule, but it was not recorded as complete. The reason: NMA_PRISMA is deterministic, not a semantic rule, so the receipt never copied its executed result. `web_r40_proof_rule_ids` now carries a required NMA_PRISMA over (commit f007e35). A check is bound to the Web code fingerprint, so the fix needed one re-run.

Re-run (job ff504021, flex, USD 0.106):
- 25 rules PASS and none FAIL. This includes METHODS_PROTOCOL, NMA_TRANSITIVITY and CROSS_SECTION_SEMANTICS.
- The pairwise, R/38 and R/39 rules do not apply to a network-only manuscript.
- The release approvals (author, PRISMA selection, references, certainty) wait for the Human.
- Author approval is open.
- Total R/40 cost on the pilot is about USD 0.82.

