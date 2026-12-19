# Network Meta-Analysis (NMA) — Implementation Plan

Status: **APPROVED by the PM on 2026-12-19** (all recommendations in §10). Phase 0 is done (§11). Phase 1 is next.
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
| `web/adapter/nma.R` | **New**: runs R/27N in the worker and checks that all outputs agree. This is the NMA version of `web_c1_numeric_contract`. |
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
| 1. Engine | `R/27N`, the fixture tests, the numeric contract | `nma_engine_*`, `nma_connectivity` and `nma_numeric_contract` PASS |
| 2. Data | Arm-level table, converter, treatment dictionary (web layer) | `nma_arm_conversion` PASS; existing pairwise tests unchanged |
| 3. Web workflow | Steps 1–5 (§7), worker job, version records | Browser walk-through on a fixture project; `nma_ui_plain_language` PASS |
| 4. Manuscript and QC | NMA text, PRISMA-NMA items, Word tables and figures, QC validator | `nma_manuscript_numbers` PASS; QC §6 checks report real results |
| 5. Cross-topic check | One real NMA question chosen by the PM, run through the web app | Manuscript draft produced; numbers check PASS; issues logged |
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
| A lock change makes Final QC mark existing reviews' analyses as "not from the current environment" | `web/R/final_qc_checks.R:280` requires each analysis's recorded lock fingerprint to equal the current one. Any lock change, even an additive one, therefore affects reviews analysed before it. This matters when `feature/nma` merges into `main`. Proposed fix before Phase 6, for PM decision: compare the R version and the versions of the packages each analysis actually used (stored in its result record) with the current lock, instead of the whole-lock fingerprint. |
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

Decision 4, the real NMA question for Phase 5, is still open. It is asked before Phase 5.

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
