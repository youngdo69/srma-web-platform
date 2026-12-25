# Kaplan–Meier Reconstruction (KM-IPD) — Implementation Plan

Status: **APPROVED by the PM** (2026-12-25): D1–D4 as recommended, D5 A+B. Phases 1–5 implemented on 2026-12-25; the AI replay fixture and the re-recording of the extraction and discovery replays (paid, small) are pending. See §11 for changes made during implementation.

Note from Phase 1: a small misreading of the curve that the censoring can absorb is not detectable from the numbers at risk; the overlay with the PDF figure (§4.5) is the guard for it. A misreading that the risk table contradicts gives WARN or FAIL.
Workspace: `SRMA-Web-Platform_nma`, branch `feature/km-reconstruction`.

This plan follows the PM Governance Rule (2026-11-24). Sections 1–6 give its six required items.

---

## 1. Feature need

Time-to-event reviews (survival, mortality, recurrence, reintervention) pool hazard ratios. Many eligible studies do not report a hazard ratio for the review's comparison but do show a Kaplan–Meier curve with numbers at risk. The accepted method recovers approximate individual participant data from the published curve (Guyot et al., BMC Med Res Methodol 2012;12:9) and estimates the hazard ratio from it. Without this, such studies are excluded or reported only narratively. This affects reviews of prognostic factors, treatments and exposures alike.

## 2. Limitation of the current implementation (checked in code)

| Area | Current behaviour | File |
|---|---|---|
| Extraction | Outcome rows hold one effect estimate with its CI, or arm-level counts/means. There is no field for curve coordinates, numbers at risk or the time unit of a figure. | `config/data_extraction_schema.yml`, R/25 |
| Policy | "Never calculate or impute during extraction" (TASK-013) and the PM rule that effect sizes are never typed by the user (2026-12-22). A derived HR must therefore come from source-extracted, human-verified inputs, through a deterministic step. | schema `missing_value_policy`, memory rule |
| Derivation | R/26 already rebuilds DTA 2x2 tables deterministically after verification, but has no time-to-event derivation. | R/26 |
| Analysis | R/27 pools reported HRs (log scale, SE from the CI). It cannot tell a reconstructed HR from a reported one, so no sensitivity analysis excludes reconstructed values. | R/27 |
| Verification | The verification screen shows values and the PDF location as text. It cannot show a curve or compare a reconstruction with the published figure. | `web/ui/evidence.R` |
| Packages | `survival` (recommended package) is installed in both runtimes. `IPDfromKM`, `pdftools` and `magick` are not installed. No new package is needed: the Guyot algorithm is about 150 lines of R. | renv library, `web/.library` |

## 3. Applicability across projects

Any review that pools a two-group time-to-event comparison: treatment vs control, exposure vs none, prognostic factor present vs absent. The figure may start at time zero or at a landmark. Nothing topic-specific enters the code. Planned limits for v1 (stated in the manuscript when used):
- Two groups per reconstruction. A three-group figure contributes the pair the analysis needs.
- Hazard ratio from a Cox model on the reconstructed data. Restricted mean survival time (RMST) is a later phase.
- One curve per group per outcome. Curves of cumulative incidence (1 − S) are accepted and converted.

## 4. Minimum code change (design)

### 4.1 Key decision: a reconstructed HR is a derived reported effect

The reconstruction happens in R/26, after human verification, in the same way as the DTA 2x2 rebuild. The result is an ordinary `reported_effect` HR row with its CI. It carries a derivation marker: `effect_source = "KM_RECONSTRUCTED"`, the method and the inputs used. R/27 and the steps after it need only a small branch: a sensitivity analysis without reconstructed HRs, and a note in the tables and the manuscript.

Rejected alternatives:
- Reconstruction at extraction time (R/25). This would break the TASK-013 rule. The AI would also be computing a result instead of copying source values.
- A separate KM analysis module with pooled IPD (one-stage). This is more work, and pooling reconstructed IPD across studies is a later, optional analysis.

### 4.2 Data (schema, R/25, Web discovery)

- New data type `km_curve` for an outcome row whose source is a Kaplan–Meier figure.
- New outcome fields, extracted only as shown in the figure:
  - `km_figure_location`: page and figure number.
  - `km_time_unit`, `km_time_origin`: start or landmark, as labelled.
  - `km_y_scale`: survival or cumulative incidence, as a probability or in %.
  - `km_group_labels`: which curve is intervention or factor present, and which is comparator.
  - `km_points`: JSON, per group, a list of (time, value) points read from the curve. These are the step corners, plus points at least every axis tick.
  - `km_numbers_at_risk`: JSON, per group, the risk table times and counts, exactly as printed.
  - `km_total_n` and `km_total_events` per group, when reported in the text or table.
  - `km_coordinate_source`: `AI_EXTRACTED` or `RESEARCHER_DIGITIZED`.
- R/25 prompt rule: copy what is printed; read the points from the curve and record the axis scale. Never estimate a hazard ratio from the figure.
- **Option B:** for each group, the researcher may upload a two-column CSV (time, survival), for example from WebPlotDigitizer. It replaces the AI points for that group; numbers at risk stay as extracted and verified. The upload is stored as a project artifact with its checksum, so the source of every point is recorded.

### 4.3 Reconstruction (new `R/utils/km_reconstruction.R`, called by R/26)

- Input checks: points within [0, 1]; time and survival monotone after cleaning (small reading noise is corrected by isotonic adjustment and recorded in the note); a risk table that starts at the first time and does not increase; group sizes match.
- Guyot 2012 algorithm per group: intervals between risk-table times; estimate censoring per interval; events at each step; iterate until the numbers at risk match. When `km_total_events` is reported, the last interval is adjusted to match it, as in the published algorithm.
- Effect: a Cox proportional hazards model on the two reconstructed groups gives the HR and Wald 95% CI, with the direction set by `km_group_labels`. A Grambsch–Therneau test of proportional hazards is reported as a note, without changing the estimate.
- Checks written to the row note: reconstructed vs printed numbers at risk at each time; reconstructed vs reported total events; and maximum absolute difference between the reconstructed KM and the extracted points. Thresholds set a status: PASS, WARN (shown to the researcher) or FAIL (row not used).
- Deterministic: the same inputs give the same output (no random seed used).

### 4.4 Statistics and further analyses (R/27, R/28, R/29)

- R/27 pools the reconstructed HR like a reported HR (log HR, SE from the CI).
- When an analysis group mixes reported and reconstructed HRs, a sensitivity analysis without reconstructed HRs is added automatically. It uses the existing sensitivity framework.
- Study-level priority within a row set (§10 D3): a reported HR for the review's comparison is used first; a reconstruction is used only when no HR is reported, unless the researcher chooses otherwise with a reason.

### 4.5 Verification screen (Web, step 5)

For each KM row:
- **Overlay plot:** the reconstructed KM curves (lines) over the extracted points (dots), drawn with the risk table underneath.
- **Source link:** "Open figure in the PDF" opens the PDF at the figure page beside the plot.
- **Coordinate source:** per group, "AI points" or "Uploaded CSV". There is an upload control per group and the check results in plain language.
- **Verification:** the researcher marks the row Verified or Needs clarification, as for every other row. A FAIL status cannot be verified.

### 4.6 Tables, certainty and manuscript

- Study tables mark a reconstructed HR with a footnote: "HR estimated from the published Kaplan–Meier curve (Guyot 2012)".
- GRADE: no automatic change. The note on the certainty card lists the studies with reconstructed HRs, for the risk-of-bias and imprecision judgements.
- Methods sentence, used only when a reconstruction contributes: "When a study did not report a hazard ratio, individual participant data were reconstructed from the published Kaplan–Meier curves and numbers at risk (Guyot et al. 2012), and the hazard ratio was estimated with a Cox model; a sensitivity analysis excluded these estimates."
- R/40 numeric checks treat the reconstructed HR as a derived value with its inputs.

## 5. Targeted tests (project-neutral fixtures)

- **`km_engine`** (scientific runtime):
  - Simulation: two exponential groups with a known HR (for example 0.6, n = 200 per group, uniform censoring). Compute the true KM curve and risk table, take the step corners as points, reconstruct, and compare.
    - Hazard ratio: |log HR reconstructed − log HR from the true IPD| < 0.05.
    - Numbers at risk: they match.
    - Curve: the maximum difference is below 0.02.
  - Robustness: rounded readings (2 decimals), sparse points (every tick only), cumulative-incidence input, landmark origin and a reported total-events constraint.
  - Refusals: increasing survival, an increasing risk table, mismatched groups, and points outside [0, 1].
  - Determinism: two runs give identical output.
- **`km_r26_r27`:** a KM row becomes a `reported_effect` HR with `effect_source`. It pools with reported HRs, and the sensitivity analysis without it is added.
- **`km_web`:** extraction fields, CSV upload replacement with checksum, the overlay plot, the FAIL guard, the Methods sentence and the Korean text.
- **AI replay:** a synthetic PDF with a drawn KM figure and a risk table (made from the simulation), recorded once live (cents), then replayed.
- **Regression:** b2_e2e, the HR pooling tests, the manuscript tests and the full suite.

## 6. Expected AI, API and validation cost

- **Development:** no paid AI except one live recording of the synthetic KM PDF (cents).
- **Real review:** one extraction call per KM figure, the same scale as other extraction.
- **Paid R/40 check:** none during development; the existing batched pre-submission check covers it.

## 7. Screens and wording (plain language)

- **Step 5 row title:** "Survival curve (Kaplan–Meier) — hazard ratio will be estimated from the curve".
- **Check results:**
  - "The rebuilt curve matches the figure (largest gap 0.01)."
  - "Numbers at risk match at every time point."
  - "Warning: the rebuilt curve differs from the figure by up to 0.06 at 24 months. Check the points or upload a digitized CSV."
- **Upload:** "Upload digitized points for this group (CSV: time, survival)".
- Korean text for every new string.

## 8. Phases and exit criteria

| Phase | Content | Exit |
|---|---|---|
| 1 | `R/utils/km_reconstruction.R` and `km_engine` | Simulation tolerances met; refusals; determinism |
| 2 | Schema fields, R/25 prompt, Web discovery kind, CSV upload (B) | Replayed AI extraction of the synthetic KM PDF fills the fields; the upload replaces the points with a checksum |
| 3 | R/26 derivation, R/27 pooling and sensitivity analysis | `km_r26_r27` passes; existing HR tests unchanged |
| 4 | Verification screen (overlay, PDF link, FAIL guard) | `km_web` passes; checked by eye in the running app |
| 5 | Tables, GRADE note, Methods sentence, R/40 contract | Manuscript tests pass; full suite green |

## 9. Risks and how they are handled

- **AI reading error:** the overlay plot and the numbers-at-risk check show it, the CSV upload (B) corrects it, and a FAIL status cannot be verified.
- **Non-proportional hazards:** reported in the note; RMST is a later phase.
- **Reconstruction bias:** a published, validated method, a sensitivity analysis without reconstructed HRs, and transparent reporting.
- **Scope creep:** v1 stops at two-group HR; IPD pooling and RMST are separate later plans.

## 10. PM decisions (approved 2026-12-25)

- **D1 — algorithm:** an own implementation of Guyot 2012, validated by simulation. **Recommended.** The alternative is installing the `IPDfromKM` package.
- **D2 — effect from the reconstructed data:** Cox HR with Wald 95% CI, and a proportional-hazards test reported as a note. **Recommended.** RMST comes later.
- **D3 — priority:** a reported HR comes first, and a reconstruction is used only when none is reported. A sensitivity analysis without reconstructed HRs is added automatically. **Recommended.**
- **D4 — check thresholds:**
  - PASS: largest curve gap ≤ 0.03 and numbers at risk within 1.
  - WARN: up to 0.06.
  - FAIL: above 0.06.
  - **Recommended.**
- **D5 — coordinate source:** A+B (AI points, replaceable by a researcher-digitized CSV per group). **Decided by the PM on 2026-12-25.**

## 11. Changes made during implementation (2026-12-25)

- **Field format.** Points and numbers at risk are text pairs `time,value; time,value; ...` (not JSON), so they can be checked and corrected by hand in the verification form. Six AI fields: `km_time_unit`, `km_y_scale`, `km_intervention_points`, `km_comparator_points`, `km_intervention_at_risk`, `km_comparator_at_risk`. The figure goes in the existing `source_location`; reported totals go in `intervention_events`/`comparator_events` and `intervention_total`/`comparator_total`. `km_coordinate_source` is a human-only field (AI-read, or the uploaded CSV with name, point count and SHA-256). A time-origin field was not added: a landmark curve that starts below 1 is rescaled and noted.
- **Prompt.** R/25 prompt v6, rule 7h; Kaplan-Meier rows are marked unadjusted. PDF discovery keeps curve-only comparisons as `time_to_event` results.
- **Automatic sensitivity analysis (§4.4).** In the Web app every analysis is a plan the researcher approves, and a sensitivity analysis is a linked subset of an approved main analysis. R/26 therefore does not add analysis sets. Instead the analysis step shows a note when a group holds rebuilt HRs and offers two suggestions: "reported hazard ratio first" (D3) and "sensitivity analysis without rebuilt hazard ratios". The researcher saves and approves them.
- **FAIL handling.** R/26 stops with a plain message for a row that cannot be rebuilt or fails; verification already refuses such a row.
- **Detectability.** A small misreading that censoring can absorb is not visible in the numbers at risk; the overlay in the verification box is the guard.
- **R/40.** No change: R/40 reads study effects from the R/27 outputs, which carry `effect_source = KM_RECONSTRUCTED`.
- **Methods text.** Names "the Guyot algorithm" without a formal citation, because references come only from verified literature; the authors add the reference.
- **Tests.** `km_engine` and `km_r26_r27` (scientific runtime), `km_web` and `km_manuscript` (app runtime).
