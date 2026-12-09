# Pending engine changes

These patches change hash-pinned scientific engine files under `R/`. They are not
applied in this release, because changing an `R/` file changes the registered
engine ID, and Final QC requires a release acceptance for that engine ID.
Apply them only as part of a new engine release: update
`web/docs/engine-source-manifest.json`, the overlay `base_manifest_sha256`, and
record the release acceptance.

## R40_provenance_copy_denominators.diff (2026-12-06)

Problem: R/40 derives the "total participants across both groups" fact only when
an analysis has exactly two group-denominator columns. Verified data keep the
same counts three times (`intervention_total`, `human_verified_intervention_total`,
`final_intervention_total`), plus empty `*_n` columns. So no total was ever
derived, and a correct manuscript sentence such as "1148 participants" failed
the numeric check.

Fix: `distinct_denominator_columns()` drops empty columns and counts copies
whose names differ only by a provenance prefix (`final_`, `human_verified_`,
`verified_`, `original_pdf_`, `original_ai_`, `original_`, `extracted_`, `raw_`)
and whose values are identical as one column. Copies with different values stay
separate, so no total is derived from conflicting data. Groups whose counts happen
to be equal are not merged, because only same-named columns are compared. The
patch includes an engine self-test.

Checked on the SGLT2i/AKI review data: 12 denominator columns became 2, and the
totals were 1148 (four RCTs, primary AKI) and 2605 (three cohorts), matching
Table 1.
