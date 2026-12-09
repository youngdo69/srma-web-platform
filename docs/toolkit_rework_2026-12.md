# Toolkit rework proposals — 2026-12-06

PM approval: 2026-12-06 ("fix all of them"), after the SGLT2i/AKI test drive.
Workspace: `SRMA-Web-Platform_modify/repo` only. No paid AI calls are planned:
each item is verified with project-neutral fixtures and existing tests. The
expected AI/API cost is USD 0 unless a later item says otherwise and the PM
approves it.

Order of work: T7 → T1 → T3 → T4 → T6. The test runner comes first so that every
later change is checked the same way.

Scope decision (PM, 2026-12-06): do not touch the original repository or the
scientific engine (`R/`, hash-pinned). Work only in the web toolkit inside
`SRMA-Web-Platform_modify`. T2 and T5 need engine changes, so they are deferred:
the verified patch stays in `docs/pending_engine_changes/`. They are not worked
around in the web layer, because overriding an engine verdict would break the
fail-closed checks.

## T7. One test runner

- Defect: the web tests need different R versions (4.3.3 with the app library,
  4.6.1 with the renv library) and environment variables
  (`SRMA_R40_TEST_RSCRIPT`, `SRMA_R40_TEST_LIBRARY`, `R_LIBS`). Each run was
  assembled by hand. `qc_r40_phase_c.R` fails in its pairwise Mock case, and
  this failure predates the current work.
- Change: add one runner that sets the runtime per test and prints PASS/FAIL,
  and find and fix the phase_c failure.
- Applies to: every project and developer.
- Test: the runner itself; phase_c passes.

## T2. Engine release procedure and the provenance-copy patch (deferred: engine frozen)

- Defect: `R/` files are hash-pinned and the development overlay rejects `R/`
  entries, so a verified engine defect cannot be shipped. Example: R/40 never
  derives the across-group participant total, because verified data keep three
  identical copies of each group denominator.
- Change: a scripted engine release (new manifest entry, overlay base hash,
  release acceptance record), plus applying
  `docs/pending_engine_changes/R40_provenance_copy_denominators.diff`.
- Applies to: every project whose extraction keeps verified/final copies, which
  is the standard web flow.
- Test: the engine self-test, plus a fixture CSV with copied, conflicting and
  empty columns.

## T5. Derived totals in the numeric check (deferred: engine frozen)

- Defect: a manuscript total of verified counts (for example, total participants
  across included studies) is reported as an "unmatched numeric token".
- Change: canonical facts for sums of verified study-level denominators across
  each analysis and design, with the derivation recorded in the fact's source
  text. No new statistics are computed.
- Applies to: all reviews; PRISMA 2020 asks for participant numbers.
- Test: a fixture with two analyses; the derived totals match and an unrelated
  number still fails.

## T1. Manuscript generator: no placeholder sentences; participant numbers

- Defect: the generated Abstract contains instruction-like text, for example
  "Interpret the approved effect estimates … final author assessment is
  required." and "final executed search details require the canonical search
  record". Participant numbers are not stated in Results, and Results cannot be
  revised.
- Change: build the Abstract Methods, Results and Conclusions sentences from the
  recorded search, the approved analyses and the frozen counts. Add a Results
  sentence with the number of included studies and participants by design. Where
  a value is missing, leave a clearly marked author field, not advice text.
- Applies to: every generated manuscript.
- Test: fixture sources with and without search records; no placeholder phrases;
  the participant sentence uses only frozen values.

## T3. Paid AI cost control in the app

- Defect: approval for paid R/40 is recorded with a command-line script and a
  JSON file. Only a per-call ceiling is enforced, and the project budget was
  tracked by hand.
- Change: an approval panel in the app (model, processing tier, budget), and a
  project-level budget enforced on the server before any billed call. Lower-cost
  (flex) processing is the default where available.
- Applies to: all projects that use paid checks.
- Test: a mock transport; a call above the remaining project budget is refused
  before dispatch.

## T4. Cheaper re-checks after small revisions

- Defect: a one-sentence revision re-sends both AI steps in full (about 150,000
  input tokens each).
- Change: put the shared material (manuscript, frozen evidence) first and the
  step-specific instructions last, so both steps and later re-checks reuse the
  provider's prompt cache, and set a stable cache key. The audit content and the
  fail-closed rules do not change.
- Applies to: all projects.
- Test: the request layout is checked statically; mock calls show the identical
  prefix across steps.
- Outcome (narrowed, 2026-12-06): the step prompts are built in R/40 (engine,
  frozen), so step 1 and step 2 cannot share a prefix without an engine
  change. Done in the web layer: a stable `prompt_cache_key` per project and
  step, and `prompt_cache_retention` (24h for gpt-5.5) from the approval, so
  re-checks of the same step reuse the cache. Deferred engine item T4-E:
  put the shared evidence first and the step instructions last in R/40.

## T6. Screen responsiveness

- Defect: "Check manuscript" shows nothing for about a minute while it prepares.
  The cost dialog disappears after a session reconnect. The Revise editor and the
  status panel can show stale content.
- Change: a visible "Preparing the check…" state; restore the pending
  confirmation after a reconnect; refresh the editor and status after a new
  version or a finished job.
- Applies to: all users.
- Test: Shiny `testServer` cases.
