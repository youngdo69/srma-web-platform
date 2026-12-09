# SR-MA Universal Toolkit — Repository Instructions for Codex

## Mission and priority
Build a universal, scientifically auditable SR-MA R/Shiny platform for medical researchers. **Automation First; Human Input Minimum.** Preserve scientific correctness over convenient UI status. These are durable repository rules, not a mandate to rewrite existing code.

## Non-negotiable scientific and data rules
1. **Human-finalized data are authoritative.** Final Human Study Selection and finalized Outcome Harmonization (labels, operational definitions, actual reported timepoints) prevail over older R/24, R/35, draft, AI, or inferred sources. Reconcile by study ID and evidence version. Preserve both sources and fail closed on conflicts; distinguish studies included in the review from studies available for a particular synthesis.
2. **Do not fabricate or silently infer evidence.** Never invent a 30-day window, comparator, effect estimate, reference, RoB, GRADE, protocol approval, sample size, PRISMA number, or source identity. Do not interpret a missing field as scientific PASS. Preserve verbatim study-specific outcomes and PDFs' provenance.
3. **Approved evidence is reusable, not automatically exculpatory.** Link only when canonical source identity, project, version, approval/finalization, and integrity checks match what the actual registry supports. A verified link does not erase prior `BLOCKED`, `NOT_ASSESSED`, or `WARNING` findings. No implicit QC regrading.
4. **No unnecessary human gates.** Automatically reuse immutable approved protocols, selected studies, analyses, manuscript artifacts, tables, figures, verified references, and QC results. Ask researchers only for truly unresolved scientific judgments or genuinely missing obligatory information. Never ask reapproval of unchanged verified references.
5. **Universal by design.** No hardcoded disease, intervention, device, outcome, study IDs, time windows, effect measure, or study design. Support narrative and quantitative SR-MA as applicable; do not assume all projects have pairwise meta-analysis. Map protocol-driven outcomes, comparative eligibility, PRISMA/SWiM, IPD/NMA extensions as appropriate.
6. **Audit and reproducibility.** Preserve source identifiers, approval provenance, hashes where available, version bindings, original QC findings, and immutable history. Do not rewrite prior user-approved scientific results. Never claim a test or integrity check passed without having run it.

## Researcher-facing UI rules
- Simple Korean descriptions first. Display the outcome, not internal processing: e.g., `자동 확인 완료`, `추가 자료 확인 중`, `연구자 판단 필요`.
- Complete automatic reconciliation before asking the researcher to decide anything. Combine duplicate notices into one clear question per substantive human decision.
- Put rules, `R/40`, hashes, internal paths, debug JSON, technical categories, and original finding lists under **Advanced / Operator Diagnostics**, not the primary Review & Export view.
- Never hide an unresolved scientific blocker, represent a missing assessment as passed, or imply readiness to submit when validation is incomplete.
- No gratuitous confirmation dialogs, refresh instructions, manual version selection, or repeated API calls to load previously stored results. Preserve the existing Version 47 workflow and existing DOCX downloads.

## Scope, repositories, and safe editing
- Discover the **real current source** before editing. Begin with `git status --short`, applicable `AGENTS.md` files, current code paths, and actual registry/data contracts. Source and observed tests outrank historic chats or patch descriptions.
- Work on a feature branch from a verified stable tag; do not implement on the stable tag or casually modify checkpoint history.
- Smallest diff that satisfies the approved task. Read the relevant `web/qc`, `web/R`, `web/adapter`, `web/ui`, and tests first; do not guess function names/signatures.
- Avoid changes to scientific engine `R/`, canonical configurations, database migrations, approved policy/prompt files, `renv.lock`, manifests or dependency pins without a specific proven necessity and explicit approval. No schema migration by default.
- Preserve LF where governed by `.gitattributes`; avoid mass formatting, renaming, rewrites, dependency updates or opportunistic cleanup.
- Never stage or commit `.env`, API keys, credentials, local database files, private PDFs, manuscripts, downloads, logs, backups, patient identifiers, or other runtime/user data. Read credentials only if absolutely essential, never print or exfiltrate them.
- No destructive Git operations (`reset --hard`, `clean`, forced push), remote push, deployment, data migration, external writes or paid AI API calls without explicit user authorization.

## Verification and cost discipline
- Reuse stored QC and approved evidence. Do not run live LLMs or regenerate manuscripts to test a read-only display or reconciliation path.
- Prefer targeted offline fixtures for: approved/correct project-version evidence, unapproved, wrong version/project, missing hash, hash mismatch, conflicting Human Final counts, missing primary outcome, mixed comparator, absent RoB/grade/R40, and stored QC reuse.
- Run only the affected R syntax/tests and narrow integration checks. Do not repeatedly run full pipeline, mass screening, full-text extraction, meta-analysis, manuscript generation, or production setup for a small change.
- Treat a test as **PASS only with captured observed output**; separate mocked evidence from end-to-end operator environment acceptance.
- A development phase ends with a concise Korean report: changed files, exact tests PASS/FAIL, preserved invariants, unresolved issues (if any), and whether a human scientific decision is actually required. Keep deep logs in files, not in the user-facing response.

## Collaboration model
- **Project ChatGPT**: PM / scientific reviewer; scope, research governance, acceptance criteria, and release decisions.
- **Codex in VS Code**: local code discovery, targeted implementation, tests, and proposed diffs.
- **Human researcher**: substantive scientific judgments and authorized release actions only.
- When handed a task file under `docs/codex/`, read it first, complete only its explicit scope, and stop at its acceptance criteria. Don't autonomously start the next phase.
