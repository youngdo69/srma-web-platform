# PM Governance Rule — 2026-11-24

Manage Universal Software Development and Project-specific Scientific Validation
as independent work. The software acceptance and Release Candidate criteria are
verified behavior, reproducibility, integrity, and the applicable operational
checks. Track each manuscript's completion and submission readiness in its own
research project. Use its existing Web workflow and Human Decision
processes for Protocol, search evidence, Study Selection, Outcome, RoB, GRADE,
R/40 Scientific QC, and final Manuscript Approval. Preserve researcher authority
over scientific judgments and record those decisions with verifiable provenance.

Change Toolkit code only for an objectively reproduced shared software defect
or a reusable feature requirement explicitly approved by the PM. Each new
development proposal must describe the reproducible defect or feature need,
the limitation of the existing implementation, applicability across projects,
the minimum code change, the targeted test using a project-neutral fixture,
and the expected AI, API, and validation costs. Preserve approved Scientific R
calculations, Canonical Data, Versions, Provenance, and Human Decisions. Keep
validation scoped to the affected behavior and avoid unnecessary repeat tests,
full pipeline reruns, and project-specific hardcoding. Paid AI calls require
explicit approval.

# PM Universal Toolkit development policy — 2026-11-23

- Preserve the reusable P5-UX Evidence Mapping, Human Confirmation, version and checksum validation, approval history, and fail-closed behavior.
- Scope new Toolkit work to behavior that multiple independent SR-MA projects can reuse. Select applicable behavior from each project's protocol, configuration, and canonical evidence. Keep disease, study design, intervention, outcome, study identity, and PDF page values in project inputs.
- Investigate a defect observed in one project as a Toolkit task only when its cause lies in shared architecture. Fix the shared cause and verify the affected behavior with a project-neutral fixture.
- Handle interpretation of individual papers, verification of individual PDF pages, and assessment of outcome eligibility in the researcher's project review. End development and repeat validation centered on these individual items.
- Preserve canonical approvals and scientific provenance. Keep Human input, AI calls, code changes, and validation runs to the minimum required for the shared behavior.

# RC28.25.9BCD.6.3.11 authorization — 2026-11-21

The feature-branch follow-up to the verified RC28.25.9BCD.6.3.10 stable checkpoint is limited to approved canonical evidence reuse and the Final QC review interface. Preserve the scientific engine, existing approvals and release gates. This task does not advance reference-review or deployment phases.

# PM WEB-015/016/017 authorization — 2026-09-30

WEB-015 through WEB-017 are authorized as the final Web-platform hardening, beta-integration and production-release sequence. Optimize for a user-friendly Web service and minimal repeat validation. The canonical scientific engine is treated as the established source of truth and is not broadly retested; only Web changes receive targeted validation. Final delivery will be a complete integrated source archive plus Git bundle.

# PM C4 authorization — 2026-09-29

Approved C3 `255932c68ced6cfd3416e96dea1b9c79e26db8ff`. Implement WEB-014 Download Center / release packaging only. Optimize for a user-friendly Web workflow and minimal duplicate testing. Canonical scientific engine validation is not repeated in this phase. Stop before WEB-015.

# PM C3 authorization — 2026-09-27

Approved C2 153b8fb. Implement WEB-013 only in isolated web/block-c3. Scientific release requires actual canonical runtime and PostgreSQL acceptance. Preserve prior checkouts; stop before WEB-014.

# PM C2-001 authorization — 2026-09-27

Approved C1 045ce28. Implement WEB-012 only in isolated web/block-c2; preserve canonical science, upstream approvals and prior checkouts. Stop before WEB-013. Deliver C2-001 incremental bundle and PM report.

# PM C1 v1.0 authorization — 2026-09-27

Approved B2 17edbfd. Implement WEB-011 only in isolated web/block-c1. Preserve earlier checkouts and canonical scientific methodology. Stop before WEB-012.

# PM B2 v1.1 authorization — 2026-09-27

Approved B1 fb303704. Implement WEB-009/010 only in a new isolated checkout. Selective salvage allowed; protect all prior checkouts. Stop before WEB-011, preserve scientific source and explicit Human Gates.

# PM-authorized B1 strategy update — 2026-09-27

Block A at 50f1e3b is PM APPROVED. Continue through B0 hardening and WEB-005–008 under Autonomous Block B1 Master Mission v1.0. Stop before WEB-009. Preserve the architecture and scientific baseline; dependency baseline changes require PM review. This supersedes the earlier WEB-005 deferral only within the approved B1 scope.

# PM-authorized strategy update — 2026-09-26

The current explicit PM charter authorizes Autonomous Block A (WEB-000 through WEB-004) on the supplied canonical snapshot. This supersedes the historical frontend deferral below for this block only. Preserve the scientific engine and all Human Gates. WEB-005 and production deployment remain out of scope. Historical research-review completion is not asserted by this update.


# Universal SR-MA Harness Project Roadmap

## 1. Project Objective

The objective of this project is to develop a reusable, reproducible, and user-friendly universal harness for conducting systematic reviews and meta-analyses from protocol development through final manuscript preparation.

The current systematic review on SGLT2 inhibitors in patients undergoing cardiac surgery will serve as the reference implementation.

The reference review supplies workflow examples and requirements. Software
development and release decisions use the software acceptance criteria, while
the reference manuscript follows its own scientific review and approval process.

---

## 2. Core Development Strategy

This project follows a hybrid development strategy:

1. Advance the reference systematic review through its Scientific Workflow and Human Decision processes.
2. Introduce only the minimum configuration layer needed to prevent further topic-specific hardcoding.
3. Expand the configuration schema gradually as real workflow requirements emerge.
4. Universalize supported workflows as shared requirements and verification evidence become available.
5. Validate the universal harness with methodologically different, representative project fixtures.
6. Develop the user-facing frontend only after the configuration schema and pipeline are stable.

The project must not attempt premature full universalization before the complete SR-MA workflow has been tested.

---

## 3. Authoritative Development Sequence

Use the phases below to track software prerequisites. Phase 2 tracks the
reference project's scientific work and can proceed alongside software phases.

### Phase 1 — Minimal Configuration Layer

1. Create `config/project_config.yml`.
2. Create shared configuration and path utilities.
3. Refactor only the necessary topic-specific elements in R/16–R/18.
4. Move file naming, review title, project ID, and exclusion reasons into the configuration file.
5. Do not yet redesign the entire R/11–R/18 workflow.

### Phase 2 — Complete the Current Reference Review

6. Complete title and abstract screening.
7. Complete conflict resolution.
8. Complete full-text screening.
9. Generate final eligibility decisions and exclusion reasons.
10. Generate PRISMA counts and the PRISMA 2020 flow diagram.
11. Prepare the data-extraction workbook.
12. Validate extracted study data.
13. Complete risk-of-bias assessment.
14. Define outcomes and effect measures.
15. Calculate effect sizes.
16. Perform the primary meta-analysis.
17. Perform heterogeneity, sensitivity, subgroup, and meta-regression analyses where appropriate.
18. Perform publication-bias analyses where appropriate.
19. Generate publication-ready forest plots, funnel plots, tables, and supplementary outputs.
20. Generate GRADE or certainty-of-evidence assessments where appropriate.
21. Draft the Results section.
22. Draft and complete the final manuscript.

### Phase 3 — Universalization

23. Search the entire repository for topic-specific hardcoding.
24. Remove terms such as SGLT2, cardiac surgery, dapagliflozin, empagliflozin, and topic-specific filenames from generic R scripts.
25. Move all topic-specific information into configuration files or structured input files.
26. Refactor repeated logic into reusable utility functions.
27. Finalize the universal `project_config.yml` schema.
28. Create configuration validation rules.
29. Ensure each pipeline step can be executed independently and resumed after failure.
30. Ensure all reports and workbooks are generated from configuration and input data rather than hardcoded text.

### Phase 4 — Cross-Topic Validation

31. Select a representative project configuration and fixture that differ meaningfully from the reference workflow.
32. Create a new project configuration without changing generic R code.
33. Verify the supported software workflow with the second configuration and fixture.
34. Document failures, assumptions, and topic-specific dependencies.
35. Resolve reproduced shared defects and verify the affected routes with project-neutral targeted tests.

### Phase 5 — Frontend Development

36. Develop a Shiny-based frontend.
37. Collect topic, review framework, PICO or PECO, eligibility criteria, database selection, exclusion reasons, search concepts, and naming rules through guided questions.
38. Validate user input before project creation.
39. Automatically generate `config/project_config.yml`.
40. Allow Embase and CENTRAL RIS uploads.
41. Display pipeline status, warnings, missing inputs, and errors.
42. Allow users to run individual steps or resume the pipeline.
43. Provide downloadable search strategies, reports, datasets, workbooks, figures, and manuscript outputs.

### Phase 6 — One-Command Universal Pipeline

44. Implement a pipeline runner.
45. Support commands equivalent to:

    * initialize project
    * validate configuration
    * generate searches
    * validate searches
    * import records
    * deduplicate
    * prepare screening
    * prepare extraction
    * run meta-analysis
    * generate reports
    * generate manuscript
46. Add automated tests and example projects.
47. Complete documentation and installation instructions.

---

## 4. Reference Review Snapshot

This snapshot records the early reference-review workflow. Consult
`PROJECT_STATUS.md` for the current software and project validation status.

Completed or substantially developed:

* Search-strategy generation
* Search-strategy validation
* PubMed testing and downloading
* Embase live-search documentation
* CENTRAL live-search documentation
* PubMed, Embase, and CENTRAL import
* Record merging and deduplication
* Title and abstract screening workbook generation

Current next task:

* Complete title and abstract screening using two independent human reviewers.
* Import reviewer decisions.
* Identify and resolve disagreements.
* Prepare the full-text screening workflow.

---

## 5. Current Reference Topic

The current reference implementation is:

**Effects of SGLT2 Inhibitors on Outcomes in Patients Undergoing Cardiac Surgery**

This topic is used to discover and validate all workflow requirements.

It must not permanently determine the architecture of the final universal harness.

---

## 6. Configuration Policy

`config/project_config.yml` will gradually become the source of all topic-specific settings.

Generic R scripts should eventually read, rather than hardcode:

* project title
* project ID
* short name
* review framework
* PICO or PECO
* eligibility criteria
* databases
* search concepts
* exclusion reasons
* reviewers
* outcomes
* effect measures
* analysis methods
* output names
* file paths
* manuscript settings

During the reference-review phase, only settings that are already stable should be moved into the configuration file.

Do not overdesign the configuration schema based on hypothetical future requirements.

---

## 7. Development Rules

### 7.1 Preserve the Reference Workflow

Preserve the reference review's approved workflow and data while independent
Toolkit development and software validation proceed.

### 7.2 Prevent New Hardcoding

New scripts should avoid introducing topic-specific text when a simple configuration value can be used.

### 7.3 Preserve Reproducibility

Every pipeline step must:

* use deterministic inputs where possible
* record input and output paths
* record execution date and time
* preserve intermediate data
* produce an execution report or log
* avoid silently overwriting important reviewed data

### 7.4 Preserve Human Review

Title/abstract screening and full-text screening will initially use:

* Reviewer 1
* Reviewer 2
* consensus discussion
* third reviewer adjudication when unresolved

The multi-agent screening approach is deferred and is not part of the current production workflow.

### 7.5 Avoid Premature Frontend Development

Base final Shiny frontend scope on a stable configuration schema and verified
behavior across representative project fixtures.

### 7.6 Maintain Backward Compatibility

When refactoring a working script:

* preserve existing outputs when practical
* document changed filenames or column names
* provide migration instructions
* avoid breaking downstream scripts without updating them

### 7.7 Validate Every Major Output

Each major step must verify:

* required input files exist
* required columns exist
* record counts are internally consistent
* output files were created
* no unexpected records were lost
* errors stop execution with a clear message

---

## 8. Decision Priority

When development choices conflict, use this priority order:

1. Scientific validity
2. Reproducibility
3. Protection against erroneous study exclusion or data loss
4. Continuity of approved research workflows
5. Maintainability
6. Reusability
7. Automation
8. User-interface convenience

Automation must not reduce scientific validity or auditability.

---

## 9. Definition of the Universal Harness

The project will be considered a universal SR-MA harness only when:

1. A new review project can be initialized without editing generic R scripts.
2. Topic-specific information is supplied through configuration or structured frontend input.
3. At least two substantially different SR-MA project configurations pass the supported software workflow using representative fixtures or approved study inputs.
4. Database-specific search strategies can be generated and validated.
5. Records can be imported, standardized, merged, and deduplicated.
6. Screening and full-text review workbooks can be generated.
7. Data extraction and risk-of-bias workflows can be configured.
8. Meta-analysis methods can be selected according to outcome type.
9. Standard figures, tables, PRISMA outputs, and reports can be generated.
10. A manuscript scaffold or draft can be generated from verified outputs.
11. Each step is logged and auditable.
12. The workflow can resume after interruption or failure.

---

## 10. Instructions for Coding Agents

Before generating, editing, or refactoring project code:

1. Read this file.
2. Identify the current development phase.
3. Apply the prerequisites for the relevant software phase and track project scientific milestones independently.
4. Preserve the current reference-review workflow.
5. Do not introduce unnecessary abstractions.
6. Preserve researcher authority over scientific judgments. Use automation to support and record those judgments.
7. Clearly identify any proposed change that alters filenames, directories, schemas, or downstream compatibility.
8. When suggesting a next task, align it with the authoritative development sequence in this document.

This document is the authoritative project roadmap unless the user explicitly revises it.
