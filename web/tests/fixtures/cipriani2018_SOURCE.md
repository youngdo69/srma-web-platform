# cipriani2018_arms.csv: source and licence

**Source.** Cipriani A, Furukawa TA, Salanti G, et al. "Comparative efficacy and acceptability of 21 antidepressant drugs for the acute treatment of adults with major depressive disorder: a systematic review and network meta-analysis." *Lancet* 2018;391:1357-66.

**Dataset.** "Full dataset for re-analysis", Mendeley Data, version 2, doi:10.17632/83rthbp8ys.2. The file used was `Cipriani et al_GRISELDA_Lancet 2018_Open data.xlsx` (SHA-256 `f3711a6bbfb9d561aaaf5a2fec64507a1655bc608955a8748870a2cc750aecdd`).

**Licence.** The dataset page shows Creative Commons Attribution 4.0 International (CC BY 4.0), https://creativecommons.org/licenses/by/4.0/.

**Changes made (2026-12-19).** Only five columns of the sheet `DATA` were kept, renamed as follows:

| Kept column | Original column |
|---|---|
| `study_id` | StudyID |
| `reported_treatment` | Drug |
| `n_randomised` | No_randomised |
| `responders` | Responders |
| `dropouts_total` | Dropouts_total |

The source marks missing values with `*`. They are written here as empty cells. No other value was changed.

**Use.** This file is a benchmark fixture for the NMA engine test `web/tests/nma_engine_cipriani2018.R`. It is not project data. The authors and the rights holder have not endorsed this toolkit.
