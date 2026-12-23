# Non-private synthetic input fixture; publication-facing labels are human-readable.
# Runs the C2 chain with publication-facing labels. The release-QC lifecycle needs an
# approved quantitative manuscript (paid R/40 check), so c3_reconciliation.R is not run here.
Sys.setenv(C2_TEST="1",C3_TEST="1",C3_VALID_FIXTURE="1")
source("web/tests/c1_fixture.R")
