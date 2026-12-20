# Final QC: an analysis counts as produced by the current runtime when its R
# version and the versions of the packages it used match the current lock.
# Adding packages to the lock must not invalidate earlier analyses.
source("web/load.R")
lock<-jsonlite::read_json("renv.lock");lock_sha<-web_sha("renv.lock")
r<-paste0("R version ",lock$R$Version," (2026-01-01)")
used<-c("metafor","openxlsx","readr","dplyr","tibble","stringr","purrr","tidyr")
pk<-setNames(lapply(used,function(p)lock$Packages[[p]]$Version),used)
old_sha<-"an-earlier-lock-fingerprint-before-netmeta-was-added"
ok<-web_c3_analysis_runtime_current
stopifnot(isTRUE(ok(list(R=r,packages=pk,lock_sha256=old_sha),lock,lock_sha)))
cat("PASS: an analysis run before packages were added to the lock stays current\n")
bad<-pk;bad$metafor<-"0.0-1"
stopifnot(!ok(list(R=r,packages=bad,lock_sha256=lock_sha),lock,lock_sha),
  !ok(list(R=r,packages=c(pk,list(notinlock="1.0")),lock_sha256=lock_sha),lock,lock_sha),
  !ok(list(R="R version 4.3.3 (2024-02-29)",packages=pk,lock_sha256=lock_sha),lock,lock_sha),
  !ok(list(packages=pk),lock,lock_sha))
cat("PASS: a changed package version, an unknown package or another R version is not current\n")
stopifnot(isTRUE(ok(list(R=r,lock_sha256=lock_sha),lock,lock_sha)),!ok(list(R=r,lock_sha256=old_sha),lock,lock_sha),
  !ok(list(R=r,packages=list(),lock_sha256=old_sha),lock,lock_sha))
cat("PASS: records without a package list keep the whole-lock fingerprint comparison\n")
# JSON-read records (lists of length-one values) behave the same.
j<-jsonlite::fromJSON(jsonlite::toJSON(list(R=r,packages=pk,lock_sha256=old_sha),auto_unbox=TRUE),simplifyVector=FALSE)
stopifnot(isTRUE(ok(j,lock,lock_sha)))
cat("PASS: analysis records read back from JSON are compared the same way\n")
