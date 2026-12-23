# Abstract Results are built from approved analysis summaries; registration
# wording follows the recorded Human registration gate (PRISMA 2020 item 24a).
`%||b2%` <- function(a,b) if(is.null(a)) b else a
source("web/R/core.R")
src <- readLines("web/R/manuscript.R", warn = FALSE)
grab <- function(name){ s <- grep(paste0("^", name, " <- function"), src); e <- s + which(grepl("^}", src[(s+1):length(src)]))[1]; eval(parse(text=src[s:e]), envir=globalenv()) }
for (n in c("web_c2_9b_one","web_c2_9b_is_prop","web_c2_9b_measure","web_c2_9b_is_dta","web_c2_pct","web_c2_num2","web_c2_9b_unit","web_c2_lcfirst","web_c2_9b_quant_abstract","web_c2_9b_registration","web_c2_9b_registration_text")) grab(n)
an <- list(
  a1=list(plan=list(role="PRIMARY",outcome="Postoperative AKI (RCTs)",timepoint="Up to 7 days",effect_measure="RR"),
          result=list(summary=list(studies=4,effect_measure="RR",pooled_effect=0.5970,lower_ci=0.2953,upper_ci=1.2075,p_value=0.102,i2=75.4))),
  a2=list(plan=list(role="SECONDARY",outcome="Atrial fibrillation (RCTs)",timepoint="30 days",effect_measure="RR"),
          result=list(summary=list(studies=2,effect_measure="RR",pooled_effect=1.055,lower_ci=0.803,upper_ci=1.387,p_value=0.24,i2=0))))
t <- web_c2_9b_quant_abstract(list(source=list(analyses=an)))
stopifnot(grepl("For postoperative AKI (RCTs) (up to 7 days; 4 studies), the pooled RR was 0.60 (95% CI 0.30", t, fixed = TRUE),
          grepl("Secondary analyses: Atrial fibrillation (RCTs) (2 studies): RR 1.05", t, fixed = TRUE) || grepl("RR 1.06", t, fixed = TRUE),
          grepl("I² 0% (fewer than three studies).", t, fixed = TRUE), !grepl("###", t, fixed = TRUE))
s0 <- list(registration_record=list(status="Not registered", reason="Internal methods evaluation."))
stopifnot(grepl("not prospectively registered (reason recorded by the review team: Internal methods evaluation)", web_c2_9b_registration_text(s0), fixed = TRUE),
          identical(web_c2_9b_registration_text(s0, TRUE), "Registration: The review protocol was not registered."))
s1 <- list(registration_record=list(status="Registered", registry="OSF", identifier="https://osf.io/abcde"))
stopifnot(grepl("registered in OSF (https://osf.io/abcde)", web_c2_9b_registration_text(s1), fixed = TRUE))
s2 <- list(registration=list(id="CRD420251234567"), registration_record=list(status=""))
stopifnot(identical(web_c2_9b_registration_text(s2, TRUE), "Registration: PROSPERO CRD420251234567."))
s3 <- list(registration_record=list(status="In progress", registry="PROSPERO"))
stopifnot(grepl("identifier pending", web_c2_9b_registration_text(s3, TRUE), fixed = TRUE))
cat("manuscript_abstract_registration: PASS\n")
