## E3 rank 30: Forster & Neugebauer (2024, Sociological Science), supplement Table S7, FS column.
## IRW table: forster_2024_hiring_vignettes (480 recruiters x 8 vignettes, one profile per task).
##
## STEP-ONE SPECIFICATION (from supplement Table S7 and the authors' deposited OSF code
## "01_code/03_models.do", read only, in ~/.cache/.../deposits/rank_030/x/; written before any run):
##   Authors: regress invitation_dich b2.fs_applicant_education i.fs_applicant_female
##     b2.fs_achievement b2.fs_ses b1.occupational_field i.applicant_migration i.wave, cluster(ID)
##   Outcome: invitation_dich (IRW `choice`, 1 = invite, from the final invitation screen).
##   Estimator: OLS (linear probability), constant reported.
##   Regressors / baselines: education (ref Abitur), gender (ref Male), achievement (ref
##     Intermediate), SES (ref Intermediate), occupational field (ref code 1 = Electronics; IRW
##     cov_occupational_field), ethnicity (ref German), wave (ref 1 = spring 2022; IRW cov_wave).
##     Field of study (nested within the some-college level) is not in the model.
##   Sample: all 3,840 vignettes, no restriction. Weights: none.
##   SE: Stata cluster(ID) = CR1 with Stata small-sample factor (estimatr se_type = "stata").
## STEP TWO: unweighted LPM of choice on the five vignette attributes only (education, gender,
##   ethnicity, SES, achievement; same baselines; study field omitted as it is nested in education),
##   respondent-clustered CR1 SEs. Step-2 rows only for attribute targets.
## CHANGE LOG: (2026-11-15) cause_guess column filled in the results file after 14_e3_compare.py
##   ("analysis" for discrepant rows, blank otherwise); no change to the specification or estimates.
suppressMessages({library(data.table); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/forster_2024_hiring_vignettes.csv.gz",
           na.strings = c("NA", ""), colClasses = "character")
d[, y := as.numeric(choice)]
base <- c(attr_education = "Upper secondary high school degree (Abitur)", attr_gender = "Male",
          attr_achievement = "Intermediate (satisfactory)", attr_ses = "Intermediate (skilled worker parents)",
          cov_occupational_field = "Electronics", attr_ethnicity = "German", cov_wave = "1")
for (a in names(base)) { stopifnot(base[[a]] %in% d[[a]]); d[[a]] <- relevel(factor(d[[a]]), ref = base[[a]]) }
tg <- fread("analysis/private/e3/targets_final.csv", colClasses = "character", na.strings = NULL)[rank == "30"]
tg[, term := ifelse(irw_attr == "", "(Intercept)", paste0(irw_attr, irw_level))]
f1 <- as.formula(paste("y ~", paste(names(base), collapse = " + ")))
m1 <- lm_robust(f1, data = d, clusters = id, se_type = "stata")
stopifnot(all(tg$term %in% names(coef(m1))))
r1 <- data.table(target_id = tg$target_id, step = 1L, estimate = coef(m1)[tg$term], se = m1$std.error[tg$term],
                 n_obs = nobs(m1), n_resp = uniqueN(d$id), spec_note = "LPM invitation as authors do-file; CR1 cluster id", cause_guess = "")
at <- grep("^attr_", names(base), value = TRUE)
m2 <- lm_robust(as.formula(paste("y ~", paste(at, collapse = " + "))), data = d, clusters = id, se_type = "stata")
s2 <- tg[irw_attr %in% at]
r2 <- data.table(target_id = s2$target_id, step = 2L, estimate = coef(m2)[s2$term], se = m2$std.error[s2$term],
                 n_obs = nobs(m2), n_resp = uniqueN(d$id), spec_note = "LPM AMCE attributes only; CR1 cluster id", cause_guess = "")
res <- rbind(r1, r2); res[, `:=`(estimate = signif(estimate, 6), se = signif(se, 6))]
print(res[, 1:6])
fwrite(res, "analysis/out/e3_results/rank_030.csv")
