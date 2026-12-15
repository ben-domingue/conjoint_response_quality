# E3 rank 056 -- Umit & Schaffer 2022 SPSR, Appendix Table A2 column (1) (Acceptance, no controls; 3 targets).
# Table: umit_2022_wind_turbines.
#
# STEP-ONE SPECIFICATION (written from the appendix and the authors' 02_appendix.Rmd, read only, before any run)
#  - Estimator: OLS, lm(dv_acceptance ~ iv_location + iv_exposure + iv_politicisation, data = df);
#    stargazer default, i.e. classical (iid) OLS standard errors. One vignette per respondent.
#  - Outcome: rating (dv_acceptance, 1-5, "Don't know" already NA by the authors). Rows with NA rating
#    dropped by lm (Observations 3,910).
#  - Coding: iv_location 1 = own canton, iv_exposure 1 = photograph with a wind turbine,
#    iv_politicisation 1 = political parties (baselines: different canton / without turbine / people).
#  - Sample: all respondents with a treatment and non-missing acceptance; no weights (the weighted model
#    is Table A5, not the target). Constant not targeted.
# STEP TWO: lm_robust, CR2 clustered by id (one row per respondent, so = HC2), same coding, unweighted.
# CHANGES AFTER FIRST RUN: none.
suppressMessages({library(data.table); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/umit_2022_wind_turbines.csv.gz", na.strings = c("NA", ""))
d[, loc := as.integer(attr_locality == "own canton")]
d[, expo := as.integer(attr_exposure == "photograph with a wind turbine")]
d[, polit := as.integer(attr_politicisation != "people")]
d <- d[!is.na(rating)]
f <- rating ~ loc + expo + polit
tm <- c("loc", "expo", "polit")
m <- lm(f, d); s <- summary(m)$coefficients
m2 <- lm_robust(f, d, clusters = id, se_type = "CR2")
out <- rbind(
  data.table(target_id = sprintf("056-%03d", 1:3), step = 1, estimate = s[tm, 1], se = s[tm, 2], spec_note = "OLS rating; iid SE"),
  data.table(target_id = sprintf("056-%03d", 1:3), step = 2, estimate = unname(coef(m2)[tm]), se = unname(m2$std.error[tm]), spec_note = "OLS rating; CR2 by id"))
out[, `:=`(n_obs = nrow(d), n_resp = uniqueN(d$id), cause_guess = "")]
setcolorder(out, c("target_id", "step", "estimate", "se", "n_obs", "n_resp", "spec_note", "cause_guess"))
fwrite(out, "analysis/out/e3_results/rank_056.csv")
print(out[, 1:6], digits = 4)
