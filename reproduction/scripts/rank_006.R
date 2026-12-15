## E3 rank 006 -- kreps_2020_covid_vaccine; target: Table 3, Model 1 (Kreps et al. 2020, JAMA Netw Open)
##
## STEP-ONE SPECIFICATION (written from the article and the authors' .do file before any run)
##   Estimator : OLS (linear probability) AMCE, all 7 attributes entered together as dummies,
##               no covariates (Model 1).  Stata: reg vaxbin i.efficacy_n ... i.endorsed_n,
##               robust cluster(respondent)   (kreps_etal_vax_acceptance_replication.do, l.62)
##   Outcome   : choice (= vaxbin; 1 if the profile was chosen; opt-out "neither" = 0 on both
##               profiles, kept in the sample).
##   Baselines : efficacy 50%; duration 1 year; major side 1 in 10,000; minor side 1 in 10;
##               FDA approved and licensed; origin United States; endorsed President Trump.
##   Sample    : all 19,710 profile rows (1,971 respondents x 5 tasks x 2 profiles); no restriction.
##   Weights   : none (none in the article or .do file).
##   SE        : respondent-clustered, Stata CR1 small-sample correction (estimatr se_type="stata").
##               Published uncertainty is a 95% CI (estimate +/- 1.96*se ... t-based in Stata;
##               compare script converts CI to se with z).
## STEP TWO: unweighted LPM AMCE, respondent-clustered CR1 SEs, all attributes, same baselines.
##   Identical to step one for this design (step one is already the standardized estimator).
## CHANGE LOG (after first run): no specification change.  Added cause_guess for rows whose
##   class is not exact: every printed estimate and 95% CI bound is reproduced at the printed
##   decimals, so the gap is rounding of the published CI (se implied by a 2-decimal CI is coarse).
suppressMessages({library(data.table); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/kreps_2020_covid_vaccine.csv.gz",
           na.strings = c("NA", ""))
base <- c(attr_efficacy = "50%", attr_duration = "1 year", attr_majorside = "1 in 10,000",
          attr_minorside = "1 in 10", attr_fda = "approved and licensed",
          attr_origin = "United States", attr_endorsed = "President Donald Trump")
for (a in names(base)) d[[a]] <- relevel(factor(d[[a]]), ref = base[[a]])
f <- as.formula(paste("choice ~", paste(names(base), collapse = " + ")))
m <- lm_robust(f, data = d, clusters = id, se_type = "stata")
tg <- fread("analysis/private/e3/targets_final.csv", colClasses = "character", na.strings = NULL)
tg <- tg[startsWith(target_id, "006-")]
co <- coef(m); se <- m$std.error
out <- rbindlist(lapply(seq_len(nrow(tg)), function(i) {
  nm <- paste0(tg$irw_attr[i], tg$irw_level[i])
  rbindlist(lapply(1:2, function(s) data.table(target_id = tg$target_id[i], step = s,
    estimate = unname(co[nm]), se = unname(se[nm]), n_obs = m$nobs, n_resp = uniqueN(d$id),
    spec_note = if (s == 1) "LPM AMCE all attrs; CR1 cluster id; unweighted (Model 1)"
                else "standardized LPM AMCE = step 1", cause_guess = "")))
}))
pub <- tg[, .(target_id, lo = as.numeric(ci_low), hi = as.numeric(ci_high), pe = as.numeric(estimate),
             dl = nchar(sub(".*\\.", "", ci_low)), dh = nchar(sub(".*\\.", "", ci_high)))]
out <- merge(out, pub, by = "target_id")
out[, ok := round(estimate, 2) == pe & round(estimate - 1.96 * se, dl) == lo & round(estimate + 1.96 * se, dh) == hi]
out[, exactish := abs(estimate - pe) <= 0.005 & abs(se / ((hi - lo) / 3.92) - 1) <= 0.05]
out[ok == TRUE & exactish == FALSE, cause_guess := "rounding: printed estimate and CI reproduce at printed decimals"]
out[ok == FALSE, cause_guess := "unresolved"]
out <- out[, .(target_id, step, estimate, se, n_obs, n_resp, spec_note, cause_guess)]
setorder(out, step, target_id)
fwrite(out, "analysis/out/e3_results/rank_006.csv")
print(out[step == 1, .(target_id, round(estimate, 4), round(se, 4))])
