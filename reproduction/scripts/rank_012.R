## E3 rank 012 -- yang_2025_nigeria_tax_health; target: Table 2 (Moerenhout, Orgeira Pillai & Yang 2025, JPP)
##
## STEP-ONE SPECIFICATION (from the article pp. 413-417 and the authors' MainAnalysis.R, read
## only, l.17-45 "Figure 1"/"Table 2", before any run)
##   Estimator : OLS of the 5-point rating on dummies for all six attributes together (AMCE).
##   Outcome   : rating (1-5, as stored; Don't know/refused are NA in IRW and drop listwise).
##   Baselines : who = Cooperative or Association; level = N12000-N24,000; deduct = free
##               healthcare; how = cash to tax officer/agent; health coverage = at the moment you
##               start paying (authors relevel healthcov ref=3); perk = kept healthcare when income
##               is lost.
##   Sample    : all respondents with a non-missing sampling weight (authors: subset(!is.na(
##               sampling_weight))), all 3 tasks x 2 profiles.
##   Weights   : article silent for the conjoint regression; authors' code uses
##               weights = sampling_weight -> cov_survey_weight (code resolves the ambiguity).
##   SE        : respondent-clustered, multiwayvcov::cluster.vcov default (CR1:
##               G/(G-1)*(N-1)/(N-K)) = estimatr se_type="stata".
## STEP TWO (standardized): same model unweighted, CR1 clustered by respondent.
## CHANGE LOG (after first run): no specification change.  cause_guess added: step 1 reproduces
##   every printed coefficient and se at 2 decimals (se 0.015-0.018 prints as 0.02), so remaining
##   gaps are rounding; step 2 differs because it drops the sampling weights the authors use.
suppressMessages({library(data.table); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/yang_2025_nigeria_tax_health.csv.gz",
           na.strings = c("NA", ""))
d[, rating := as.numeric(rating)]
base <- c(attr_whotaxpaid = "You would pay the tax to a Cooperative or Association",
          attr_leveltax = "The tax on income would be between N12000 and N24,000",
          attr_deduct = "You would receive free healthcare without the requirement to co-pay a certain amount of the health care cost",
          attr_howtax = "You would pay cash to a tax officer or collecting agent",
          attr_healthcov = "You would receive healthcare at the moment you start paying income tax",
          attr_perk = "If your income is lost, the program would guarantee that you keep healthcare for a certain amount of time")
for (a in names(base)) d[[a]] <- relevel(factor(d[[a]]), ref = base[[a]])
f <- as.formula(paste("rating ~", paste(names(base), collapse = " + ")))
cat("missing weight rows:", sum(is.na(d$cov_survey_weight)), "\n")
d1 <- d[!is.na(cov_survey_weight) & !is.na(rating)]
m1 <- lm_robust(f, data = d1, weights = cov_survey_weight, clusters = id, se_type = "stata")
d2 <- d[!is.na(rating)]
m2 <- lm_robust(f, data = d2, clusters = id, se_type = "stata")
tg <- fread("analysis/private/e3/targets_final.csv", colClasses = "character", na.strings = NULL)
tg <- tg[startsWith(target_id, "012-")]
mk <- function(m, dd, s, note) data.table(target_id = tg$target_id, step = s,
  estimate = unname(coef(m)[paste0(tg$irw_attr, tg$irw_level)]),
  se = unname(m$std.error[paste0(tg$irw_attr, tg$irw_level)]),
  n_obs = m$nobs, n_resp = uniqueN(dd$id), spec_note = note, cause_guess = "")
out <- rbind(mk(m1, d1, 1, "weighted OLS on rating (cov_survey_weight), CR1 cluster id"),
             mk(m2, d2, 2, "unweighted OLS on rating, CR1 cluster id"))
out[step == 1 & (round(estimate, 2) != as.numeric(tg$estimate) | round(se, 2) != 0.02), cause_guess := "unresolved"]
out[step == 1 & cause_guess == "", cause_guess := "rounding: printed coef and se reproduce at 2 dp"]
out[step == 2, cause_guess := "analysis: step 2 unweighted; authors use sampling weights"]
fwrite(out, "analysis/out/e3_results/rank_012.csv")
print(out[, .(target_id, step, round(estimate, 4), round(se, 4), n_obs, n_resp)])
