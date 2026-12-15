## E3 rank 19: Bechtel & Mannino (2022, PSRM), Appendix Table A.4 column (1) "Main".
## IRW table: bechtel_2022_disaster_relief.
##
## STEP-ONE SPECIFICATION (written from the supplement Table A.4 note, the main text p. 263-264,
## and the authors' deposited code "5_gen TablesA4_A5_A6_A7_A10.do" and
## "4_prep data for TablesA4_A5_A6_A7_A10.do", read only, before any run):
##   Estimator: OLS of relief_ (amount given to the county, $ million, 0-10; IRW `rating`) on
##     indicator variables for 14 attribute levels (damage 1m/4m/24m, fatalities 5, income
##     70k/40k/10k, unemployment 5/7/9%, presvote 40D/30D/60D/70D). Presidential partisanship
##     is NOT in the model. Constant reported.
##   Baselines: damage $100,000, fatalities 0, income $100,000, unemployment 3%, 50% Democrat.
##   Sample: all 20,944 county profiles (2,618 respondents x 4 tasks x 2); no restriction.
##   Weights: pweight = `weight` (entropy-balancing weight; IRW cov_survey_weight).
##   SE: Stata `reg ..., cluster(uniqueID) robust` = CR1 with Stata small-sample factor,
##     clustered by respondent (estimatr se_type = "stata").
## STEP TWO: same model unweighted (OLS on the rating, respondent-clustered CR1 SE).
## CHANGE LOG: (2026-11-15) cause_guess column filled in the results file after 14_e3_compare.py
##   ("analysis" for discrepant rows, blank otherwise); no change to the specification or estimates.
suppressMessages({library(data.table); library(estimatr)})
raw <- "~/.cache/conjoint_automated_duplication/raw/bechtel_2022_disaster_relief.csv.gz"
d <- fread(raw, na.strings = c("NA", ""), colClasses = "character")
d[, rating := as.numeric(rating)]; d[, w := as.numeric(cov_survey_weight)]
base <- c(attr_economic_damage = "$100,000", attr_fatalities = "0", attr_household_income = "$100,000",
          attr_unemployment = "3%", attr_presvote_2012 = "50% Democrat, 50% Republican")
for (a in names(base)) d[[a]] <- relevel(factor(d[[a]]), ref = base[[a]])
f <- as.formula(paste("rating ~", paste(names(base), collapse = " + ")))
tg <- fread("analysis/private/e3/targets_final.csv", colClasses = "character", na.strings = NULL)[rank == "19"]
tg[, term := ifelse(irw_level == "(intercept)", "(Intercept)", paste0(irw_attr, irw_level))]
out <- list()
for (s in 1:2) {
  m <- if (s == 1) lm_robust(f, data = d, weights = w, clusters = id, se_type = "stata") else
    lm_robust(f, data = d, clusters = id, se_type = "stata")
  co <- coef(m); se <- m$std.error
  stopifnot(all(tg$term %in% names(co)))
  out[[s]] <- data.table(target_id = tg$target_id, step = s, estimate = round(co[tg$term], 6),
                         se = round(se[tg$term], 6), n_obs = nobs(m), n_resp = uniqueN(d$id),
                         spec_note = if (s == 1) "weighted OLS relief amount; CR1 cluster id; as authors do-file" else
                           "unweighted OLS rating; CR1 cluster id", cause_guess = "")
}
res <- rbindlist(out)
print(res)
fwrite(res, "analysis/out/e3_results/rank_019.csv")
