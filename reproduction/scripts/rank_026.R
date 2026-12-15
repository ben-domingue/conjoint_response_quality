## E3 rank 26: Doidge, Hudson, Lovatt & Kaler (2019, PLOS ONE), Table 3 (Outcome A), Models 1A and 2A.
## IRW table: doidge_2019_vet_antimicrobials (306 vets x 8 vignettes; no authors' code in deposit).
##
## STEP-ONE SPECIFICATION (from the article "Data analysis" section and Table 3; before any run):
##   Outcome: rating (likelihood to prescribe, 1-11), treated as continuous.
##   Estimator: multilevel linear model (MLwiN 3.02; its default IGLS = maximum likelihood, so
##     lme4::lmer with REML = FALSE). Fixed effects: all 7 vignette factors + the vet-level variables
##     retained by the stepwise selection (small-animal practice, region, agreeableness group).
##     Model 1A: random intercept for respondent. Model 2A: adds a random slope for the confidence
##     dummy (not confident), correlated with the intercept (Covariance (slope, intercept) reported).
##   Baselines (Table 3 "ref"): suspects calf pneumonia; client 10 yrs rarely visits; no other vet
##     prescribed; running late; uses antibiotic same time every year; does not want to pay; confident;
##     no small-animal practice; South East England; agreeableness <=4 (= cov code 1, assumed).
##   Sample: complete cases on rating and the model covariates (article: 2,281 vignettes, 287 vets).
##   Weights: none. SE: model-based (lmer fixed-effect SEs; covariance SE not available from lmer,
##     reported blank).
## STEP TWO: OLS of rating on the 7 vignette factors only (same baselines), unweighted, respondent-
##   clustered CR1 SEs, all rows with a rating; only attribute targets get a step-2 row.
## CHANGE LOG: (2026-11-15) cause_guess column filled in the results file after 14_e3_compare.py
##   ("analysis" for discrepant rows, blank otherwise); no change to the specification or estimates.
suppressMessages({library(data.table); library(lme4); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/doidge_2019_vet_antimicrobials.csv.gz",
           na.strings = c("NA", ""), colClasses = "character", encoding = "UTF-8")
d[, rating := as.numeric(rating)]
base <- c(attr_knowledge = "he suspects multiple cases of calf pneumonia on the farm",
          attr_farmer = "The farmer has been a client at the vet practice for 10 years and the vet rarely visits the farm.",
          attr_vet = "No other vet in the practice has prescribed the farmer this antibiotic without a farm visit before",
          attr_time = "The vet is running late for their afternoon consults",
          attr_habit = "The farmer says that they use this antibiotic the same time every year.",
          attr_ease = "the farmer does not want to pay for a vet visit",
          attr_confidence = "is confident in the farmers’ judgement of disease",
          cov_practice_sa = "noSA", cov_region = "SEEng", cov_agreeableness = "1")
for (a in names(base)) { stopifnot(base[[a]] %in% d[[a]]); d[[a]] <- relevel(factor(d[[a]]), ref = base[[a]]) }
d[, notconf := as.integer(attr_confidence != base[["attr_confidence"]])]
attrs <- grep("^attr_", names(base), value = TRUE)
cc <- d[complete.cases(d[, c("rating", names(base)), with = FALSE])]
cat("complete cases", nrow(cc), uniqueN(cc$id), "\n")
fx <- paste(names(base), collapse = " + ")
m1 <- lmer(as.formula(paste("rating ~", fx, "+ (1 | id)")), data = cc, REML = FALSE)
m2 <- lmer(as.formula(paste("rating ~", fx, "+ (1 + notconf | id)")), data = cc, REML = FALSE)
print(logLik(m1)); print(logLik(m2)); print(VarCorr(m2))
tg <- fread("analysis/private/e3/targets_final.csv", colClasses = "character", na.strings = NULL, encoding = "UTF-8")[rank == "26"]
tg[, model := ifelse(as.integer(substr(target_id, 5, 7)) <= 17, 1L, 2L)]
tg[, term := ifelse(irw_attr == "", "(Intercept)", paste0(irw_attr, irw_level))]
out <- list()
for (i in seq_len(nrow(tg))) {
  m <- if (tg$model[i] == 1) m1 else m2
  if (tg$target_id[i] == "026-035") {
    vc <- as.data.frame(VarCorr(m2)); cv <- vc$vcov[vc$grp == "id" & !is.na(vc$var2)]
    out[[i]] <- data.table(target_id = tg$target_id[i], step = 1L, estimate = cv, se = NA_real_, n_obs = nobs(m), n_resp = uniqueN(cc$id),
                           spec_note = "lmer ML random slope-intercept covariance; SE not available", cause_guess = "")
    next
  }
  co <- summary(m)$coefficients; stopifnot(tg$term[i] %in% rownames(co))
  out[[i]] <- data.table(target_id = tg$target_id[i], step = 1L, estimate = co[tg$term[i], 1], se = co[tg$term[i], 2],
                         n_obs = nobs(m), n_resp = uniqueN(cc$id),
                         spec_note = sprintf("lmer ML Model %dA, complete cases", tg$model[i]), cause_guess = "")
}
s2d <- d[!is.na(rating)]
ms <- lm_robust(as.formula(paste("rating ~", paste(attrs, collapse = " + "))), data = s2d, clusters = id, se_type = "stata")
for (i in which(tg$irw_attr %in% attrs)) {
  out[[length(out) + 1]] <- data.table(target_id = tg$target_id[i], step = 2L, estimate = coef(ms)[[tg$term[i]]],
    se = ms$std.error[[tg$term[i]]], n_obs = nobs(ms), n_resp = uniqueN(s2d$id),
    spec_note = "OLS rating on vignette factors; CR1 cluster id", cause_guess = "")
}
res <- rbindlist(out); res[, `:=`(estimate = signif(estimate, 6), se = signif(se, 6))]
print(res[, 1:6])
fwrite(res, "analysis/out/e3_results/rank_026.csv")
