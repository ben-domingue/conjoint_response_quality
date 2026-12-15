# E3 rank 044 -- Heinzel, Weaver & Jorgensen 2025, APSR, Appendix Table A17 (8 AMCEs + constant x 2 outcomes,
# 18 targets). Table: heinzel_2024_world_bank_dpl.
#
# STEP-ONE SPECIFICATION (from the article/appendix and the authors' .do file, read only, before any run)
#  - Estimator: OLS of the 1-10 rating on the eight binary attribute dummies, all entered together
#    (.do "Table A17": reg approval/impact gender_yes condi_high amount_high envisoc_yes macro cpia_high
#    us_board mic [pw = weights_final], vce(cluster respondent_id)).
#  - Outcomes: rating_approval (col. 37), rating_impact (col. 38).
#  - Baselines (dummy = 0): gender targets No; prior actions 4; amount Below average; E&S risk Low;
#    macro risk Low; CPIA 2; US opposed No; income LIC. Constant = all baselines.
#  - Weights: pweight weights_final (= IRW cov_survey_weight). The targets file marks weights "unclear",
#    but the .do file resolves it: A17 is weighted.
#  - Sample: all 2,492 profile rows (178 respondents), matching A17's Observations.
#  - SE: Stata regress with pweights and vce(cluster): CR1 = G/(G-1) * (N-1)/(N-K) on the weighted
#    sandwich. Implemented as lm(weights =) + sandwich::vcovCL(type = "HC1", cadjust = TRUE).
# STEP TWO: unweighted OLS, lm_robust CR2 by id, same dummies/baselines (constant included).
# CHANGES AFTER FIRST RUN: none. Result: all 18 point estimates equal A17 to 4 decimals; SEs differ
#    non-proportionally (ratio 0.87-1.18; HC1 unclustered, task clustering and unweighted CR1 checked as
#    diagnostics in scratch, none matches). IRW id = respondent_id, 178 clusters x 14 rows. Cause guess:
#    unresolved (possibly source: published SEs not reproducible from the deposited cluster variable).
#    Step 2 (unweighted) differs in points because A17 is weighted: analysis (weights), by design.
# 2026-11-15 (second agent, review of the draft): estimation unchanged (spec re-checked against hwj.do
#    lines 77/81: reg ... [pw = weights_final], vce(cluster respondent_id)). Source check: the deposit's
#    Heinzel_Weaver_Jorgensen_24_APSR_survey_data (fetched anonymously from Dataverse into the rank_044
#    deposits cache) has the same 2,492 rows / 178 respondent_id x 14 and gives the same coefficients
#    and the same CR1 SEs as the IRW table (e.g. gender_yes 0.115, constant 0.214). So the SE gap is not
#    harmonization: the deposited data and code do not reproduce A17's SEs -> cause_guess "source" on the
#    non-exact step-1 rows (ids from 14_e3_compare.py; exact rows blank). Step-2 causes unchanged.
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/heinzel_2024_world_bank_dpl.csv.gz", na.strings = c("NA", ""))
dm <- function(x, one, zero) { stopifnot(all(as.character(x) %in% c(one, zero))); as.integer(as.character(x) == one) }
d[, `:=`(gender_yes = dm(attr_gender_targets, "Yes", "No"), condi_high = dm(attr_prior_actions, "16", "4"),
         amount_high = dm(attr_amount, "Above average", "Below average"), envisoc_yes = dm(attr_env_social_risk, "High", "Low"),
         macro = dm(attr_macro_risk, "High", "Low"), cpia_high = dm(attr_cpia, "4", "2"),
         us_board = dm(attr_us_opposed, "Yes", "No"), mic = dm(attr_income, "MIC", "LIC"))]
rhs <- "gender_yes + condi_high + amount_high + envisoc_yes + macro + cpia_high + us_board + mic"
terms <- c("gender_yes", "condi_high", "amount_high", "envisoc_yes", "macro", "cpia_high", "us_board", "mic", "(Intercept)")
ids <- list(rating_approval = sprintf("044-%03d", c(seq(1, 15, 2), 17)), rating_impact = sprintf("044-%03d", c(seq(2, 16, 2), 18)))
out <- list()
for (y in names(ids)) {
  f <- as.formula(paste(y, "~", rhs))
  m1 <- lm(f, d, weights = cov_survey_weight); V1 <- vcovCL(m1, cluster = ~id, type = "HC1", cadjust = TRUE)
  m2 <- lm_robust(f, d, clusters = id, se_type = "CR2")
  out[[y]] <- rbind(
    data.table(target_id = ids[[y]], step = 1L, estimate = unname(coef(m1)[terms]), se = unname(sqrt(diag(V1))[terms]),
               n_obs = nrow(d), n_resp = uniqueN(d$id), spec_note = "WLS pw=weights_final; CR1 by id (Stata)", cause_guess = "unresolved: points match to 4 dp; clustered SEs differ (source?)"),
    data.table(target_id = ids[[y]], step = 2L, estimate = unname(coef(m2)[terms]), se = unname(sqrt(diag(vcov(m2)))[terms]),
               n_obs = nrow(d), n_resp = uniqueN(d$id), spec_note = "unweighted OLS; CR2 by id", cause_guess = "analysis: published model is weighted (pw weights_final)"))
}
res <- rbindlist(out)[order(step, target_id)]
exact1 <- sprintf("044-%03d", c(1, 2, 6, 7, 9, 13))  # classed exact by 14_e3_compare.py
res[step == 1 & target_id %in% exact1, cause_guess := ""]
res[step == 1 & !target_id %in% exact1, cause_guess := "source"]
res[step == 1 & !target_id %in% exact1, spec_note := paste(spec_note, "| points match A17 to 4 dp; deposited survey data + do-file spec give the same SEs as IRW, not A17")]
fwrite(res, "analysis/out/e3_results/rank_044.csv")
print(res[, 1:4])
