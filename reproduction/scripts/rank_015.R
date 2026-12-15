## E3 rank 015 -- Bechard, Lang & Pearson-Merkowitz 2024 SPPQ, Table 4 columns (1) and (4)
## IRW table: bechard_2024_bond_referendums. Authors' code read (not run): replication.do.
##
## STEP-ONE SPECIFICATION (written from the article Eq. 1 and replication.do before any run):
##  - Sample: respondents after the authors' drops (time_survey >= 60, complete controls; IRW applies
##    the same drops). Column 1: rows with attr_bond_type = land conservation bond (vote_land
##    non-missing); column 4: rows with attr_bond_type = affordable housing bond.
##  - Estimator: OLS linear probability, approve (choice) on
##      amount (focal bond price, $100 millions), cumulative amount all else (sum of the prices of the
##      other bonds on the respondent's ballot, $100 millions; 0 for 1-bond ballots), ballot length 3
##      and ballot length 5 dummies (baseline 1 bond), order (focal bond's ballot position, IRW
##      trial_order_code as recorded; the authors use order_land / order_aff as recorded).
##    No controls, no weights (columns 1 and 4).
##  - Cumulative amount: computed from the IRW rows of the same respondent (bonds with a recorded
##    vote). The source's price_total_notland is not in IRW; for the 7 partial ballots (a vote missing)
##    the unvoted bond's price cannot be added. Implementation check against the article's Table 3
##    descriptive means (land 296.2, aff 399.6 $ millions).
##  - SE: authors use reg ..., cluster(city) robust; city is not in IRW. Fallback: HC1
##    heteroskedasticity-robust (one observation per respondent per column). Analysis gap for SE.
##  - Step 2 (standardized): unweighted LPM of choice on the IRW attributes of the focal-bond rows,
##    price entered linearly in $100 millions as in the target and ballot size as dummies (baseline
##    1 bond), respondent-clustered CR1 SEs. Cumulative amount and order are not IRW attributes, so
##    those targets get no step-2 row.
## CHANGES AFTER FIRST RUN: none.
## ANNOTATION after first run (no specification change): step-1 SE gaps come from the city clustering
##  that IRW cannot carry (analysis); step-2 rows omit the cumulative-amount and order regressors and
##  cluster by respondent (analysis).
suppressMessages({library(data.table); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/bechard_2024_bond_referendums.csv.gz", na.strings = c("NA", ""))
# v5.0 ADAPTATION (IRW 724 keep-all rebuild; logged in plan/prespec_E3.md): restrict to the authors' sample with the
# flag documented in the IRW header. No-op on v4.2, where the flag column does not exist.
if ("cov_complete_covariates" %in% names(d)) d <- d[!is.na(cov_duration_sec) & cov_duration_sec >= 60 & cov_complete_covariates %in% 1]
d[, price := as.numeric(gsub("[$ million]", "", attr_price)) / 100]
d[, tot := sum(price), id]
d[, cum := tot - price]
d[, `:=`(bl3 = as.integer(attr_ballot_size == "3 bonds on the ballot"), bl5 = as.integer(attr_ballot_size == "5 bonds on the ballot"))]
d[, order := as.numeric(trial_order_code)]
res <- list()
for (b in list(list("land conservation bond", c("015-001", "015-003", "015-005", "015-007", "015-009"), 296.2),
               list("affordable housing bond", c("015-002", "015-004", "015-006", "015-008", "015-010"), 399.6))) {
  x <- d[attr_bond_type == b[[1]]]
  cat(b[[1]], "N", nrow(x), " mean cum ($m)", round(100 * mean(x$cum), 1), " Table 3:", b[[3]], "\n")
  m <- lm_robust(choice ~ price + cum + bl3 + bl5 + order, data = x, se_type = "HC1")
  tm <- c("price", "cum", "bl3", "bl5", "order")
  res[[length(res) + 1]] <- data.table(target_id = b[[2]], step = 1, estimate = coef(m)[tm], se = m$std.error[tm],
    n_obs = nrow(x), n_resp = uniqueN(x$id), spec_note = "LPM Eq1 no controls; cum from IRW rows; SE HC1 (city cluster unavailable)")
  m2 <- lm_robust(choice ~ price + bl3 + bl5, data = x, clusters = id, se_type = "stata")
  tm2 <- c("price", "bl3", "bl5")
  res[[length(res) + 1]] <- data.table(target_id = b[[2]][c(1, 3, 4)], step = 2, estimate = coef(m2)[tm2], se = m2$std.error[tm2],
    n_obs = nrow(x), n_resp = uniqueN(x$id), spec_note = "LPM price linear + ballot size dummies; CR1 cluster id")
}
out <- rbindlist(res); out[, cause_guess := ""]
out[(step == 1 & target_id %in% c("015-002", "015-007")) | (step == 2 & target_id != "015-001"), cause_guess := "analysis"]
setorder(out, step, target_id)
print(out[, .(target_id, step, estimate = signif(estimate, 4), se = signif(se, 4))])
fwrite(out, "analysis/out/e3_results/rank_015.csv")
