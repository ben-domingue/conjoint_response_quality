## E3 rank 011 -- Nukui, Miwa & Ono 2025 Electoral Studies, Online Appendix Table A2, column Nomination willingness
## IRW table: nukui_2025_female_successors. Authors' code read (not run): replication_code.R
## (Dataverse doi:10.7910/DVN/6TRWIQ; lines 102-104).
##
## STEP-ONE SPECIFICATION (written from the article, appendix and the authors' code before any run):
##  - Sample: one row per respondent; rows with non-missing nomination willingness (IRW rating);
##    published N = 7,187.
##  - Outcome: rating (1-4 nomination willingness), treated as continuous.
##  - Estimator: estimatr::lm_robust(nomination ~ woman + young, clusters = code, fixed_effects = cluster),
##    i.e. OLS with randomization-block fixed effects, SE clustered by council (municipality code),
##    estimatr default for clustered SEs (CR2). woman = 1 if attr_gender == "Woman"; young = 1 if
##    attr_age == "32 years old" (baselines Man, 65 years old).
##  - Missing affiliation: in the deposit, code and cluster are 999 for respondents without affiliation,
##    and the authors treat 999 as one cluster and one FE level. IRW recodes 999 to NA in
##    cov_municipality and cov_block, so NA is mapped back to a single level "999" here.
##  - Step 2: OLS on the rating with the two treatment dummies, no block FE, respondent-clustered CR1
##    SEs (one row per respondent, so this is HC1). Both targets get step-2 rows.
## CHANGES AFTER FIRST RUN: (1) se_type = "CR2" set explicitly. Reason: the installed estimatr warns that with
##  fixed_effects + clusters its default is now CR0, whereas the authors' estimatr 1.0.2 defaulted to CR2
##  (the specification above already says CR2; the first run silently used CR0). Implementation fix only.
## ANNOTATION after first run and 14_e3_compare.py (no specification change): step-2 SEs ignore council
##  clustering and block FE (respondent-level HC1), cause_guess = analysis.
suppressMessages({library(data.table); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/nukui_2025_female_successors.csv.gz", na.strings = c("NA", ""))
stopifnot(!anyDuplicated(d$id))
d <- d[!is.na(rating)]
d[, `:=`(woman = as.integer(attr_gender == "Woman"), young = as.integer(attr_age == "32 years old"),
         code = fifelse(is.na(cov_municipality), "999", as.character(cov_municipality)),
         blk = fifelse(is.na(cov_block), "999", as.character(cov_block)))]
m1 <- lm_robust(rating ~ woman + young, data = d, clusters = code, fixed_effects = ~ blk, se_type = "CR2")
m2 <- lm_robust(rating ~ woman + young, data = d, clusters = id, se_type = "stata")
tt <- c(`011-001` = "woman", `011-002` = "young")
out <- rbind(
  data.table(target_id = names(tt), step = 1, estimate = coef(m1)[tt], se = m1$std.error[tt], n_obs = nrow(d),
             n_resp = uniqueN(d$id), spec_note = "OLS block FE (NA block = one level), CR2 cluster municipality (NA = one cluster), authors lm_robust"),
  data.table(target_id = names(tt), step = 2, estimate = coef(m2)[tt], se = m2$std.error[tt], n_obs = nrow(d),
             n_resp = uniqueN(d$id), spec_note = "OLS on rating, no block FE, CR1 cluster respondent"))
out[, cause_guess := fifelse(step == 2, "analysis", "")]
cat("clusters:", uniqueN(d$code), " blocks:", uniqueN(d$blk), "\n")
print(out[, .(target_id, step, estimate = round(estimate, 4), se = round(se, 4), n_obs)])
fwrite(out, "analysis/out/e3_results/rank_011.csv")
