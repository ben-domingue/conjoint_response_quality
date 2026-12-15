## E3 rank 003 -- bansak_2019_satisficing_candidates_ssi; target: Appendix Table A.4 (SSI sample,
## forced choice), Bansak, Hainmueller, Hopkins & Yamamoto (PSRM 2021, online 2019)
##
## STEP-ONE SPECIFICATION (from the article p.~14 "we limit the sample to ... partisans", the
## appendix note "coded in concordance with partisan affiliation", the deposit readme and the
## authors' code tableA4.R, cand_s2_datapreprocess_SSI.R, vcovCluster.R, read only, before any run)
##   Estimator : OLS (LPM) of choice on the four core attributes only (party, SSM, health care,
##               age as factor), one model per filler condition (trial_n_fillers in 0,1,2,4,6,8,10,
##               15,25,35); fillers not in the model.
##   Outcome   : choice (pref; forced choice).
##   Coding    : partisan = cov_party_id in {Democrat, Republican} or cov_lean in {-1, 1} (readme:
##               "party identification (including leaning toward a party)"). Respondent party =
##               Democrat if cov_party_id == Democrat or lean == -1; Republican if cov_party_id ==
##               Republican or lean == 1.  Concordance: own party = candidate party == respondent
##               party; own SSM position = (Favors & Dem) or (Opposes & Rep); own health position =
##               (Do More & Dem) or (Do Less & Rep).  Baselines: discordant; age 42.
##   Sample    : partisans only; within condition. No weights.
##   SE        : respondent-clustered, vcovCluster dfc = M/(M-1)*(N-1)/(N-K) = CR1
##               (estimatr se_type = "stata").
## STEP TWO (standardized): unweighted LPM, all core attributes together, same baselines, CR1
##   respondent-clustered -- identical to step one (the authors' estimator is already the
##   standardized one; the concordance recoding defines the estimand, so it is kept).
## CHANGE LOG (after first run): none.
suppressMessages({library(data.table); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/bansak_2019_satisficing_candidates_ssi.csv.gz",
           na.strings = c("NA", ""), colClasses = list(character = "attr_vote"))
d[, rparty := fifelse(cov_party_id == "Democrat" | (!is.na(cov_lean) & cov_lean == -1), "Democrat",
              fifelse(cov_party_id == "Republican" | (!is.na(cov_lean) & cov_lean == 1), "Republican", NA_character_))]
d <- d[!is.na(rparty)]
d[, own_party := as.integer(attr_party == rparty)]
d[, own_ssm := as.integer((attr_same_sex_marriage == "Favors Same-Sex Marriage" & rparty == "Democrat") |
                          (attr_same_sex_marriage == "Opposes Same-Sex Marriage" & rparty == "Republican"))]
d[, own_hc := as.integer((attr_health_care == "Government Should Do More" & rparty == "Democrat") |
                         (attr_health_care == "Government Should Do Less" & rparty == "Republican"))]
d[, age := relevel(factor(attr_age), ref = "42")]
tg <- fread("analysis/private/e3/targets_final.csv", colClasses = "character", na.strings = NULL)
tg <- tg[startsWith(target_id, "003-")]
tg[, cond := as.integer(sub("trial_n_fillers == ([0-9]+);.*", "\\1", sample_notes))]
tg[, term := fifelse(irw_attr == "attr_party", "own_party", fifelse(irw_attr == "attr_same_sex_marriage", "own_ssm",
            fifelse(irw_attr == "attr_health_care", "own_hc", paste0("age", irw_level))))]
rows <- list()
for (k in sort(unique(tg$cond))) {
  dk <- d[trial_n_fillers == k]
  m <- lm_robust(choice ~ own_party + own_ssm + own_hc + age, data = dk, clusters = id, se_type = "stata")
  tk <- tg[cond == k]
  for (s in 1:2) rows[[length(rows) + 1]] <- data.table(target_id = tk$target_id, step = s,
    estimate = unname(coef(m)[tk$term]), se = unname(m$std.error[tk$term]), n_obs = m$nobs,
    n_resp = uniqueN(dk$id),
    spec_note = if (s == 1) "LPM core attrs, partisans, concordance coding, per condition, CR1 id"
                else "standardized = step 1 (same LPM, CR1 id)", cause_guess = "")
}
out <- rbindlist(rows); setorder(out, step, target_id)
fwrite(out, "analysis/out/e3_results/rank_003.csv")
print(out[step == 1, .(target_id, round(estimate, 3), round(se, 3), n_obs)], nrows = 60)
