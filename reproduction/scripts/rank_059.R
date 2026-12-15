# E3 rank 059 -- Rodon & Sanjaume-Calvet 2020 JOP, Appendix Table A2 column (1) (no controls; 12 targets).
# Table: rodon_2020_fair_redistribution.
#
# STEP-ONE SPECIFICATION (written from the article, appendix and the authors' 01_clean&stack.R and
# 03_appendix.R, read only, before any run)
#  - Estimator: cjoint::amce(fair ~ awealth + eorigin + bwealthiest + cpoorest + dmobility, data = conj,
#    respondent.id = "ID"): OLS of the fairness rating with all five attributes, no interactions, uniform
#    design, so the AMCEs are the regression coefficients. SE: cjoint's respondent-clustered sandwich with
#    the Stata factor M/(M-1) * (N-1)/(N-K) (CR1; sandwich::vcovCL type "HC1").
#  - Outcome: rating as stored (codes 1-11), as the authors analyse it.
#  - Baselines (01_clean&stack.R): wealth "would stay the same"; origin "people's talent"; wealthiest
#    "would keep their status"; poorest "would keep their status"; mobility "No social mobility".
#  - Mobility: the two displayed wordings are merged as in 01_clean&stack.R (table-4 wording "... would
#    be likely" = standard "... social mobility"; "None" = "No social mobility").
#  - Sample: the appendix says respondents faster than 5 minutes were excluded, but Table A2 col. (1)
#    reports 15,750 observations (= 1,575 respondents), which is incompatible with dropping the 129
#    sub-300-s respondents in the deposit (IRW 1,577 respondents / 15,770 rows); the authors' cleaning
#    code applies no duration filter. The table's own N is followed: no duration filter, all IRW rows.
#    The 20-row (2-respondent) gap to 15,750 cannot be identified (authors' merge with the Prolific file;
#    IRW already dropped 2 duplicate IDs). No weights.
# STEP TWO: lm_robust, CR2 clustered by id, same baselines and pooled mobility levels, unweighted.
# CHANGES AFTER FIRST RUN: none to the estimation (re-run 2026-11-15 reproduced the draft exactly).
#  Post-run attribution only: cause_guess = "analysis" on all rows. The authors' sample (15,750 rows) drops
#  2 respondents through the merge with ses_data.xlsx in 01_clean_stack.R (header's "01_clean&stack.R" is the
#  same file as deposited); that file is not in IRW and the 2 respondents cannot be identified from the IRW
#  covariates, so the 20-row gap is a sample difference not recoverable from the article.
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/rodon_2020_fair_redistribution.csv.gz", na.strings = c("NA", ""))
mob <- c("Downward mobility would be likely" = "down", "Downward social mobility" = "down",
         "Upward and Downward mobility would be likely" = "updown", "Upward and Downward social mobility" = "updown",
         "Upward mobility would be likely" = "up", "Upward social mobility" = "up",
         "None" = "none", "No social mobility" = "none")
d[, mobility := factor(mob[attr_mobility], levels = c("none", "down", "updown", "up"))]
d[, wealth := factor(attr_wealth, levels = c("would stay the same", "would decrease", "would increase"))]
d[, wealthiest := factor(attr_wealthiest, levels = c("would keep their status", "would be poorer", "would be wealthier"))]
d[, poorest := factor(attr_poorest, levels = c("would keep their status", "would be poorer", "would be wealthier"))]
d[, origin := factor(attr_origin, levels = c("people's talent", "effort", "family connections", "luck"))]
stopifnot(!anyNA(d[, .(mobility, wealth, wealthiest, poorest, origin, rating)]))
f <- rating ~ wealth + origin + wealthiest + poorest + mobility
tm <- c("wealthwould decrease", "wealthwould increase", "wealthiestwould be poorer", "wealthiestwould be wealthier",
        "poorestwould be poorer", "poorestwould be wealthier", "mobilitydown", "mobilityupdown", "mobilityup",
        "origineffort", "originfamily connections", "originluck")
m <- lm(f, d); se1 <- sqrt(diag(vcovCL(m, cluster = ~id, type = "HC1")))
m2 <- lm_robust(f, d, clusters = id, se_type = "CR2")
out <- rbind(
  data.table(target_id = sprintf("059-%03d", 1:12), step = 1, estimate = unname(coef(m)[tm]), se = unname(se1[tm]), spec_note = "OLS rating all attrs (cjoint amce); CR1 by id; mobility wordings pooled"),
  data.table(target_id = sprintf("059-%03d", 1:12), step = 2, estimate = unname(coef(m2)[tm]), se = unname(m2$std.error[tm]), spec_note = "OLS rating all attrs; CR2 by id; mobility wordings pooled"))
out[, `:=`(n_obs = nrow(d), n_resp = uniqueN(d$id), cause_guess = "analysis")]
out[, spec_note := paste0(spec_note, "; IRW keeps 2 respondents the authors drop via merge with ses_data (15770 vs 15750 rows)")]
setcolorder(out, c("target_id", "step", "estimate", "se", "n_obs", "n_resp", "spec_note", "cause_guess"))
fwrite(out, "analysis/out/e3_results/rank_059.csv")
print(out[, 1:6], digits = 4)
