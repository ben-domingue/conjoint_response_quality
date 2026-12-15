# E3 rank 046 -- Carlson & Settle 2023, PS: Political Science & Politics, Supplemental Appendix Table B.1
# (9 coefficients + intercept, 10 targets). Table: carlson_2023_free_expression.
#
# STEP-ONE SPECIFICATION (from the supplement / pre-analysis plan Tables 2 and 4 and the authors'
# replication .R, read only, before any run)
#  - Estimator: OLS, estimatr::lm_robust(Q69E ~ close_relationship + f2f_context + co_pid + knows_more +
#    fringe + partisan + highly_engaged + co_ethnicity3 + co_gender, clusters = ID) -> CR2 (default),
#    unweighted (no weight deposited).
#  - Outcome: Q69E = rating rescaled 0-1: (rating - 1) / 4.
#  - Dummies (baselines): close relationship (met, not close); face-to-face (social media);
#    knows more (knows less); fringe and partisan vs mainstream USA Today, partisan = the three IRW
#    "mainstream partisan" levels pooled; highly engaged (not engaged).
#  - Derived (PAP Table 4):
#    co_pid = 1 if discussant Democrat/Strong Democrat and respondent Democrat; discussant
#      Republican/Strong Republican and respondent Republican; discussant Independent and respondent
#      Independent; else 0 (incl. "Something else" and missing respondent PID, since B.1 keeps all
#      13,803 rows and 2,777 clusters). PAP counts Independent leaners as partisans; the lean item is
#      not in the IRW table (cov_party_id = QPID100 only), so all IRW "Independent" respondents are
#      treated as Independents. Known harmonization limit, fixed before the run.
#    co_ethnicity3 = 1 if discussant White & respondent "White, Non-Hispanic"; Black & "Black or African
#      American, Non-Hispanic"; Latino/Latina & "Hispanic"; else 0. Asian respondents cannot be
#      identified in the IRW race variable (Ipsos "Other, Non-Hispanic"), so discussant Asian is never
#      coethnic here (strict reading of PAP Table 4; decided before the run).
#    co_gender = 1 if discussant gender equals respondent gender.
#  - Sample: all rows (13,803 rated tasks, 2,777 respondents).
# STEP TWO: the step-one specification already is the standardized estimator (unweighted OLS on the
#    rating, respondent-clustered CR2, all terms together); the targets are derived terms that a
#    raw-attribute AMCE model cannot produce, so step 2 = step 1 (rows repeated, flagged).
# CHANGES AFTER FIRST RUN: none. Result: 8 of 10 terms match (copartisan 0.0722 vs the code comment's
#    .072094). Same gender: +0.005 here vs -0.032 published, and the intercept shifts accordingly
#    (0.529 vs 0.555). Diagnostics in scratch (not adopted): discussant-female & respondent-female
#    gives -0.034, respondent female -0.054; none reproduces B.1. The authors' co_gender (a derived
#    column in the deposit, not carried by IRW) does not follow PAP Table 4 as written. Cause: analysis
#    (coding of the derived same-gender term not recoverable from the article).
# 2026-11-15 (second agent, review of the draft): estimation unchanged. Source check: the deposit's
#    free_expression_data (fetched anonymously from Dataverse into the rank_046 deposits cache) carries
#    co_gender = 0 only for male respondents with a female discussant and 1 otherwise (female respondents
#    with a male discussant are coded 1), contrary to PAP Table 4 "same gender". With that column the
#    authors' lm_robust reproduces B.1 (co_gender -0.0316, se 0.0084; constant 0.5545); with
#    ppgender == discussant gender it gives our values. So the IRW table is faithful (not harmonization);
#    the published term uses an undocumented coding. Kept the PAP coding (spec fixed before the run);
#    cause stays analysis, note made specific.
suppressMessages({library(data.table); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/carlson_2023_free_expression.csv.gz", na.strings = c("NA", ""))
d[, y := (rating - 1) / 4]
d[, close_relationship := as.integer(attr_relationship == "You have a close relationship with the person")]
d[, f2f_context := as.integer(attr_context == "The conversation occurs face-to-face")]
d[, knows_more := as.integer(attr_knowledge == "This person knows a lot more about politics than you")]
d[, fringe := as.integer(grepl("^This person typically gets their news from fringe", attr_news))]
d[, partisan := as.integer(grepl("mainstream partisan sources", attr_news))]
stopifnot(d[fringe == 0 & partisan == 0, all(attr_news == "This person typically gets their news from mainstream sources, such as USA Today")])
d[, highly_engaged := as.integer(attr_engagement == "This person is highly engaged in politics")]
d[, co_pid := as.integer(fcoalesce(
  (attr_party %in% c("Democrat", "Strong Democrat") & cov_party_id == "Democrat") |
  (attr_party %in% c("Republican", "Strong Republican") & cov_party_id == "Republican") |
  (attr_party == "Independent" & cov_party_id == "Independent"), FALSE))]
d[, co_ethnicity3 := as.integer((attr_race == "White" & cov_race_ethnicity == "White, Non-Hispanic") |
  (attr_race == "Black" & cov_race_ethnicity == "Black or African American, Non-Hispanic") |
  (attr_race %in% c("Latino", "Latina") & cov_race_ethnicity == "Hispanic"))]
d[, co_gender := as.integer(tolower(attr_gender) == cov_gender)]
stopifnot(!anyNA(d[, .(y, co_pid, co_ethnicity3, co_gender)]))
terms <- c("close_relationship", "f2f_context", "co_pid", "knows_more", "fringe", "partisan", "highly_engaged",
           "co_ethnicity3", "co_gender", "(Intercept)")
m <- lm_robust(y ~ close_relationship + f2f_context + co_pid + knows_more + fringe + partisan + highly_engaged +
               co_ethnicity3 + co_gender, data = d, clusters = id, se_type = "CR2")
mk <- function(step, note) data.table(target_id = sprintf("046-%03d", 1:10), step = step, estimate = unname(coef(m)[terms]),
  se = unname(sqrt(diag(vcov(m)))[terms]), n_obs = nrow(d), n_resp = uniqueN(d$id), spec_note = note, cause_guess = "")
res <- rbind(mk(1L, "OLS 0-1 rating; derived co-terms per PAP; CR2 by id"), mk(2L, "same as step 1 (already standardized)"))
res[target_id %in% c("046-009", "046-010"), cause_guess := "analysis"]
res[target_id %in% c("046-009", "046-010"), spec_note := paste(spec_note, "| deposit co_gender is 0 only for male resp x female discussant; PAP same-gender coding used here")]
fwrite(res, "analysis/out/e3_results/rank_046.csv")
print(res[step == 1, 1:6])
