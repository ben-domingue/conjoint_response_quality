# E3 rank 043 -- Miller & Smith 2024, JEPS, Table SI.3, "All respondents" column (20 targets; party columns
# dropped under the full-sample rule). Table: miller_2024_backsliding_travel.
#
# STEP-ONE SPECIFICATION (from the article/SI and the authors' Study1_Analysis.R / Study1_DataPrep.R, read only,
# before any run)
#  - Estimator: OLS linear probability on choice, all six attributes entered together
#    (choice_model in Study1_Analysis.R, "Figure 1 / Table SI.3").
#  - Outcome: choice = 1 for the chosen destination; "None of these destinations" tasks enter with
#    choice = 0 on all three profiles (DataPrep: 0 whenever the answer is non-blank and not that
#    destination). IRW codes the opt-out identically; unanswered tasks are not in IRW (NA in the authors'
#    file, dropped by lm). 59,109 observations, as in SI.3.
#  - Baselines (relevel in Study1_Analysis.R): temperature 64; attractions Amusement parks; travel time
#    Less than 2 hours; 2020 result Trump won by a large margin; news = commission to study economic
#    growth; community Rural.
#  - Sample: all respondents (attention-check failures kept). Unweighted (SI.5 is the weighted version).
#  - SE: multiwayvcov::cluster.vcov by respondent, default df_correction = TRUE, i.e.
#    G/(G-1) * (N-1)/(N-K) (Stata CR1). Implemented as sandwich::vcovCL(type = "HC1", cadjust = TRUE).
# STEP TWO: lm_robust CR2 clustered by id, same formula/baselines, unweighted.
# CHANGES AFTER FIRST RUN: none to the specification. Result: all 20 estimates agree with the published
#    values within their 2-decimal rounding; non-exact classes come from SEs implied by 2-decimal CIs
#    (width 0.02 -> se 0.0051) and the 0.25-se closeness band being narrower than the rounding.
#    cause_guess filled for those rows: unresolved (published rounding), not a substantive gap.
# 2026-11-15 (second agent, review of the draft): estimation unchanged (spec re-checked against
#    Study1_Analysis.R: relevel baselines, lm + multiwayvcov::cluster.vcov; DataPrep opt-out coding).
#    Removed the in-script vector of published values that set cause_guess (results file must not
#    depend on the targets); cause_guess is now blank, because 14_e3_compare.py classes all 20 rows
#    exact (rounding-aware class) at both steps. Under class_strict 8 rows are discrepant only through
#    the 2-dp CI-implied SE (published rounding), noted in spec_note.
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/miller_2024_backsliding_travel.csv.gz", na.strings = c("NA", ""))
rl <- function(x, r) { stopifnot(r %in% x); relevel(factor(as.character(x)), ref = r) }
d[, temp := rl(attr_temperature, "64")]
d[, attr := rl(attr_attractions, "Amusement parks")]
d[, tt := rl(attr_travel_time, "Less than 2 hours")]
d[, el := rl(attr_election_2020, "Donald Trump won by a large margin")]
d[, nw := rl(attr_recent_news, "State legislature formed a commission to study ways to stimulate economic growth")]
d[, cm := rl(attr_community, "Rural")]
f <- choice ~ temp + attr + tt + el + nw + cm
d <- d[!is.na(choice)]
terms <- c(paste0("nw", c("State legislature enacted a law to expand the right to protest at the state capitol building",
                          "State legislature enacted a law to expand voters ability to vote early in elections",
                          "State legislature enacted a law to limit the right to protest at the state capitol building",
                          "State legislature enacted a law to limit voters ability to vote early in elections")),
           paste0("temp", c("67", "72", "78")), paste0("cm", c("Suburban", "Urban")),
           paste0("attr", c("Beaches", "Museums", "National parks", "Sporting events", "Theaters")),
           paste0("tt", c("2-4 hours", "4-6 hours", "More than 6 hours")),
           paste0("el", c("Donald Trump won by a small margin", "Joe Biden won by a small margin", "Joe Biden won by a large margin")))
m1 <- lm(f, d); V1 <- vcovCL(m1, cluster = ~id, type = "HC1", cadjust = TRUE)
m2 <- lm_robust(f, d, clusters = id, se_type = "CR2")
stopifnot(all(terms %in% names(coef(m1))))
mk <- function(step, b, se, note) data.table(target_id = sprintf("043-%03d", seq_along(terms)), step = step,
  estimate = unname(b[terms]), se = unname(se[terms]), n_obs = nrow(d), n_resp = uniqueN(d$id), spec_note = note, cause_guess = "")
res <- rbind(mk(1L, coef(m1), sqrt(diag(V1)), "LPM incl. opt-out tasks as 0; CR1 by id (cluster.vcov)"),
             mk(2L, coef(m2), sqrt(diag(vcov(m2))), "LPM; CR2 by id"))
fwrite(res, "analysis/out/e3_results/rank_043.csv")
print(res[, 1:6])
