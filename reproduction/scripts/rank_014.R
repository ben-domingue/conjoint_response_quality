## E3 rank 014 -- Marble, Lee & Bram 2025 Political Behavior, Online Appendix Table 3, column 1 (Interest 0-1)
## IRW table: marble_2025_run_for_office. Authors' code read (not run): 02_reshape_conjoint.R,
## 03_conjoint_tabs_and_figs.R, and wpmarble::vcovCluster (github wpmarble/wpmarble R/functions.R).
##
## STEP-ONE SPECIFICATION (written from the appendix and authors' code before any run):
##  - Outcome: interest in running, rescaled 0-1. Authors code interest -2..2 then (x - min)/max-range;
##    IRW rating 1..5 is monotone in the same five labels -> (rating - 1) / 4.
##  - Estimator: OLS, interest ~ salary + fundraising + advertising + opp_exp + opp_ideol + factor(id)
##    (respondent fixed effects), unweighted (no survey weight exists).
##  - Baselines: salary $15,000; fundraising $25,000; advertising "No negative ads"; opponent experience
##    "Never held elected office" (authors: "No prior experience"); ideology "Moderate".
##  - Ideology coarsened as the authors do: Somewhat liberal/conservative -> Somewhat ideological,
##    Very liberal/conservative -> Very ideological.
##  - Sample: all profiles with a non-missing interest rating (lm drops NA).
##  - SE: cluster-robust by respondent, wpmarble::vcovCluster = sandwich meat with
##    dfc = M/(M-1) * (N-1)/(N-K), K = model rank INCLUDING the respondent dummies.
##  - Step 2: unweighted OLS of the same 0-1 outcome on the five attributes (no respondent FE),
##    respondent-clustered CR1 (Stata) SEs, same baselines and ideology coarsening.
## CHANGES AFTER FIRST RUN: none.
## ANNOTATION after first run (no specification change): step-2 rows differ from the published
##  respondent-FE estimates by design (standardized estimator, no FE): cause_guess = analysis.
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/marble_2025_run_for_office.csv.gz", na.strings = c("NA", ""))
d <- d[!is.na(rating)]
d[, y := (rating - 1) / 4]
d[, salary := factor(attr_salary, c("$15,000", "$50,000", "$80,000"))]
d[, fund := factor(attr_fundraising, c("$25,000", "$100,000", "$300,000"))]
d[, adv := factor(attr_opp_advertising, c("No negative ads", "Mostly negative ads"))]
d[, exp := factor(trimws(attr_opp_experience), c("Never held elected office", "Mayor of a town of 15,000 people", "Is the incumbent"))]
d[, ideol := factor(fifelse(attr_opp_ideology == "Moderate", "Moderate",
                    fifelse(grepl("^Somewhat", attr_opp_ideology), "Somewhat", fifelse(grepl("^Very", attr_opp_ideology), "Very", NA_character_))),
                    c("Moderate", "Somewhat", "Very"))]
stopifnot(!anyNA(d[, .(salary, fund, adv, exp, ideol)]))
terms <- c(`014-001` = "salary$50,000", `014-002` = "salary$80,000", `014-003` = "fund$100,000", `014-004` = "fund$300,000",
           `014-005` = "advMostly negative ads", `014-006` = "expMayor of a town of 15,000 people", `014-007` = "expIs the incumbent",
           `014-008` = "ideolSomewhat", `014-009` = "ideolVery")
m <- lm(y ~ salary + fund + adv + exp + ideol + factor(id), data = d)
M <- uniqueN(d$id); N <- nrow(d); K <- m$rank
uj <- apply(estfun(m), 2, function(x) tapply(x, d$id, sum))
V <- (M / (M - 1)) * ((N - 1) / (N - K)) * sandwich(m, meat = crossprod(uj) / N)
s1 <- data.table(target_id = names(terms), step = 1, estimate = coef(m)[terms], se = sqrt(diag(V))[terms],
                 n_obs = N, n_resp = M, spec_note = "OLS 0-1 interest, respondent FE, cluster id (authors vcovCluster dfc)")
m2 <- lm_robust(y ~ salary + fund + adv + exp + ideol, data = d, clusters = id, se_type = "stata")
s2 <- data.table(target_id = names(terms), step = 2, estimate = coef(m2)[terms], se = m2$std.error[terms],
                 n_obs = N, n_resp = M, spec_note = "OLS 0-1 interest, no FE, CR1 cluster id")
out <- rbind(s1, s2); out[, cause_guess := ""]
out[step == 2 & !target_id %in% c("014-005"), cause_guess := "analysis"]
print(out[, .(target_id, step, estimate = round(estimate, 4), se = round(se, 4))])
fwrite(out, "analysis/out/e3_results/rank_014.csv")
