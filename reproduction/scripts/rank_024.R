## E3 rank 024 -- Lee, Chen, Marble & Bram 2025 POQ, Supplementary Table S4, column (2) Influential
## IRW table: lee_2025_constituent_feedback. Authors' code read (not run): Analysis.R (lines 117-199,
## 230-258), vcovCluster from the authors' wpmarble package (R/functions.R on GitHub), and the
## authors' cleaned_conjoint.rds (read only to tabulate typeconst -> typeconst_comb and
## typearg -> typearg_comb; the coarsened codes are dropped from IRW).
##
## STEP-ONE SPECIFICATION (written from the supplement and the authors' code before any run):
##  - Sample: all IRW rows with non-missing rating_influential (lm drops NA rows; published N = 3,382).
##  - Outcome: rating_influential (1-4, authors' influential_num).
##  - Estimator: lm(influential_num ~ commtype + numconst + typeconst_comb + typearg_comb + conjoint_id +
##    factor(responseid)), i.e. OLS with respondent fixed effects and issue (conjoint topic) indicator.
##  - Coarsened attributes, rebuilt from the deposit's own coding (tabulated from cleaned_conjoint.rds):
##    constituents: dev Business owners = allies, Homeowners = opponents, both groups = Both;
##      park Neighborhood residents = allies, Business owners = opponents, both = Both;
##      tax Parents of schoolchildren = allies, Senior citizens = opponents, both = Both.
##    arguments: every "Personal stories ..." = Personal story; every argument citing studies =
##      Objective studies; the rest (questioning opponents'/proponents'/developers'/unions' motives,
##      park "attract loitering") = Questioning motives (each text checked against the deposit table).
##  - Baselines: Visit in office, 5 people, Natural opponents, Objective studies.
##  - SE: wpmarble::vcovCluster by respondent: sandwich, dfc = M/(M-1) * (N-1)/(N-K), K = model rank
##    (including the respondent dummies).
##  - Step 2: OLS on the rating, same coarsened attributes and baselines, no respondent FE and no issue
##    indicator, CR1 respondent-clustered SEs (estimatr, stata); all 7 targets.
## CHANGES AFTER FIRST RUN: none.
## ANNOTATION after first run and 14_e3_compare.py (no specification change): step-2 drops respondent FE and
##  the issue indicator, cause_guess = analysis.
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/lee_2025_constituent_feedback.csv.gz", na.strings = c("NA", ""))
d <- d[!is.na(rating_influential)]
allies <- c(dev = "Business owners", park = "Neighborhood residents", tax = "Parents of schoolchildren")
oppon <- c(dev = "Homeowners", park = "Business owners", tax = "Senior citizens")
d[, const := fifelse(attr_constituents == allies[trial_issue], "Natural allies",
              fifelse(attr_constituents == oppon[trial_issue], "Natural opponents",
              fifelse(grepl(" and ", attr_constituents), "Both", NA_character_)))]
d[, arg := fifelse(grepl("^Personal stories", attr_argument), "Personal story",
            fifelse(grepl("citing (economic )?studies", attr_argument), "Objective studies", "Questioning motives"))]
stopifnot(!anyNA(d$const))
print(d[, .N, .(trial_issue, attr_position, arg)][order(trial_issue, attr_position, arg)])
d[, `:=`(mode = relevel(factor(attr_mode), "Visit in office"), num = relevel(factor(attr_number), "5 people"),
         const = relevel(factor(const), "Natural opponents"), arg = relevel(factor(arg), "Objective studies"),
         issue = factor(trial_issue), rid = factor(id))]
m <- lm(rating_influential ~ mode + num + const + arg + issue + rid, data = d)
M <- uniqueN(d$id); N <- nrow(d); K <- m$rank
uj <- apply(estfun(m), 2, function(x) tapply(x, d$id, sum))
V <- (M / (M - 1)) * ((N - 1) / (N - K)) * sandwich(m, meat = crossprod(uj) / N)
tt <- c(`024-001` = "modeSocial media", `024-002` = "num15 people", `024-003` = "num30 people",
        `024-004` = "constNatural allies", `024-005` = "constBoth", `024-006` = "argPersonal story",
        `024-007` = "argQuestioning motives")
m2 <- lm_robust(rating_influential ~ mode + num + const + arg, data = d, clusters = id, se_type = "stata")
out <- rbind(
  data.table(target_id = names(tt), step = 1, estimate = coef(m)[tt], se = sqrt(diag(V))[tt], n_obs = N, n_resp = M,
             spec_note = "OLS respondent FE + issue indicator, coarsened types rebuilt from deposit coding, vcovCluster id"),
  data.table(target_id = names(tt), step = 2, estimate = coef(m2)[tt], se = m2$std.error[tt], n_obs = N, n_resp = M,
             spec_note = "OLS on rating, no FE, CR1 cluster respondent"))
out[, cause_guess := fifelse(step == 2, "analysis", "")]
print(out[, .(target_id, step, estimate = round(estimate, 4), se = round(se, 4), n_obs, n_resp)])
fwrite(out, "analysis/out/e3_results/rank_024.csv")
