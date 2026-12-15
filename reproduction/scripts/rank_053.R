# E3 rank 053 -- Mares & Visconti 2020 PSRM, Appendix Table A3 "Main results" (11 targets incl. Constant).
# Table: mares_2020_lesser_evil.
#
# STEP-ONE SPECIFICATION (written from the article, appendix and the authors' 001_conjoint_analysis.R,
# read only, before any run)
#  - Estimator: OLS linear probability, all seven attributes entered together (article p. 8: "ordinary
#    least squares with standard errors clustered at the respondent level"; code: lm(outcome ~ atgen +
#    atexp + atinti + atmita + atinte + atpol + atven)).
#  - Outcome: choice (1 = candidate selected). Tasks where neither was chosen (opt-out) are 0 for both
#    profiles, as in the authors' outcome (IRW header) -- kept in the sample.
#  - Baselines: Male; no previous experience as mayor; no threat; no offer (vote buying); no legal action;
#    no promises (public policy); not high income.
#  - Sample: all 502 respondents / 5,020 profiles. No weights.
#  - SE: respondent-clustered, Stata-style CR1 (authors' vcovCluster: dfc = M/(M-1) * (N-1)/(N-K)),
#    implemented as sandwich::vcovCL(type = "HC1"). Constant is estimated (target 011).
# STEP TWO: lm_robust, CR2 clustered by id, same formula and baselines, unweighted.
# CHANGES AFTER FIRST RUN: none.
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/mares_2020_lesser_evil.csv.gz", na.strings = c("NA", ""))
rl <- function(x, ref) relevel(factor(x), ref = ref)
d[, gen := rl(attr_gender, "Male")]
d[, exp := rl(attr_experience, "The candidate does NOT have previous experience as mayor")]
d[, thr := rl(attr_threat, "During the campaign, the candidate has NOT threatened non-supporters with cutting their municipal social assistance benefits")]
d[, vb := rl(attr_vote_buying, "The candidate did NOT offer money or social assistance from the municipality in exchange for the vote")]
d[, inv := rl(attr_investigation, "Currently, there is NO legal action against the candidate on issues of political integrity")]
d[, pol := rl(attr_public_policy, "The candidate has NOT made any promises to improve roads in the locality or to renovate school buildings")]
d[, inc := rl(attr_income, "Candidate does NOT have a high income and lives from their own salary")]
f <- choice ~ gen + exp + thr + vb + inv + pol + inc
terms <- c("genFemale", "expThe candidate is currently serving as mayor",
  "thrDuring the campaign, the candidate has threatened non-supporters with cutting their municipal social assistance benefits",
  "vbCandidate offered 100 RON in exchange for the vote",
  "vbCandidate offered social assistance from the municipality in exchange for the vote",
  "invThe candidate is currently being investigated by the General Anticorruption Agency",
  "invThe candidate was sentenced for previous acts of corruption by the courts",
  "polDuring the campaign, the candidate pledged to renovate schools buildings in the locality",
  "polDuring the campaign, the candidate pledged to improve roads and renovate school buildings in the locality",
  "incThe candidate has a high income that originates in a business that they manage", "(Intercept)")
out <- list()
for (step in 1:2) {
  if (step == 1) { m <- lm(f, d); b <- coef(m); se <- sqrt(diag(vcovCL(m, cluster = ~id, type = "HC1"))) }
  else { m <- lm_robust(f, d, clusters = id, se_type = "CR2"); b <- coef(m); se <- m$std.error }
  stopifnot(all(terms %in% names(b)))
  out[[step]] <- data.table(target_id = sprintf("053-%03d", seq_along(terms)), step = step,
    estimate = unname(b[terms]), se = unname(se[terms]), n_obs = nrow(d), n_resp = uniqueN(d$id),
    spec_note = if (step == 1) "LPM all attrs; CR1 by id (authors' vcovCluster)" else "LPM all attrs; CR2 by id",
    cause_guess = "")
}
fwrite(rbindlist(out), "analysis/out/e3_results/rank_053.csv")
print(rbindlist(out))
