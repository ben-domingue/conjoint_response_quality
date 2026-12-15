## E3 rank 002 -- Bansak, Hainmueller & Hangartner 2016 Science, SM Table S9, Models 1 and 2 (Forced Choice)
## IRW table: bansak_2016_asylum. Authors' code read (not run): ConjointRegressions.R, vcovCluster.R
## (Dataverse doi:10.7910/DVN/KL0FDF).
##
## STEP-ONE SPECIFICATION (written from the SM and the authors' code before any run):
##  - Sample: all IRW rows (the 9 respondents without attribute data are already dropped, as by the
##    authors: svyp). Model 1 additionally drops rows with NA weight (147 respondents; svypw).
##  - Outcome: choice (authors' pref).
##  - Estimator: lm(pref ~ cconsist + cgender + corigin + cage + cjob + cvulner + creason + creligion +
##    clang); Model 1 weighted by weight top-coded at 6 (IRW cov_survey_weight is raw: top-code here),
##    Model 2 unweighted. No task or country terms.
##  - Baselines: No inconsistencies, Female, Syria, 21 years, Unemployed, None, political persecution,
##    Christian, fluent language. Intercept is a target (002-001, 002-029).
##  - SE: authors' vcovCluster by respondent: sandwich, dfc = M/(M-1) * (N-1)/(N-K), K = model rank.
##  - Step 2: unweighted LPM, same attributes and baselines, CR1 (stata) respondent-clustered SEs via
##    estimatr, for every AMCE target of both columns (no intercept rows). For the Model 2 targets this
##    is the same model as step one; for Model 1 targets the weight is dropped (analysis gap if off).
## CHANGES AFTER FIRST RUN: none.
## ANNOTATION after first run and 14_e3_compare.py (no specification change): step-2 rows for the weighted
##  Model 1 targets are unweighted, so cause_guess = analysis (weights).
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/bansak_2016_asylum.csv.gz", na.strings = c("NA", ""))
rl <- function(v, ref) relevel(factor(v), ref = ref)
d[, `:=`(cons = rl(attr_consistency, "No inconsistencies"), gend = rl(attr_gender, "Female"),
         orig = rl(attr_origin, "Syria"), age = rl(attr_age, "21 years"), job = rl(attr_occupation, "Unemployed"),
         vul = rl(attr_vulnerability, "None"), reas = rl(attr_reason, "Persecution for political views"),
         relig = rl(attr_religion, "Christian"), lang = rl(attr_language, "Speaks fluent [language of respondent's country]"))]
d[, w := pmin(cov_survey_weight, 6)]
f <- choice ~ cons + gend + orig + age + job + vul + reas + relig + lang
levs <- c("consMinor inconsistencies", "consMajor inconsistencies", "gendMale",
          "origAfghanistan", "origKosovo", "origEritrea", "origPakistan", "origUkraine", "origIraq",
          "age38 years", "age62 years", "jobCleaner", "jobFarmer", "jobAccountant", "jobTeacher", "jobDoctor",
          "vulPost-traumatic stress disorder (PTSD)", "vulVictim of torture", "vulNo surviving family members",
          "vulPhysically handicapped", "reasPersecution for religious beliefs", "reasPersecution for ethnicity",
          "reasSeeking better economic opportunities", "religAgnostic", "religMuslim",
          "langSpeaks broken [language of respondent's country]", "langSpeaks no [language of respondent's country]")
terms <- c("(Intercept)", levs)
vcl <- function(m, cl) {
  M <- length(unique(cl)); N <- length(cl); K <- m$rank
  uj <- apply(estfun(m), 2, function(x) tapply(x, cl, sum))
  (M / (M - 1)) * ((N - 1) / (N - K)) * sandwich(m, meat = crossprod(uj) / N)
}
dw <- d[!is.na(w)]
m1 <- lm(f, data = dw, weights = w); stopifnot(all(terms %in% names(coef(m1))))
m2 <- lm(f, data = d)
ids1 <- sprintf("002-%03d", 1:28); ids2 <- sprintf("002-%03d", 29:56)
s1 <- rbind(
  data.table(target_id = ids1, step = 1, estimate = coef(m1)[terms], se = sqrt(diag(vcl(m1, dw$id)))[terms],
             n_obs = nrow(dw), n_resp = uniqueN(dw$id), spec_note = "WLS LPM weight top-coded at 6, NA weights dropped, cluster id (authors vcovCluster)"),
  data.table(target_id = ids2, step = 1, estimate = coef(m2)[terms], se = sqrt(diag(vcl(m2, d$id)))[terms],
             n_obs = nrow(d), n_resp = uniqueN(d$id), spec_note = "OLS LPM unweighted, cluster id (authors vcovCluster)"))
r2 <- lm_robust(f, data = d, clusters = id, se_type = "stata")
s2 <- rbind(
  data.table(target_id = ids1[-1], step = 2, estimate = coef(r2)[levs], se = r2$std.error[levs],
             n_obs = nrow(d), n_resp = uniqueN(d$id), spec_note = "unweighted LPM AMCE, CR1 cluster id (published column weighted)"),
  data.table(target_id = ids2[-1], step = 2, estimate = coef(r2)[levs], se = r2$std.error[levs],
             n_obs = nrow(d), n_resp = uniqueN(d$id), spec_note = "unweighted LPM AMCE, CR1 cluster id"))
out <- rbind(s1, s2); out[, cause_guess := ""]
out[step == 2 & target_id %in% ids1, cause_guess := "analysis"]
print(out[, .(target_id, step, estimate = round(estimate, 4), se = round(se, 4), n_obs)], nrows = 200)
fwrite(out, "analysis/out/e3_results/rank_002.csv")
