# E3 rank 058 -- Dür, Huber, Mateo & Spilker 2023 IGA, Appendix Table A4, Model 1R (4 targets).
# Table: dur_2023_trade_agreement_groups.
#
# STEP-ONE SPECIFICATION (written from the appendix and the authors' analysis.R / prepTex.R /
# preparing_experimental_data.R, read only, before any run)
#  - Estimator: m1r <- lm(rating ~ ser + ipr + env + lab, df_exp): OLS of the 1-10 PTA rating on four
#    0/1 provision dummies (1 = Yes; baseline No). Intercept not targeted.
#  - SE: prepTex() reports lmtest::coeftest(mod, vcov = clubSandwich::vcovCR(mod, type = "CR0",
#    cluster = df_exp$respondent)), i.e. CR0 clustered by respondent (group), no small-sample factor;
#    implemented as sandwich::vcovCL(type = "HC0", cadjust = FALSE).
#  - Sample: all profiles with a rating (N = 2,422; 4 profiles with NA rating dropped by lm), including
#    tasks where the group chose "Neither" (rating is still given). No weights.
# STEP TWO: lm_robust, CR2 clustered by id, same dummies, unweighted.
# CHANGES AFTER FIRST RUN: none.
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/dur_2023_trade_agreement_groups.csv.gz", na.strings = c("NA", ""))
for (a in c("services", "ipr", "environment", "labour")) set(d, j = a, value = as.integer(d[[paste0("attr_", a)]] == "Yes"))
d <- d[!is.na(rating)]
f <- rating ~ services + ipr + environment + labour
tm <- c("services", "ipr", "environment", "labour")
m <- lm(f, d); se1 <- sqrt(diag(vcovCL(m, cluster = ~id, type = "HC0", cadjust = FALSE)))
m2 <- lm_robust(f, d, clusters = id, se_type = "CR2")
out <- rbind(
  data.table(target_id = sprintf("058-%03d", 1:4), step = 1, estimate = unname(coef(m)[tm]), se = unname(se1[tm]), spec_note = "OLS rating; CR0 by id (clubSandwich)"),
  data.table(target_id = sprintf("058-%03d", 1:4), step = 2, estimate = unname(coef(m2)[tm]), se = unname(m2$std.error[tm]), spec_note = "OLS rating; CR2 by id"))
out[, `:=`(n_obs = nrow(d), n_resp = uniqueN(d$id), cause_guess = "")]
setcolorder(out, c("target_id", "step", "estimate", "se", "n_obs", "n_resp", "spec_note", "cause_guess"))
fwrite(out, "analysis/out/e3_results/rank_058.csv")
print(out[, 1:6], digits = 4)
