# E3 rank 057 -- Kiratli 2024 Political Behavior, Appendix Table A-III column (2) Turkey: "Unadjusted
# Marginal Means of Conjoint Treatments" (19 targets). Table: kiratli_2024_intervention_turkey.
#
# STEP-ONE SPECIFICATION (written from the appendix and the authors' wars-do.do, read only, before any run)
#  - wars-do.do, A-III Turkey:  reg choice i.xob i.xsup i.xreg i.xmod i.xrel i.xmil if country2==1,
#    cluster(ResponseID)  then  margins i.xob i.xsup i.xreg i.xmod i.xrel i.xmil if country2==1.
#    So the "marginal means" are Stata predictive margins from the additive LPM: for level k of
#    attribute j, the sample mean of the fitted value with attribute j set to k for every profile
#    (other attributes at observed values). SE: delta method with the model's cluster-robust vcov
#    (Stata CR1: G/(G-1) * (N-1)/(N-K); sandwich::vcovCL type "HC1"), clustered by respondent.
#  - Outcome: choice (forced choice, one of two). Sample: all 1,002 Turkish respondents x 12 profiles.
#    No weights. Baselines are irrelevant for predictive margins (all levels reported).
# STEP TWO: unadjusted marginal means (mean of choice by level, cregg-style): lm_robust(choice ~ 0 + level)
#    per attribute, CR2 clustered by id, unweighted. (AMCEs are not the target quantity here.)
# CHANGES AFTER FIRST RUN: none to the estimation (re-run 2026-11-15 reproduced the draft exactly).
#  Post-run attribution only: step-2 rows 057-007 and 057-019 are discrepant because step 2 is the
#  unadjusted (raw) marginal mean while the published column is Stata predictive margins after the additive
#  LPM (wars-do.do), with SEs printed to 2 decimals (0.00 for 057-019); cause_guess = "analysis".
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
t <- fread("analysis/private/e3/targets_final.csv", colClasses = "character")[startsWith(target_id, "057-")]
d <- fread("~/.cache/conjoint_automated_duplication/raw/kiratli_2024_intervention_turkey.csv.gz", na.strings = c("NA", ""))
attrs <- c("attr_objective", "attr_support", "attr_regime", "attr_mode", "attr_religion", "attr_military")
for (a in attrs) set(d, j = a, value = factor(d[[a]]))
f <- as.formula(paste("choice ~", paste(attrs, collapse = " + ")))
m <- lm(f, d); b <- coef(m); V <- vcovCL(m, cluster = ~id, type = "HC1")
out <- list()
for (i in seq_len(nrow(t))) {
  a <- t$irw_attr[i]; lev <- t$irw_level[i]; stopifnot(lev %in% levels(d[[a]]))
  nd <- copy(d); set(nd, j = a, value = factor(rep(lev, nrow(nd)), levels = levels(d[[a]])))
  X <- model.matrix(delete.response(terms(m)), nd); g <- colMeans(X)
  s2 <- lm_robust(choice ~ 1, d[get(a) == lev], clusters = id, se_type = "CR2")
  out[[i]] <- rbind(
    data.table(target_id = t$target_id[i], step = 1, estimate = sum(g * b), se = sqrt(drop(t(g) %*% V %*% g)),
               n_obs = nrow(d), n_resp = uniqueN(d$id), spec_note = "predictive margin after additive LPM; delta SE with CR1 by id (Stata margins)"),
    data.table(target_id = t$target_id[i], step = 2, estimate = unname(coef(s2)), se = unname(s2$std.error),
               n_obs = nrow(d), n_resp = uniqueN(d$id), spec_note = "unadjusted marginal mean; CR2 by id"))
}
out <- rbindlist(out)[order(step, target_id)][, cause_guess := ""]
out[step == 2 & target_id %in% c("057-007", "057-019"), `:=`(cause_guess = "analysis",
  spec_note = paste0(spec_note, "; step-2 raw marginal mean differs from published predictive margin (2-decimal SE)"))]
fwrite(out, "analysis/out/e3_results/rank_057.csv")
print(out[, 1:4], digits = 4)
