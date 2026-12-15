## E3 rank 032 -- Schroeder & Campos 2025 PGI, Online Appendix Table A10 (overall marginal means)
## IRW table: schroeder_2025_vp_nominee. Authors' code read (not run): "Replication Script - Schroeder &
## Campos 2025.R" (Dataverse doi:10.7910/DVN/VQPVWG), section "Marginal Means (cregg & marginaleffects)".
##
## STEP-ONE SPECIFICATION (written from the appendix and the authors' code before any run):
##  - Sample: all rows of the deposit (all respondents, all 5 tasks incl. the fixed-pair task 2); IRW
##    keeps every row of vpdata.csv.
##  - Model: survey::svyglm(outcome ~ race + gender + ideology + region + experience,
##    design = svydesign(ids = ~ResponseId, weights = ~1), family = quasibinomial()); then
##    marginaleffects::marginal_means(model, newdata = <the five attributes>, wts = "cells").
##    Neither survey nor marginaleffects is available here, so it is computed directly:
##    * coefficients = logit MLE (glm binomial; quasibinomial gives the same point estimates);
##    * vcov = svyglm design-based sandwich for a one-stage cluster design with equal weights:
##      H^-1 [M/(M-1) sum_c s_c s_c'] H^-1 (scores summed by respondent, centred), no N-K factor;
##    * MM for level a of attribute A with wts = "cells": predictions on the full grid of the five
##      attributes, each grid cell weighted by its frequency in the data, averaged over cells with A = a.
##      This equals the mean of fitted probabilities over the data rows with A = a; SE by the delta
##      method (gradient = mean of p(1-p) x over those rows).
##  - Baselines (irrelevant for MMs): House member, White, Moderate, Male, Northeast.
##  - Step 2: the targets are marginal means, so the standardized estimator is the unadjusted marginal
##    mean (share chosen among profiles with the level), from an LPM of choice on the level dummies
##    without intercept, respondent-clustered CR1 SEs, one attribute at a time; all targets.
## CHANGES AFTER FIRST RUN: none.
## ANNOTATION after first run and 14_e3_compare.py (no specification change): 032-009 (Moderate) estimate
##  matches but the published SE is printed as 0.000 (impossible for a model-based MM; ours ~0.010),
##  cause_guess = source (printed table) in both steps.
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/schroeder_2025_vp_nominee.csv.gz", na.strings = c("NA", ""))
d <- d[!is.na(choice)]
d[, `:=`(race = relevel(factor(attr_race), "White"), gender = relevel(factor(attr_gender), "Male"),
         ideology = relevel(factor(attr_ideology), "Moderate"), region = relevel(factor(attr_region), "Northeast"),
         experience = relevel(factor(attr_experience), "Member of House of Representatives"))]
m <- glm(choice ~ race + gender + ideology + region + experience, data = d, family = binomial())
X <- model.matrix(m); p <- fitted(m); M <- uniqueN(d$id)
S <- estfun(m); Sc <- rowsum(S, d$id); Sc <- sweep(Sc, 2, colMeans(Sc))
Hi <- solve(crossprod(X * sqrt(p * (1 - p))))
V <- Hi %*% ((M / (M - 1)) * crossprod(Sc)) %*% Hi
tg <- list(`032-001` = c("race", "Asian"), `032-002` = c("race", "Black"), `032-003` = c("race", "Hispanic"),
           `032-004` = c("race", "White"), `032-005` = c("gender", "Female"), `032-006` = c("gender", "Male"),
           `032-007` = c("ideology", "Conservative"), `032-008` = c("ideology", "Liberal"),
           `032-009` = c("ideology", "Moderate"), `032-010` = c("region", "Northeast"),
           `032-011` = c("region", "Midwest"), `032-012` = c("region", "South"), `032-013` = c("region", "West"),
           `032-014` = c("experience", "Governor"), `032-015` = c("experience", "Member of House of Representatives"),
           `032-016` = c("experience", "Senator"), `032-017` = c("experience", "None"))
s1 <- rbindlist(lapply(names(tg), function(k) {
  a <- tg[[k]][1]; l <- tg[[k]][2]; r <- d[[a]] == l; stopifnot(sum(r) > 0)
  g <- colMeans(X[r, , drop = FALSE] * (p[r] * (1 - p[r])))
  data.table(target_id = k, step = 1, estimate = mean(p[r]), se = sqrt(drop(t(g) %*% V %*% g)))
}))
s1[, spec_note := "logit MM (cells weights = mean fitted p over rows with level), delta method, svyglm cluster sandwich by respondent"]
s2 <- rbindlist(lapply(names(tg), function(k) {
  a <- tg[[k]][1]; l <- tg[[k]][2]; d[, f := get(a)]
  r <- lm_robust(choice ~ 0 + f, data = d, clusters = id, se_type = "stata"); nm <- paste0("f", l)
  data.table(target_id = k, step = 2, estimate = coef(r)[nm], se = r$std.error[nm])
}))
s2[, spec_note := "unadjusted marginal mean (LPM on level dummies, no intercept), CR1 cluster respondent"]
out <- rbind(s1, s2); out[, `:=`(n_obs = nrow(d), n_resp = M, cause_guess = "")]
out[target_id == "032-009", `:=`(cause_guess = "source", spec_note = paste0(spec_note, "; published SE printed 0.000"))]
setcolorder(out, c("target_id", "step", "estimate", "se", "n_obs", "n_resp", "spec_note", "cause_guess"))
print(out[, .(target_id, step, estimate = round(estimate, 4), se = round(se, 4))])
fwrite(out, "analysis/out/e3_results/rank_032.csv")
