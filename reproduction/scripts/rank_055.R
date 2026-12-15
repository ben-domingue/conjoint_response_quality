# E3 rank 055 -- Becker 2026 PSRM, Table 4, "Text" column (4 targets). Table: becker_2026_housing_text.
#
# STEP-ONE SPECIFICATION (written from the article and the authors' replication.R / Table_4.csv, read only,
# before any run)
#  - The article says only "reported as the marginal effect on the probability of voting yes"; Table 4
#    prints AIC/BIC. replication.R resolves it: text_glm = glm(text_treatment_numeric ~ apartment +
#    blk_treat + price, family = binomial(logit)); me_text = margins(text_glm) (average marginal effects).
#  - Coding (replication.R): apartment = 1 if "Apartments" (0/1 integer), blk_treat = 1 if "Mostly Black"
#    (0/1 integer), price = factor with levels 1500 (baseline) / 3000 / 4500. Outcome choice (1 = Yes).
#  - margins() treats integer 0/1 regressors as continuous, so the apartment and Black-family AMEs are
#    average derivatives mean(dlogis(eta)) * beta; the price AMEs are average discrete changes from
#    1500. SEs: delta method with the model-based (non-robust) glm vcov, as margins does by default
#    (implemented with the analytic Jacobian rather than margins' numerical one).
#  - Sample: text-mode respondents in the authors' analysis sample (IRW table = that sample, n = 1,706,
#    one profile each). No weights. Baselines: single family / mostly White / $1,500.
# STEP TWO: LPM (lm_robust, CR2 clustered by id; one profile per respondent, so equivalent to HC2),
#    same dummies and baselines, unweighted.
# CHANGES AFTER FIRST RUN: none.
suppressMessages({library(data.table); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/becker_2026_housing_text.csv.gz", na.strings = c("NA", ""))
# v5.0 ADAPTATION (IRW 724 keep-all rebuild; logged in plan/prespec_E3.md): restrict to the authors' sample with the
# flag documented in the IRW header. No-op on v4.2, where the flag column does not exist.
if ("cov_recaptcha_score" %in% names(d)) d <- d[!is.na(cov_recaptcha_score) & cov_recaptcha_score >= 0.5 & !is.na(cov_duration_sec) & cov_duration_sec > 120 & cov_attention_pass %in% 1]
d[, apartment := as.integer(attr_housing_type == "Apartments")]
d[, blk_treat := as.integer(attr_racial_makeup == "Expected Racial Makeup: Mostly Black")]
d[, price := factor(sub(".*\\$", "", attr_monthly_cost), levels = c("1500", "3000", "4500"))]
stopifnot(!anyNA(d[, .(apartment, blk_treat, price, choice)]))
f <- choice ~ apartment + blk_treat + price
m <- glm(f, d, family = binomial("logit")); b <- coef(m); V <- vcov(m); X <- model.matrix(m)
eta <- drop(X %*% b); p <- plogis(eta); dp <- p * (1 - p)
ame_cont <- function(k) {          # average derivative wrt continuous regressor k
  g <- colMeans(dp * (1 - 2 * p) * b[k] * X); g[k] <- g[k] + mean(dp)
  c(mean(dp) * b[k], sqrt(drop(t(g) %*% V %*% g)))
}
ame_disc <- function(lev) {        # average discrete change price lev vs 1500
  X0 <- X; X0[, c("price3000", "price4500")] <- 0; X1 <- X0; X1[, paste0("price", lev)] <- 1
  e0 <- drop(X0 %*% b); e1 <- drop(X1 %*% b)
  g <- colMeans(dlogis(e1) * X1 - dlogis(e0) * X0)
  c(mean(plogis(e1) - plogis(e0)), sqrt(drop(t(g) %*% V %*% g)))
}
s1 <- rbind(ame_cont("apartment"), ame_cont("blk_treat"), ame_disc("3000"), ame_disc("4500"))
m2 <- lm_robust(f, d, clusters = id, se_type = "CR2")
tm <- c("apartment", "blk_treat", "price3000", "price4500")
out <- rbind(
  data.table(target_id = sprintf("055-%03d", 1:4), step = 1, estimate = s1[, 1], se = s1[, 2],
             spec_note = "logit AME (margins: 0/1 as continuous); model-based delta SE"),
  data.table(target_id = sprintf("055-%03d", 1:4), step = 2, estimate = unname(coef(m2)[tm]), se = unname(m2$std.error[tm]),
             spec_note = "LPM; CR2 by id"))
out[, `:=`(n_obs = nrow(d), n_resp = uniqueN(d$id), cause_guess = "")]
setcolorder(out, c("target_id", "step", "estimate", "se", "n_obs", "n_resp", "spec_note", "cause_guess"))
fwrite(out, "analysis/out/e3_results/rank_055.csv")
print(out[, 1:6], digits = 4)
