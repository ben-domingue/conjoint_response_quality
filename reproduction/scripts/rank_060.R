# E3 rank 060 -- Caton & Webb 2025 International Interactions, Appendix Table A3 (Pooled Support), Models 1-2 (7 targets).
# Table: caton_2025_sanction_vignettes.
#
# STEP-ONE SPECIFICATION (written from the article, the appendix (hand transcription of the table image) and
# the authors' ReplicationAPublicDemandTheoryOfSanctions.R, read only, before any run)
#  - Estimator (R script L467-470): Model 1 glm(sanctionynn ~ territory + cost, binomial);
#    Model 2 glm(sanctionynn ~ territory + cost + territory:cost, binomial), on the pooled data (both country
#    pairs, spbbdat); model-based SEs (summary.glm / texreg defaults).
#  - Outcome: IRW choice (sanctionyn "decision to impose sanctions was the right one", Yes = 1).
#  - Coding: territory = 1 if attr_dispute is the troops/territory story (0 = tariff); cost = 1 if the cost
#    statement is shown (attr_sanction_cost not "(not shown)").
#  - Targets in order: 001 Precipitant M1, 002 Precipitant M2, 003 Cost M1, 004 Cost M2, 005 Precipitant x
#    Cost M2, 006 Constant M1, 007 Constant M2.
#  - Sample: all 858 IRW rows (table N 858). No weights.
# STEP TWO: skipped (targets are logit coefficients; an LPM AMCE is a different estimand).
# CHANGES AFTER FIRST RUN: (none yet)
suppressMessages({library(data.table)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/caton_2025_sanction_vignettes.csv.gz", na.strings = c("NA", ""))
stopifnot(!anyNA(d$choice), uniqueN(d$attr_dispute) == 2, uniqueN(d$attr_sanction_cost) == 2)
d[, territory := as.integer(grepl("^troops moved into", attr_dispute))]
d[, cost := as.integer(attr_sanction_cost != "(not shown)")]
stopifnot(all(d[territory == 0, grepl("tariff", attr_dispute)]), all(d[cost == 1, grepl("^Experts", attr_sanction_cost)]))
c1 <- summary(glm(choice ~ territory + cost, family = binomial, data = d))$coefficients
c2 <- summary(glm(choice ~ territory + cost + territory:cost, family = binomial, data = d))$coefficients
pick <- list(c1["territory", ], c2["territory", ], c1["cost", ], c2["cost", ], c2["territory:cost", ], c1["(Intercept)", ], c2["(Intercept)", ])
out <- data.table(target_id = sprintf("060-%03d", 1:7), step = 1,
                  estimate = sapply(pick, `[`, 1), se = sapply(pick, `[`, 2),
                  n_obs = nrow(d), n_resp = uniqueN(d$id),
                  spec_note = paste0("pooled logit Model ", c(1, 2, 1, 2, 2, 1, 2), " (authors' glm); model-based SE; step 2 skipped: logit-coefficient target"),
                  cause_guess = "")
fwrite(out, "analysis/out/e3_results/rank_060.csv")
print(out[, 1:6], digits = 4)
