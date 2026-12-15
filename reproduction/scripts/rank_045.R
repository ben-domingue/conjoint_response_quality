# E3 rank 045 -- Dufresne, Matsubayashi & Turgeon 2026 (SSRN), Appendix Table A1, Pooled (M1) column (6 targets).
# Table: dufresne_2026_immigrant_drivers.
#
# STEP-ONE SPECIFICATION (written from the working paper and the authors' analysis.R, read only, before any run)
#  - Estimator: analysis.R L240: glm(value ~ treat_language * treat_training + country, family = binomial("logit"))
#    on the pooled data; model-based (inverse-information) SEs as printed by modelsummary (no vcov argument).
#  - Outcome: IRW choice (1 = prefers the immigrant driver; = authors' value).
#  - Coding/baselines (analysis.R L70-76): language "Does not speak" base; training "No training from receiving
#    country" base; country factor Canada base (USA, Japan dummies). Targets: Speaks, Training, Speaks x Training,
#    USA, Japan, (Intercept).
#  - Sample: all IRW rows (3,172 with an outcome; the table's Num.Obs. 3172). No weights.
# STEP TWO: skipped (targets are logit coefficients; an LPM AMCE is a different estimand).
# CHANGES AFTER FIRST RUN: (none yet)
suppressMessages({library(data.table)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/dufresne_2026_immigrant_drivers.csv.gz", na.strings = c("NA", ""))
stopifnot(all(d$attr_language %in% c("Does not speak", "Speaks")),
          all(d$attr_training %in% c("No training from receiving country", "Training from receiving country")),
          all(d$cov_country %in% c("Canada", "USA", "Japan")), !anyNA(d$choice))
d[, `:=`(language = factor(attr_language, levels = c("Does not speak", "Speaks")),
         training = factor(attr_training, levels = c("No training from receiving country", "Training from receiving country")),
         country = factor(cov_country, levels = c("Canada", "USA", "Japan")))]
m <- glm(choice ~ language * training + country, data = d, family = binomial("logit"))
cf <- summary(m)$coefficients
tm <- c("languageSpeaks", "trainingTraining from receiving country", "languageSpeaks:trainingTraining from receiving country",
        "countryUSA", "countryJapan", "(Intercept)")
out <- data.table(target_id = sprintf("045-%03d", 1:6), step = 1, estimate = unname(cf[tm, 1]), se = unname(cf[tm, 2]),
                  n_obs = nrow(d), n_resp = uniqueN(d$id),
                  spec_note = "pooled logit choice ~ language*training + country FE (Canada base); model-based SE (analysis.R); step 2 skipped: logit-coefficient target",
                  cause_guess = "")
fwrite(out, "analysis/out/e3_results/rank_045.csv")
print(out[, 1:6], digits = 4)
