## E3 rank 016 -- Krakowski & Kursani 2023 JEPS, online appendix Table A1
## IRW table: krakowski_2023_informal_justice. Authors' code read (not run): 1_main_survey.do.
##
## STEP-ONE SPECIFICATION (written from appendix Eq. 1 / Table A1 notes and the do-file before any run):
##  - Separate model per dispute (attr_dispute Debt, Property [= "Inheritance"], Domestic violence,
##    Murder); each respondent heard one civil and one criminal vignette, so one row per respondent per
##    model.
##  - Outcome: informal justice = 1 if the "tried" answer is cleric or Kanun (do-file: bin = 1 if
##    legal_* > 1, 0 if == 1 [state]) = 1 - rating_tried_state; rows with missing outcome dropped.
##  - Primes: Resourcelessness = 1 if poor / financially doing poorly; Inefficiency = 1 if very slowly;
##    Conventions = 1 if nobody around ... (uses state). 0 otherwise.
##  - Standardization (do-file `zval`): outcome and the three primes each z-scored (mean 0, sd 1)
##    within the dispute's vignettes (the variables exist only for that dispute).
##  - Estimator: OLS `reg z_y z_t1 z_t2 z_t3`, no controls, unweighted, conventional (homoskedastic)
##    SEs (plain reg, no vce option).
##  - Step 2: same standardized regression with respondent-clustered CR1 SEs (one vignette per
##    respondent per dispute, so this is the robust-SE version). An unstandardized AMCE would not be
##    on the target's scale.
## CHANGES AFTER FIRST RUN: none.
suppressMessages({library(data.table); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/krakowski_2023_informal_justice.csv.gz", na.strings = c("NA", ""))
d[, y := 1 - rating_tried_state]
d[, t1 := as.integer(attr_resources %in% c("poor", "financially doing poorly"))]
d[, t2 := as.integer(attr_court_speed == "very slowly")]
d[, t3 := as.integer(grepl("^nobody", attr_community))]
z <- function(v) (v - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE)
disp <- c("Debt", "Property", "Domestic violence", "Murder")
res <- list()
for (k in 1:4) {
  x <- d[attr_dispute == disp[k]]
  x[, `:=`(zy = z(y), z1 = z(t1), z2 = z(t2), z3 = z(t3))]
  x <- x[!is.na(zy)]
  ids <- sprintf("016-%03d", c(k, k + 4, k + 8))
  m <- lm(zy ~ z1 + z2 + z3, data = x)
  res[[length(res) + 1]] <- data.table(target_id = ids, step = 1, estimate = coef(m)[2:4], se = sqrt(diag(vcov(m)))[2:4],
    n_obs = nrow(x), n_resp = uniqueN(x$id), spec_note = "OLS z(informal) on z primes, per dispute, classical SE")
  m2 <- lm_robust(zy ~ z1 + z2 + z3, data = x, clusters = id, se_type = "stata")
  res[[length(res) + 1]] <- data.table(target_id = ids, step = 2, estimate = coef(m2)[2:4], se = m2$std.error[2:4],
    n_obs = nrow(x), n_resp = uniqueN(x$id), spec_note = "OLS z(informal) on z primes, per dispute, CR1 cluster id")
}
out <- rbindlist(res); out[, cause_guess := ""]
setorder(out, step, target_id)
print(out[, .(target_id, step, estimate = round(estimate, 4), se = round(se, 4), n_obs)])
fwrite(out, "analysis/out/e3_results/rank_016.csv")
