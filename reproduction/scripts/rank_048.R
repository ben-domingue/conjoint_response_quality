# E3 rank 048 -- Kodapanakkal, Brandt, Kogler & van Beest 2020 CHB, Supplementary Table 1, Banking block (6 targets).
# Table: kodapanakkal_2020_banking.
#
# STEP-ONE SPECIFICATION (written from the article, the supplement and the authors' AnalysesAndGraphs.R and
# Data Preparation Banking.R, read only, before any run)
#  - The text calls the per-domain model a "mixed logistic regression ... nested only within participants",
#    but the authors' code for the per-domain estimates (AnalysesAndGraphs.R L127-136, "Estimate choice each
#    domain", the Fig. 4 numbers that the supplement tabulates) is cregg::cj(data3a, res ~ StatusQuo +
#    OutcomeFavorability + DataSharing + DataProtection, id = ~ID, by = ~domain): a per-domain OLS AMCE on the
#    stacked A/B rows (res = 1 if that version chosen; "Neither" = 0 on both rows) with respondent-clustered
#    SEs. The code is followed. cregg fits survey::svyglm on a one-stage cluster design (ids = ID, no weights):
#    the vcov is the cluster sandwich with factor G/(G-1) only, reproduced here as sandwich::vcovCL(type =
#    "HC0", cadjust = TRUE). (The all-domain block uses lmer; it is not a target.)
#  - Status quo (IRW trial_framing) is between-subjects and enters as a regressor like the attributes
#    (reference "Used" = already in use); its coefficient is the change in the per-version choice probability.
#  - Baselines: outcome "decreases your chances" (Not favorable); sharing "does not share it with anyone"
#    (Not Shared); protection "not encrypted and not stored securely" (Not protected); framing Used.
#  - Sample: IRW banking rows with non-missing choice (authors' na.omit; 7,102 rows = tech3a.csv). No weights.
# STEP TWO: lm_robust, same formula and baselines (framing included), unweighted, CR2 clustered by id.
# CHANGES AFTER FIRST RUN: none to the estimation. Post-run attribution only: 048-004 (governmental sharing)
#  is outside the rounding of the printed point estimate, but the printed 95% CI is reproduced from this
#  estimate and SE (the CI midpoint is about -0.195, which rounds to -0.20, not the printed -0.19), so the
#  printed point looks truncated rather than rounded: cause_guess "source" (reporting) for that row.
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/kodapanakkal_2020_banking.csv.gz", na.strings = c("NA", ""))
d <- d[!is.na(choice)]
f_ <- function(x, l) { stopifnot(all(x %in% l)); factor(x, levels = l) }
d[, `:=`(
  sq = f_(trial_framing, c("Used", "Brand New", "New but Used")),
  outc = f_(attr_outcome, c("This technology decreases your chances of receiving a discount", "This technology increases your chances of receiving a discount")),
  share = f_(attr_data_sharing, c("The bank uses the data and does not share it with anyone", "The bank may share the data with governmental institutions", "The bank may share the data with other private companies")),
  prot = f_(attr_data_protection, c("Data is not encrypted and not stored securely", "Data is encrypted and stored securely")))]
f <- choice ~ sq + outc + share + prot
tm <- c("sqBrand New", "sqNew but Used", "outcThis technology increases your chances of receiving a discount",
        "shareThe bank may share the data with governmental institutions", "shareThe bank may share the data with other private companies",
        "protData is encrypted and stored securely")
m1 <- lm(f, d); se1 <- sqrt(diag(vcovCL(m1, cluster = ~id, type = "HC0", cadjust = TRUE)))
m2 <- lm_robust(f, d, clusters = id, se_type = "CR2")
ids <- sprintf("048-%03d", 1:6)
out <- rbind(
  data.table(target_id = ids, step = 1, estimate = unname(coef(m1)[tm]), se = unname(se1[tm]), spec_note = "per-domain OLS AMCE (authors' cregg::cj code, not the mixed logit named in the text); framing + 3 attrs; cluster sandwich G/(G-1) by id"),
  data.table(target_id = ids, step = 2, estimate = unname(coef(m2)[tm]), se = unname(m2$std.error[tm]), spec_note = "OLS framing + 3 attrs; CR2 by id"))
out[, `:=`(n_obs = nrow(d), n_resp = uniqueN(d$id), cause_guess = "")]
out[target_id == "048-004", `:=`(cause_guess = "source", spec_note = paste0(spec_note, "; printed CI is reproduced, printed point appears truncated not rounded"))]
setcolorder(out, c("target_id", "step", "estimate", "se", "n_obs", "n_resp", "spec_note", "cause_guess"))
fwrite(out, "analysis/out/e3_results/rank_048.csv")
print(out[, 1:6], digits = 4)
