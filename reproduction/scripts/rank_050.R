# E3 rank 050 -- Gereke & Ruedin 2023 Socius, Supplement Table 2, column (1) only (10 targets).
# Table: gereke_2023_trust.
#
# STEP-ONE SPECIFICATION (written from the supplement and the authors' ReplicationDoFile_GerekeRuedin.do,
# read only, before any run)
#  - Estimator (do-file L130): `reg t1 i.country_id##i.profile_t1, robust`: OLS of the trust decision
#    (IRW choice, sent = 1) on country x alter-profile cells, HC1 robust SEs (= sandwich vcovHC "HC1").
#  - Coding: country_id 1 USA (base), 2 South Africa, 3 Switzerland; profile_t1 1 female citizen (base),
#    2 female non-citizen, 3 male citizen, 4 male non-citizen (from the esttab labels). Swiss alters are
#    all female in vignette 1, so Switzerland x male cells are empty and drop out (Stata omits them).
#  - Targets: South Africa, Switzerland, the three profile main effects, SA x {3 profiles},
#    CH x female non-citizen, constant.
#  - Sample: all IRW trust rows (3,059 = table N); no restriction in the do-file. No weights.
# STEP TWO: the targets are coefficients of a saturated country x cell model, not AMCEs; the standardized
#  run keeps the same model and changes only the SE to CR2 clustered by id (one row per respondent, so this
#  is HC2), unweighted.
# CHANGES AFTER FIRST RUN: (none yet)
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
pooled <- path.expand("~/.cache/conjoint_automated_duplication/raw/gereke_2023_trust.csv.gz")
if (file.exists(pooled)) d <- fread(pooled, na.strings = c("NA", "")) else {
  # v5.0 ADAPTATION (IRW 724 split the pooled table by country; logged in plan/prespec_E3.md): stack the three
  # country tables, keep ids distinct across countries, and set cov_country if a country table omits it.
  cc <- c(us = "United States", za = "South Africa", ch = "Switzerland")
  d <- rbindlist(lapply(names(cc), function(k) {
    x <- fread(sprintf("~/.cache/conjoint_automated_duplication/raw/gereke_2023_trust_%s.csv.gz", k), na.strings = c("NA", ""))
    x[, id := paste(k, id)]; if (!"cov_country" %in% names(x)) x[, cov_country := cc[[k]]]; x }), fill = TRUE)
}
stopifnot(!anyNA(d$choice), all(d$cov_country %in% c("United States", "South Africa", "Switzerland")))
d[, prof := factor(paste(attr_gender, attr_nationality), levels = c("female citizen", "female non-citizen", "male citizen", "male non-citizen"))]
stopifnot(!anyNA(d$prof))
d[, `:=`(SA = as.integer(cov_country == "South Africa"), CH = as.integer(cov_country == "Switzerland"),
         p2 = as.integer(prof == "female non-citizen"), p3 = as.integer(prof == "male citizen"), p4 = as.integer(prof == "male non-citizen"))]
f <- choice ~ SA + CH + p2 + p3 + p4 + SA:p2 + SA:p3 + SA:p4 + CH:p2   # CH:p3, CH:p4 empty cells
tm <- c("SA", "CH", "p2", "p3", "p4", "SA:p2", "SA:p3", "SA:p4", "CH:p2", "(Intercept)")
m1 <- lm(f, d); stopifnot(!anyNA(coef(m1)))
se1 <- sqrt(diag(vcovHC(m1, type = "HC1")))
m2 <- lm_robust(f, d, clusters = id, se_type = "CR2")
ids <- sprintf("050-%03d", 1:10)
out <- rbind(
  data.table(target_id = ids, step = 1, estimate = unname(coef(m1)[tm]), se = unname(se1[tm]), spec_note = "OLS sent ~ country x alter cell (do-file reg ..., robust); HC1"),
  data.table(target_id = ids, step = 2, estimate = unname(coef(m2)[tm]), se = unname(m2$std.error[tm]), spec_note = "same saturated model (not an AMCE: targets are cell coefficients); CR2 by id"))
out[, `:=`(n_obs = nrow(d), n_resp = uniqueN(d$id), cause_guess = "")]
setcolorder(out, c("target_id", "step", "estimate", "se", "n_obs", "n_resp", "spec_note", "cause_guess"))
fwrite(out, "analysis/out/e3_results/rank_050.csv")
print(out[, 1:6], digits = 4)
