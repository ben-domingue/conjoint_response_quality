# E3 rank 040 -- Guidi, Moro & Poletti 2026, Business and Politics, Table 2 (27 targets, 9 per country).
# Tables: guidi_2026_fdi_france / _germany / _italy.
#
# STEP-ONE SPECIFICATION (written from the article and the authors' analysis.R, read only, before any run)
#  - Estimator: linear probability model (svyglm gaussian with ids = ~record, weights = ~1), estimated
#    separately by country; all seven attributes entered together (amce_formula in analysis.R).
#  - Outcome: choice (1 = government should block the acquisition). Reported in percentage points (x100).
#  - Baselines (first factor levels in analysis.R): relative gains = "more benefit to foreign country"
#    (IRW: more benefit to the acquiring company's country); acquiring country = EU member state;
#    size = small; performance = economic distress; technology = high-tech; sector = ICT;
#    openness = less open.
#  - Targets: H1 = the two relative-gain coefficients. H2a = China coefficient (vs EU) and
#    China minus US / UK / India / Saudi Arabia. H2b = (US + UK)/3 - (China + SA + India)/3 (EU baseline
#    is 0, so allies = mean of EU, US, UK). H2c = -(China + US + UK + SA + India)/5.
#    Published SEs are unadjusted (Holm only changes CI/p), so SEs are compared directly.
#  - Sample: whole IRW table (deposit holds screener passers only, as in the article). No weights.
#  - SE: respondent-clustered linearization (svyglm). Implemented as sandwich::vcovCL(type = "HC0",
#    cadjust = TRUE), i.e. G/(G-1) adjustment, which is what svyglm's design-based variance gives.
# STEP TWO: lm_robust (CR2, clusters = id), same formula and baselines, unweighted; contrasts from the
#    CR2 vcov.
# CHANGES AFTER FIRST RUN: none.
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
raw <- "~/.cache/conjoint_automated_duplication/raw"
ctry <- c(france = "France", germany = "Germany", italy = "Italy")
start <- c(france = 1, germany = 10, italy = 19)
out <- list()
for (k in names(ctry)) {
  cc <- ctry[[k]]
  d <- fread(file.path(raw, paste0("guidi_2026_fdi_", k, ".csv.gz")), na.strings = c("NA", ""))
  rg <- c(paste0("the investment will bring more economic benefit to the country where the acquiring company is based than to ", cc),
          paste0("the investment will bring equal economic benefit to the country where the acquiring company is based and ", cc),
          paste0("the investment will bring less economic benefit to the country where the acquiring company is based than to ", cc))
  d[, rg := factor(attr_relative_gains, levels = rg, labels = c("foreign", "equal", "home"))]
  d[, ac := factor(attr_acquiring_country, levels = c("an EU Member State", "China", "United States", "United Kingdom", "Saudi Arabia", "India"),
                   labels = c("EU", "CN", "US", "UK", "SA", "IN"))]
  d[, sz := relevel(factor(attr_target_size), ref = "a small company (less than 50 employees)")]
  d[, pf := relevel(factor(attr_target_performance), ref = "the company is in economic distress")]
  d[, tc := relevel(factor(attr_target_technology), ref = "high-tech firm")]
  d[, sc := relevel(factor(attr_target_sector), ref = "information and communication")]
  d[, op := relevel(factor(attr_reciprocity), ref = grep("less open", unique(attr_reciprocity), value = TRUE))]
  stopifnot(!anyNA(d[, .(rg, ac, sz, pf, tc, sc, op)]))
  d[, y := 100 * choice]
  f <- y ~ rg + ac + sz + pf + tc + sc + op
  L <- function(w) { v <- setNames(rep(0, length(b)), names(b)); v[names(w)] <- w; v }
  for (step in 1:2) {
    if (step == 1) { m <- lm(f, d); b <- coef(m); V <- vcovCL(m, cluster = ~id, type = "HC0", cadjust = TRUE) }
    else { m <- lm_robust(f, d, clusters = id, se_type = "CR2"); b <- coef(m); V <- vcov(m) }
    cons <- list(L(c(rgequal = 1)), L(c(rghome = 1)), L(c(acCN = 1)), L(c(acCN = 1, acUS = -1)), L(c(acCN = 1, acUK = -1)),
                 L(c(acCN = 1, acIN = -1)), L(c(acCN = 1, acSA = -1)),
                 L(c(acUS = 1/3, acUK = 1/3, acCN = -1/3, acSA = -1/3, acIN = -1/3)),
                 L(c(acCN = -1/5, acUS = -1/5, acUK = -1/5, acSA = -1/5, acIN = -1/5)))
    for (j in seq_along(cons)) {
      w <- cons[[j]]
      out[[length(out) + 1]] <- data.table(target_id = sprintf("040-%03d", start[[k]] + j - 1), step = step,
        estimate = sum(w * b), se = sqrt(drop(t(w) %*% V %*% w)), n_obs = nrow(d), n_resp = uniqueN(d$id),
        spec_note = if (step == 1) "LPM pp; vcovCL HC0 G/(G-1) by id (svyglm); contrasts per analysis.R" else "LPM pp; CR2 by id",
        cause_guess = "")
    }
  }
}
res <- rbindlist(out)
fwrite(res, "analysis/out/e3_results/rank_040.csv")
print(res)
