## E3 rank 23: Tyllianakis, Will, Vaclavik & Ziv (2025, J. Nature Conservation), Table 3, UK columns.
## IRW table: tyllianakis_2025_agri_schemes_uk (107 English farmers, 6 labelled choice cards, 4 schemes
## + "No scheme" opt-out; no authors' code in the deposit).
##
## STEP-ONE SPECIFICATION (from the article, sections 3.1-3.3, 4.1, Table 1, Table 3 and fn. 2; written
## before any run):
##   Estimator: panel mixed logit (Stata mixlogit, Hole 2007; maximum simulated likelihood), labelled
##     design. Utility of scheme j: ASC_j (FLOWER, COVER, GRASS, ARB_GRASS; opt-out utility = 0) +
##     CONTRACT1, CONTRACT10 (base 5 years) + SUPPORT (base no support) + ADMIN_LOW, ADMIN_HIGH (base
##     medium) + COMPENSATION (continuous payment per ha per year). "All parameters are considered to
##     follow a normal distribution apart from compensation which followed a log-normal one"; Table 3
##     reports SDs only for the five contract characteristics and compensation, so the four ASCs are
##     fixed and those six are random (uncorrelated, the mixlogit default). No interactions (Table 3 =
##     the MXL "with no interaction terms").
##   Draws: not stated; mixlogit default 50 Halton draws per respondent (logitr default, also Halton).
##   Sample: the 107 retained UK farmers (fn. 2 removal of serial "no scheme"+"generally unwilling"
##     respondents, incomplete and speeders, already applied in the IRW table: N = 107 as in Table 2/3).
##   Weights: none. SE: model-based (mixlogit default, inverse Hessian/OPG; logitr uses the Hessian).
##   Compensation: entered in GBP as displayed (IRW attr_payment; estimated in GBP 1,000 for numerical
##     stability and back-transformed). Lognormal: b = exp(mu + s z). Target rows: "COMPENSATION"
##     (coefficient row) is taken as the mean of the lognormal distribution exp(mu + s^2/2) and
##     "COMPENSATION'" (marked "median value") as the median exp(mu); SEs by delta method. These
##     mappings are a pre-run reading of an ambiguous table.
##   SDs: reported as absolute values (the sign of a normal SD is not identified).
##   MRS: b_k / median compensation coefficient (Table 3 note: median of MRS distribution, Krinsky-Robb
##     SE); 10,000 Krinsky-Robb draws from the estimated parameter distribution, median and SD of the
##     draws. Published UK MRS is "converted in Euros" at an unstated rate; ours stay in GBP, so the
##     MRS rows are expected to differ by the exchange rate.
## STEP TWO: skipped (mixed-logit target; step one only).
## CHANGE LOG: (2026-11-15) cause_guess column filled in the results file after 14_e3_compare.py
##   ("analysis" for discrepant rows, blank otherwise); no change to the specification or estimates.
suppressMessages({library(data.table); library(logitr)})
set.seed(20261116)
d <- fread("~/.cache/conjoint_automated_duplication/raw/tyllianakis_2025_agri_schemes_uk.csv.gz",
           na.strings = c("NA", ""), colClasses = "character")
d[, `:=`(id = as.integer(id), task = as.integer(task), profile = as.integer(profile), choice = as.integer(choice))]
d[, pay := as.numeric(gsub("[^0-9.]", "", attr_payment)) / 1000]
sch <- c("Flower areas/strips", "Cover crops", "Maintaining permanent grassland",
         "Converting arable land to permanent grassland")
nm <- c("FLOWER", "COVER", "GRASS", "ARB_GRASS")
for (k in 1:4) d[[nm[k]]] <- as.integer(d$attr_scheme == sch[k])
d[, `:=`(CONTRACT1 = as.integer(attr_duration == "1 year"), CONTRACT10 = as.integer(attr_duration == "10 years"),
         SUPPORT = as.integer(attr_advisory_support == "Yes, free of charge"),
         ADMIN_LOW = as.integer(attr_admin_effort == "Low"), ADMIN_HIGH = as.integer(attr_admin_effort == "High"))]
xv <- c(nm, "CONTRACT1", "CONTRACT10", "SUPPORT", "ADMIN_LOW", "ADMIN_HIGH", "pay")
oo <- unique(d[, .(id, task)])
oo[, choice := as.integer(d[, sum(choice), by = .(id, task)][oo, on = .(id, task)]$V1 == 0)]
oo[, profile := 5L]; for (v in xv) oo[[v]] <- 0
L <- rbind(d[, c("id", "task", "profile", "choice", xv), with = FALSE], oo[, c("id", "task", "profile", "choice", xv), with = FALSE])
setorder(L, id, task, profile); L[, obsID := .GRP, by = .(id, task)]
stopifnot(L[, sum(choice), by = obsID][, all(V1 == 1)])
rp <- c(CONTRACT1 = "n", CONTRACT10 = "n", SUPPORT = "n", ADMIN_LOW = "n", ADMIN_HIGH = "n", pay = "ln")
m <- logitr(data = as.data.frame(L), outcome = "choice", obsID = "obsID", panelID = "id", pars = xv,
            randPars = rp, numDraws = 50, drawType = "halton", numMultiStarts = 10)
print(summary(m))
b <- coef(m); V <- vcov(m); s <- sqrt(diag(V))
mu <- b[["pay"]]; sg <- b[["sd_pay"]]
## per-GBP scale: divide by 1000
med <- exp(mu) / 1000; g_med <- c(pay = med)
mean_ <- exp(mu + sg^2 / 2) / 1000
se_med <- sqrt(med^2 * V["pay", "pay"])
gm <- c(mean_, mean_ * sg); se_mean <- sqrt(drop(t(gm) %*% V[c("pay", "sd_pay"), c("pay", "sd_pay")] %*% gm))
dr <- MASS::mvrnorm(10000, b, V)
mrs <- function(k) { x <- dr[, k] / (exp(dr[, "pay"]) / 1000); c(median(x), sd(x)) }
tg <- fread("analysis/private/e3/targets_final.csv", colClasses = "character", na.strings = NULL)[rank == "23"]
map <- c(FLOWER = "023-001", COVER = "023-003", GRASS = "023-005", ARB_GRASS = "023-007", CONTRACT1 = "023-009",
         CONTRACT10 = "023-011", SUPPORT = "023-013", ADMIN_LOW = "023-015", ADMIN_HIGH = "023-017")
rows <- list()
for (k in names(map)) {
  i <- as.integer(substr(map[[k]], 5, 7))
  rows[[length(rows) + 1]] <- data.table(target_id = map[[k]], estimate = b[[k]], se = s[[k]], spec_note = "MXL mean coef (logitr 50 Halton)", cause_guess = "")
  r <- mrs(k)
  rows[[length(rows) + 1]] <- data.table(target_id = sprintf("023-%03d", i + 1), estimate = r[1], se = r[2],
                                         spec_note = "MRS GBP/ha/yr median Krinsky-Robb (published EUR)", cause_guess = "analysis: published MRS converted to EUR at unstated rate")
}
rows[[length(rows) + 1]] <- data.table(target_id = "023-019", estimate = mean_, se = se_med * 0 + se_mean, spec_note = "lognormal mean exp(mu+s2/2) per GBP; delta SE", cause_guess = "")
sdmap <- c(CONTRACT1 = "023-020", CONTRACT10 = "023-021", SUPPORT = "023-022", ADMIN_LOW = "023-023", ADMIN_HIGH = "023-024")
for (k in names(sdmap)) rows[[length(rows) + 1]] <- data.table(target_id = sdmap[[k]], estimate = abs(b[[paste0("sd_", k)]]),
  se = s[[paste0("sd_", k)]], spec_note = "MXL SD (abs)", cause_guess = "")
rows[[length(rows) + 1]] <- data.table(target_id = "023-025", estimate = med, se = se_med, spec_note = "lognormal median exp(mu) per GBP; delta SE", cause_guess = "")
res <- rbindlist(rows)[, `:=`(step = 1L, n_obs = uniqueN(L$obsID), n_resp = uniqueN(L$id))]
setcolorder(res, c("target_id", "step", "estimate", "se", "n_obs", "n_resp", "spec_note", "cause_guess"))
setorder(res, target_id); res[, `:=`(estimate = signif(estimate, 6), se = signif(se, 6))]
print(res); cat("logLik", m$logLik, "\n")
fwrite(res, "analysis/out/e3_results/rank_023.csv")
