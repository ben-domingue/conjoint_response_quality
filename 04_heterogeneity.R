# Heterogeneity vs noise: do respondents differ in their preferences, beyond
# what binary-choice noise around shared attribute effects would produce?
#
# Per table: (1) pooled logit of y (chose profile 1) on attribute differences D
# gives fixed effects beta; the per-attribute utility-difference scores
# s_a = D_a %*% beta_a (one column per attribute) carry the content of each task.
# (2) Mixed logit  logit P(y=1) = (d0 + u_i) + sum_a (1 + b_ia) s_a  with
# independent random intercept u_i and random slopes b_ia by respondent
# (glmmTMB). A full random-slope model on every attribute-level dummy is not
# identified with ~5 tasks per person (checked on hainmueller_2014_immigrant:
# non-PD Hessian, slope SDs of 10-35 logits), so slopes are on attribute scores.
# (3) Heterogeneity summary, invariant to the reference level: the SD across
# respondents of the predicted utility difference, averaged over the observed
# pairs, het = sqrt(mean_j sum_a s_ja^2 sigma_a^2); reported alongside the
# signal scale sqrt(mean_j (D_j beta)^2) and the intercept SD.
# (4) Noise-only benchmark: N_SIM datasets simulated from the fixed-effects fit
# on the real design (no heterogeneity), refitted with (1)-(3); the real
# estimate is compared with that null distribution and bias-corrected.
# (5) Predictive check: within-respondent task hold-out folds, IMV of the mixed
# model (respondent BLUPs) over the fixed-effects model.
#
# Run from the project root:  Rscript 04_heterogeneity.R
# TABLES="a,b" names tables; N_TABLES=all (default) uses every table 02 fitted
# with >= 3 tasks; N_TABLES=2 uses hainmueller_2014_immigrant and
# bansak_2021_austerity_spain. N_SIM (default 50) null refits; WORKERS (default 8).
# REFIT=0 rebuilds outputs from the cached fits only. FIT_ONLY=1 fits and caches
# the requested tables and stops before writing any shared output (for cluster
# array jobs, one table per task; see sherlock/).
# Each table's results are cached in results/heterogeneity/per_table/<table>.rds:
# summary, fixed effects, variance components and diagnostics, per-respondent
# BLUPs, the held-out predictions (id, task, fold, y, p0, p1) and all null draws.
# Delete a file to refit that table.

source("R/common.R")
suppressPackageStartupMessages({ library(ggplot2); library(scales); library(metafor); library(glmmTMB)
                                 library(future); library(furrr) })
pdf(NULL)

OUT      <- file.path(RES_DIR, "heterogeneity"); dir.create(OUT, showWarnings = FALSE)
PT_DIR   <- Sys.getenv("PT_DIR", file.path(OUT, "per_table")); dir.create(PT_DIR, showWarnings = FALSE)   # skip-if-exists per table
TEX      <- file.path(RES_DIR, "tables")
N_SIM    <- as.integer(Sys.getenv("N_SIM", "50"))
WORKERS  <- as.integer(Sys.getenv("WORKERS", "8"))
MAX_RESP <- 3000
SEED     <- 20261010
MIN_TASKS_DESIGN <- 3
REFIT    <- Sys.getenv("REFIT", "1") == "1"
FIT_ONLY <- Sys.getenv("FIT_ONLY", "0") == "1"
if (FIT_ONLY && !nzchar(Sys.getenv("TABLES"))) stop("FIT_ONLY=1 needs TABLES")

if (!FIT_ONLY) {   # FIT_ONLY takes TABLES as given: the list was checked when it was made, and needs no 01/02 outputs
tl   <- fread(file.path(RES_DIR, "descriptives", "table_level.csv"))
prev <- fread(file.path(RES_DIR, "left_bias", "per_table.csv"))[is.na(note) | note == ""]
elig <- merge(prev[, .(table, n_resp_total = n_resp, n_flags_02 = n_flags)],
              tl[, .(table, n_tasks_design = n_tasks, n_attr_design = n_attributes,
                     presentation, attr_order, domain, analysis_set, doi_paper)], by = "table")
elig <- merge(elig, fread(file.path(RES_DIR, "inventory", "inventory.csv"))[, .(table, same_pair_share)], by = "table")
elig <- elig[analysis_set %in% c("02/04", "02/03/04")]   # >= MIN_TASKS_DESIGN tasks
tabs <- if (nzchar(Sys.getenv("TABLES"))) strsplit(Sys.getenv("TABLES"), ",")[[1]] else
  switch(Sys.getenv("N_TABLES", "all"), all = elig$table,
         head(c("hainmueller_2014_immigrant", "bansak_2021_austerity_spain", elig$table), as.integer(Sys.getenv("N_TABLES"))))
tabs <- intersect(tabs, elig$table)
} else tabs <- strsplit(Sys.getenv("TABLES"), ",")[[1]]
message(length(tabs), " tables")
if (!length(tabs)) stop("no eligible tables requested")

# ---- helpers
# IMV of predictions p1 over p0 for binary y (Domingue et al.): w(p) is the
# coin-flip probability with the same mean log-likelihood as p.
# Predictions worse than chance (mean ll below log 0.5) have no w in [0.5, 1);
# they are floored at w = 0.5, so the IMV is bounded below but still negative.
w_of <- function(ll) { if (ll <= log(0.5)) return(0.5)
                       f <- function(w) w * log(w) + (1 - w) * log(1 - w) - ll
                       uniroot(f, c(0.5, 1 - 1e-9), tol = 1e-10)$root }
imv <- function(y, p0, p1) {
  cl <- function(p) pmin(pmax(p, 1e-3), 1 - 1e-3)
  ll <- function(p) mean(y * log(cl(p)) + (1 - y) * log(1 - cl(p)))
  w0 <- w_of(ll(p0)); w1 <- w_of(ll(p1)); (w1 - w0) / w0
}

# Attribute scores from a fixed-effects logit: S (tasks x attributes) with
# S[, a] = D[, cols of a] %*% beta[cols of a]; also the intercept and index.
attr_scores <- function(y, D, attr_of) {
  m <- glm(y ~ D, family = binomial)
  b <- coef(m)[-1]; b[is.na(b)] <- 0
  S <- sapply(split(seq_along(attr_of), attr_of), function(j) drop(D[, j, drop = FALSE] %*% b[j]))
  S <- S[, apply(S, 2, sd) > 0, drop = FALSE]
  list(S = S, b = b, b0 = unname(coef(m)[1]), eta = unname(coef(m)[1] + drop(D %*% b)))
}

fit_mixed <- function(y, id, S, newdata = NULL) {
  colnames(S) <- paste0("a", seq_len(ncol(S)))
  dat <- data.frame(y = y, id = factor(id), S)
  rhs <- paste(colnames(S), collapse = " + ")
  f <- as.formula(paste("y ~", rhs, "+ (1 | id) + diag(0 +", rhs, "| id)"))
  # boundary (zero-variance) fits warn about a non-PD Hessian; the flag below records it
  m <- suppressWarnings(glmmTMB(f, family = binomial, data = dat, control = glmmTMBControl(parallel = 1)))
  vc <- VarCorr(m)$cond
  sig2 <- c(diag(vc$id), diag(vc$id.1))            # intercept var, then slope vars
  names(sig2) <- c("intercept", colnames(S))
  het <- sqrt(mean(drop(S^2 %*% sig2[-1])))        # across-person SD of utility difference, averaged over pairs
  list(m = m, sig2 = sig2, het = het, int_sd = sqrt(sig2[[1]]),
       ok = isTRUE(m$sdr$pdHess) && m$fit$convergence == 0,
       diag = list(pdHess = isTRUE(m$sdr$pdHess), convergence = m$fit$convergence,
                   message = m$fit$message, max_grad = max(abs(m$sdr$gradient.fixed))))
}

fit_one <- function(tab) {
  f_out <- file.path(PT_DIR, paste0(tab, ".rds"))
  if (file.exists(f_out)) return(readRDS(f_out))
  if (!REFIT) return(NULL)
  t0 <- Sys.time()
  d  <- read_conj(tab)
  tf <- tasks_frame(d); t <- tf$t; D <- tf$D
  attrs <- grep("^attr_", names(d), value = TRUE)          # dummy -> attribute: longest attribute-name prefix
  attrs <- attrs[order(-nchar(attrs))]
  attr_of <- vapply(colnames(D), function(cn) attrs[startsWith(cn, attrs)][1], character(1))
  set.seed(SEED)
  ids <- unique(t$id); if (length(ids) > MAX_RESP) ids <- sample(ids, MAX_RESP)
  keep <- t$id %in% ids; t <- t[keep]; D <- D[keep, , drop = FALSE]
  y <- t$y; id <- t$id
  # (1)-(3) on the real data
  sc  <- attr_scores(y, D, attr_of)
  fit <- fit_mixed(y, id, sc$S)
  signal <- sqrt(mean((sc$eta - sc$b0)^2))
  # (4) noise-only benchmark, parallel over simulations
  eta <- sc$eta
  null <- future_map_dfr(seq_len(N_SIM), function(k) {
    ys <- rbinom(length(eta), 1, plogis(eta))
    r <- tryCatch({ s2 <- attr_scores(ys, D, attr_of); fm <- fit_mixed(ys, id, s2$S)
                    data.table(sim = k, het = fm$het, int_sd = fm$int_sd, ok = fm$ok) },
                  error = function(e) data.table(sim = k, het = NA_real_, int_sd = NA_real_, ok = FALSE))
    r
  }, .options = furrr_options(seed = SEED + 1))
  # (5) within-respondent hold-out: fold = task position mod min(5, n tasks)
  t[, pos := frank(task, ties.method = "dense"), by = id]
  nf <- min(5, t[, max(pos)])
  t[, fold := (pos - 1) %% nf]
  p0 <- p1 <- rep(NA_real_, nrow(t))
  for (k in 0:(nf - 1)) {
    tr <- t$fold != k
    sc_k <- attr_scores(y[tr], D[tr, , drop = FALSE], attr_of)        # training-fold beta
    p0[!tr] <- plogis(sc_k$b0 + drop(D[!tr, , drop = FALSE] %*% sc_k$b))
    S_all <- sapply(split(seq_along(attr_of), attr_of), function(jj) drop(D[, jj, drop = FALSE] %*% sc_k$b[jj]))
    S_all <- S_all[, colnames(sc_k$S), drop = FALSE]
    fm <- tryCatch(fit_mixed(y[tr], id[tr], S_all[tr, , drop = FALSE]), error = function(e) NULL)
    if (is.null(fm)) { p1[!tr] <- p0[!tr]; next }
    nd <- data.frame(id = factor(id[!tr], levels = levels(fm$m$frame$id)), S_all[!tr, , drop = FALSE])
    colnames(nd)[-1] <- paste0("a", seq_len(ncol(S_all)))
    p1[!tr] <- predict(fm$m, newdata = nd, type = "response", allow.new.levels = TRUE)
  }
  res <- list(
    summary = data.table(table = tab, n_resp = length(ids), n_tasks = nrow(t), n_attr = ncol(sc$S),
                         tasks_per_resp = nrow(t) / length(ids),
                         het = fit$het, int_sd = fit$int_sd, signal = signal, converged = fit$ok,
                         null_het_mean = mean(null$het, na.rm = TRUE), null_het_q95 = quantile(null$het, 0.95, na.rm = TRUE, names = FALSE),
                         null_int_sd_mean = mean(null$int_sd, na.rm = TRUE),
                         p_null = mean(null$het >= fit$het, na.rm = TRUE), n_sim_ok = sum(null$ok, na.rm = TRUE),
                         het_corrected = sqrt(pmax(0, fit$het^2 - mean(null$het^2, na.rm = TRUE))),
                         imv_mixed_vs_fixed = imv(y, p0, p1), imv_fixed_vs_null = imv(y, rep(mean(y), length(y)), p0),
                         minutes = as.numeric(difftime(Sys.time(), t0, units = "mins")), note = ""),
    slopes = data.table(table = tab, term = names(fit$sig2), sd = sqrt(fit$sig2)),
    null = cbind(table = tab, null),
    # kept so later summaries need no refit
    fixef = list(b0 = sc$b0, b = sc$b, attr_of = attr_of),
    vc = fit$sig2, diag = fit$diag, attrs = colnames(sc$S),
    blups = { r <- ranef(fit$m)$cond$id; data.table(id = rownames(r), r) },
    holdout = data.table(id = t$id, task = t$task, fold = t$fold, y = y, p0 = p0, p1 = p1),
    env = list(r = R.version.string, glmmTMB = as.character(packageVersion("glmmTMB")),
               host = Sys.info()[["nodename"]], date = as.character(Sys.Date())))
  saveRDS(res, f_out); res
}

plan(multisession, workers = WORKERS)
fits <- lapply(tabs, function(tab) {
  if (REFIT && !file.exists(file.path(PT_DIR, paste0(tab, ".rds")))) message("  ", tab, "  ", format(Sys.time(), "%H:%M"))
  tryCatch(fit_one(tab), error = function(e) list(summary = data.table(table = tab, note = conditionMessage(e))))
})
plan(sequential)
if (FIT_ONLY) {
  bad <- vapply(fits, function(f) { n <- f$summary$note[1]; !is.null(n) && !is.na(n) && nzchar(n) }, logical(1))
  if (any(bad)) message("failed: ", paste(tabs[bad], vapply(fits[bad], function(f) f$summary$note[1], ""), collapse = "; "))
  quit(status = as.integer(any(bad)))
}
res <- rbindlist(lapply(fits, `[[`, "summary"), fill = TRUE)
res <- merge(res, elig, by = "table", sort = FALSE)
slopes <- rbindlist(lapply(fits, `[[`, "slopes")); null <- rbindlist(lapply(fits, `[[`, "null"))
# flags: runaway variances (as in chen_2025_bere_barley_scot, intercept SD 23-46
# logits), non-convergence, null refits that errored, thin data. A slope variance
# at zero is a legitimate estimate (no spread on that attribute), so it is
# counted (n_zero_slopes) but not flagged. Likewise the null refits usually sit
# at that boundary, so their pdHess check (n_sim_ok) fails routinely; only refits
# that returned no estimate count against the null.
slope_info <- slopes[term != "intercept", .(n_zero_slopes = sum(sd < 0.01), max_slope_sd = max(sd)), by = table]
null_info  <- null[, .(n_sim_na = sum(is.na(het))), by = table]
res <- merge(res, slope_info, by = "table", all.x = TRUE, sort = FALSE)
res <- merge(res, null_info, by = "table", all.x = TRUE, sort = FALSE)
res[, `:=`(flag_not_converged = !(converged %in% TRUE),
           flag_runaway       = int_sd > 10 | max_slope_sd > 10,
           flag_null_failed   = n_sim_na > 10,
           flag_thin          = tasks_per_resp < 3,
           flag_repeated_profiles = !is.na(same_pair_share) & same_pair_share > SAME_PAIR_MAX)]   # see sequence_stats()
fl <- grep("^flag_", names(res), value = TRUE)
res[, n_flags := n_flags_02 + rowSums(.SD, na.rm = TRUE), .SDcols = fl]
fwrite(res, file.path(OUT, "per_table.csv")); fwrite(slopes, file.path(OUT, "slope_sds.csv")); fwrite(null, file.path(OUT, "null_draws.csv"))
ok <- res[note == ""]
message(nrow(ok), " tables fitted; ", ok[n_flags == 0, .N], " with no flags")
print(ok[, lapply(.SD, function(x) sum(x, na.rm = TRUE)), .SDcols = fl])

# Corpus summary, all fitted tables and unflagged ones
summ <- function(dd, set) data.table(set = set, tables = nrow(dd),
  share_above_null_q95 = mean(dd$het > dd$null_het_q95, na.rm = TRUE),
  median_het = median(dd$het), median_het_corrected = median(dd$het_corrected),
  median_signal = median(dd$signal), median_ratio_corrected_to_signal = median(dd$het_corrected / dd$signal),
  median_imv_mixed_vs_fixed = median(dd$imv_mixed_vs_fixed), median_imv_fixed_vs_null = median(dd$imv_fixed_vs_null))
corpus <- rbind(summ(ok, "all"), summ(ok[n_flags == 0], "no flags"))
fwrite(corpus, file.path(OUT, "corpus_summary.csv")); print(corpus)
print(ok[, .(table, n_resp, tasks_per_resp, het, null_het_mean, null_het_q95, het_corrected, signal, int_sd, null_int_sd_mean, imv_mixed_vs_fixed, imv_fixed_vs_null, converged, minutes)])

# ---- LaTeX (per-table listing only when short enough to print)
tex(corpus[, .(Tables = set, N = tables, `Share above null 95th` = share_above_null_q95, `Median het.` = median_het,
               `Median corrected` = median_het_corrected, `Median signal` = median_signal,
               `Median IMV mixed vs fixed` = median_imv_mixed_vs_fixed)],
    "heterogeneity_summary",
    sprintf("Preference heterogeneity across conjoint tables, on all fitted tables and on tables with no data-quality or estimation flags. Heterogeneity is the across-respondent SD of the utility difference implied by the random-slope variances (logit), compared with %d noise-only refits per table; corrected subtracts the null mean square. IMV is the held-out gain from respondent-specific slopes.", N_SIM))
if (nrow(ok) <= 40)
tex(ok[order(-het_corrected), .(Table = table, Respondents = n_resp, `Tasks/resp.` = round(tasks_per_resp, 1),
                                `Signal SD` = signal, `Heterogeneity SD` = het, `Null mean` = null_het_mean,
                                `Null 95th` = null_het_q95, `Corrected` = het_corrected,
                                `IMV mixed vs fixed` = imv_mixed_vs_fixed)],
    "heterogeneity_per_table",
    sprintf("Preference heterogeneity in %d conjoint tables. Signal SD is the root-mean-square of the fixed-effects utility difference over observed pairs (logit). Heterogeneity SD is the across-respondent SD of that utility difference implied by the random-slope variances, averaged over pairs. Null columns summarize %d refits on choices simulated from the fixed-effects model with no heterogeneity; Corrected subtracts the null mean square. IMV is the gain from respondent-specific slopes over the pooled model on held-out tasks within respondent.", nrow(ok), N_SIM))

# ---- figures (labels are LaTeX: see save_fig in R/common.R)
# h-hat is the estimate; h-hat^(0) the same statistic from the noise-only refits.
theme_set(theme_paper())

if (nrow(ok) <= 40) {
fo <- ok[order(het)]; fo[, table := factor(table, levels = table)]
nd <- null[table %in% fo$table]; nd[, table := factor(table, levels = levels(fo$table))]
p <- ggplot() +
  geom_jitter(data = nd, aes(x = het, y = table), height = 0.15, size = 0.6, alpha = 0.5, colour = CONTEXT) +
  geom_point(data = fo, aes(x = het, y = table), colour = INK, size = 2.5) +
  geom_point(data = fo, aes(x = signal, y = table), colour = ACCENT, shape = 4, size = 2) +
  scale_y_discrete(labels = tex_escape) +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 7)) +
  labs(x = "$\\hat h$ (logit)", y = NULL,
       caption = "Dots: $\\hat h$; grey: $\\hat h^{(0)}$ from noise-only refits; crosses: signal SD")
save_fig(p, "heterogeneity_vs_null", w = 6, h = 0.25 * nrow(ok) + 1.2)
}
# Paper figure: tables ranked by h-hat, each with the mean-to-95th-percentile
# range of its noise-only refits. Runaway fits (a variance SD > 10 logits) are
# left out: their estimates are not meaningful and would set the axis alone.
# Square-root axis so the boundary fits at h-hat ~ 0 stay visible.
# (File name kept from the earlier scatter version, which main.tex includes.)
sc <- ok[!(flag_runaway %in% TRUE) & !is.na(null_het_mean)][order(het)][, rk := .I]
sc[, ex := factor(fifelse(het > null_het_q95, "above", "within"), c("above", "within"))]
sc[, fl := factor(fifelse(n_flags > 0, "flagged", "no flags"), c("no flags", "flagged"))]
p <- ggplot(sc, aes(rk)) +
  geom_linerange(aes(ymin = null_het_mean, ymax = null_het_q95), colour = CONTEXT, linewidth = 0.45) +
  geom_point(aes(y = het, colour = ex, shape = fl), size = 0.9, stroke = 0.35) +
  scale_colour_manual(values = c(above = INK, within = ACCENT),
                      labels = c(above = "$\\hat h > q_{.95}(\\hat h^{(0)})$", within = "$\\hat h \\le q_{.95}(\\hat h^{(0)})$")) +
  scale_shape_manual(values = c(`no flags` = 16, flagged = 1)) +
  scale_y_sqrt(breaks = c(0, 0.5, 1, 2, 4, 6), labels = label_number(drop0trailing = TRUE), expand = expansion(c(0.02, 0.03))) +
  scale_x_continuous(expand = expansion(c(0.01, 0.01))) +
  annotate("text", x = 0.08 * nrow(sc), y = 2.2, hjust = 0, size = 2.5, colour = REF_LINE,
           label = "grey: mean to $q_{.95}$ of $\\hat h^{(0)}$") +
  labs(x = "Tables, ranked by $\\hat h$", y = "$\\hat h$ (square-root scale)") +
  theme(legend.box = "horizontal")
save_fig(p, "heterogeneity_scatter", w = 5, h = 3.2)

write_provenance(OUT, n_sim = N_SIM, max_resp = MAX_RESP, seed = SEED, tables = tabs)
message("done: ", OUT)
