# Left-profile bias: how often is profile 1 (left/first) chosen once attribute
# content is accounted for? Per-table logit intercepts, pooled by meta-analysis.
#
# Run from the project root, after 01 and 00:  Rscript 02_left_bias.R
#   N_TABLES  all (default) = every eligible table; an integer samples that many
#             with a fixed seed (always including hainmueller_2014_immigrant).
#   TABLES    comma-separated table names, overriding N_TABLES.
#   REFIT     1 (default) fits tables with no cached fit; 0 only rebuilds the
#             outputs from fits already cached.
# Each table's fit is cached in results/left_bias/per_table/<table>.rds with the
# full coefficient vector and respondent-clustered covariance, so new summaries
# need no refitting. Delete a file (or the folder) to refit.

source("R/common.R")
suppressPackageStartupMessages({ library(ggplot2); library(scales); library(metafor); library(sandwich) })
pdf(NULL)

N_TABLES <- Sys.getenv("N_TABLES", "all")
REFIT    <- Sys.getenv("REFIT", "1") == "1"
SEED     <- 20261014
MIN_TASKS <- 100
OUT      <- file.path(RES_DIR, "left_bias"); dir.create(OUT, showWarnings = FALSE)
PT_DIR   <- file.path(OUT, "per_table"); dir.create(PT_DIR, showWarnings = FALSE)

# ---- eligibility (see funnel_stage in R/common.R)
tl   <- fread(file.path(RES_DIR, "descriptives", "table_level.csv"))
elig <- elig_left_bias(tl)
inv  <- fread(file.path(RES_DIR, "inventory", "inventory.csv"))
message("eligible: ", nrow(elig), " of ", nrow(tl))
pool <- elig$table
set.seed(SEED)
tabs <- if (nzchar(Sys.getenv("TABLES"))) strsplit(Sys.getenv("TABLES"), ",")[[1]] else
  if (N_TABLES == "all") pool else
  unique(c("hainmueller_2014_immigrant", sample(setdiff(pool, "hainmueller_2014_immigrant"), as.integer(N_TABLES) - 1)))
tabs <- intersect(tabs, pool)

# ---- per-table fit, cached
fit_one <- function(tab) {
  f_out <- file.path(PT_DIR, paste0(tab, ".rds"))
  if (file.exists(f_out)) return(readRDS(f_out))
  if (!REFIT) return(NULL)
  d  <- read_conj(tab)
  tf <- tasks_frame(d); t <- tf$t; D <- tf$D
  if (nrow(t) < MIN_TASKS) {
    res <- list(summary = data.table(table = tab, n_tasks = nrow(t), note = "too few tasks"))
    saveRDS(res, f_out); return(res)
  }
  raw <- mean(t$y)
  m_raw  <- glm(y ~ 1, family = binomial, data = t)
  raw_se <- sqrt(drop(vcovCL(m_raw, cluster = t$id)))
  y  <- t$y
  m  <- glm(y ~ D, family = binomial)
  V  <- vcovCL(m, cluster = t$id)
  b0 <- unname(coef(m)[1]); se0 <- sqrt(V[1, 1])
  res <- list(
    summary = data.table(table = tab, n_resp = uniqueN(t$id), n_tasks = nrow(t),
                         n_attr = tf$n_attr, n_dummies = ncol(D),
                         raw_share = raw,
                         logit_raw = qlogis(raw), logit_raw_se = raw_se,
                         logit_adj = b0, logit_adj_se = se0,
                         p_adj = plogis(b0), p_adj_lo = plogis(b0 - 1.96 * se0), p_adj_hi = plogis(b0 + 1.96 * se0),
                         n_aliased = sum(is.na(coef(m))), converged = m$converged, note = ""),
    coef = coef(m), vcov = V,                        # full fixed effects, respondent-clustered
    deviance = c(model = m$deviance, null = m$null.deviance))
  saveRDS(res, f_out); res
}
fits <- lapply(tabs, function(tab) {
  if (REFIT && !file.exists(file.path(PT_DIR, paste0(tab, ".rds")))) message("  ", tab)
  tryCatch(fit_one(tab), error = function(e) list(summary = data.table(table = tab, note = conditionMessage(e))))
})
res <- rbindlist(lapply(fits, `[[`, "summary"), fill = TRUE)
if (!nrow(res)) stop("no fits cached; run with REFIT=1")
# No usable estimate when the pooled model itself diverges (meijer_2006_dutch_rail: one
# effect per fare, about 300 effects for 235 people). 03 and 04 build their scores from the
# same pooled model and skip any table with a note, so they drop it too.
res[note == "" & converged %in% FALSE, note := "pooled model did not converge"]

# ---- flags (from the data inventory and the fit); a table is "clean" with none
res <- merge(res, inv[, .(table, tasks_per_resp_median, choice_outcome, optout_in_forced, n_multichosen_tasks, n_dup_rows, usable_share,
                          first_profile_share)], by = "table", all.x = TRUE, sort = FALSE)
res[, `:=`(flag_named_choice     = choice_outcome != "choice",   # judgement question stands in for choice
           flag_optout_in_forced = optout_in_forced %in% TRUE,
           flag_multichosen      = n_multichosen_tasks > 0,
           flag_dup_rows         = n_dup_rows > 0,
           flag_usable_lt90      = usable_share < 0.9,
           flag_first_extreme    = raw_share < 0.3 | raw_share > 0.7,
           flag_not_converged    = !(converged %in% TRUE))]
fl <- grep("^flag_", names(res), value = TRUE)
res[, n_flags := rowSums(.SD, na.rm = TRUE), .SDcols = fl]
res <- merge(res, tl[, .(table, presentation, attr_order, n_tasks_design = n_tasks, country,
                         display_language, domain, year, doi_paper, analysis_set)], by = "table", sort = FALSE)
fwrite(res, file.path(OUT, "per_table.csv"))
ok <- res[note == ""]
message(nrow(ok), " tables fitted; ", ok[n_flags == 0, .N], " with no flags")
print(ok[, lapply(.SD, function(x) sum(x, na.rm = TRUE)), .SDcols = fl])

# ---- pooling: random-effects meta-analysis on the adjusted logit intercept,
#      on all fitted tables and on unflagged ones
# Deposit and table random effects, SEs clustered by deposit (pool_dep in R/common.R).
# The table-only model is kept as a reference row.
pool_rma <- function(dd, set) {
  p  <- pool_dep(dd$logit_adj, dd$logit_adj_se, dd$table)
  ma <- rma(yi = logit_adj, sei = logit_adj_se, data = dd, method = "REML")
  data.table(set = set,
             quantity = c("Pooled bias (logit)", "Pooled P(choose profile 1)", "95% prediction interval, P(choose profile 1)",
                          "tau, deposits (logit)", "tau, tables within deposit (logit)", "Tables", "Deposits",
                          "Pooled P(choose profile 1), tables as independent"),
             estimate = c(p$estimate, plogis(p$estimate), NA, p$tau_dep, p$tau_tab, p$k, p$n_dep, plogis(coef(ma))),
             ci_lo = c(p$ci_lo, plogis(p$ci_lo), plogis(p$pi_lo), NA, NA, NA, NA, plogis(ma$ci.lb)),
             ci_hi = c(p$ci_hi, plogis(p$ci_hi), plogis(p$pi_hi), NA, NA, NA, NA, plogis(ma$ci.ub)))
}
pooled <- rbind(pool_rma(ok, "all"), pool_rma(ok[n_flags == 0], "no flags"))
fwrite(pooled, file.path(OUT, "pooled.csv")); print(pooled)
p_all <- pooled[set == "all" & quantity == "Pooled P(choose profile 1)", estimate]

# Bivariate meta-regressions (one moderator at a time), all fitted tables.
ok[, presentation := factor(presentation, levels = c("grid", "text", "image", "unknown"))]
ok[, attr_order := factor(attr_order, levels = c("fixed", "respondent", "task", "unknown"))]
# Tasks per respondent from the rows (median), not conj_metadata's n_tasks: until
# irw_meta changes it, n_tasks is max(task), which overstates some tables badly
# (carlesi_2023_deep_sea: 7,200 vs 9). n_tasks_design is kept in per_table.csv.
ok[, log_tasks_per_resp := log(tasks_per_resp_median)]
mods <- c("n_attr", "log_tasks_per_resp", "presentation", "attr_order")
mr <- rbindlist(lapply(mods, function(v) {
  if (is.factor(ok[[v]]) && nlevels(droplevels(ok[[v]])) < 2) return(NULL)
  f <- rma(yi = logit_adj, sei = logit_adj_se, mods = as.formula(paste("~", v)), data = ok, method = "REML")
  data.table(moderator = v, term = rownames(f$beta)[-1], estimate = f$beta[-1], se = f$se[-1],
             p = f$pval[-1], QM_p = f$QMp, k = f$k)
}))
fwrite(mr, file.path(OUT, "meta_regressions.csv")); print(mr)

# ---- LaTeX tables (per-table listing only when short enough to print)
if (nrow(ok) <= 40) {
  pt <- ok[order(-p_adj), .(Table = table, Respondents = n_resp, Tasks = n_tasks,
                            Attributes = n_attr, `Raw share` = raw_share, `Adjusted P(left)` = p_adj,
                            `95\\% CI` = sprintf("[%.3f, %.3f]", p_adj_lo, p_adj_hi))]
  tex(pt, "left_bias_per_table", sprintf("Left-profile bias in %d conjoint tables. The raw share is the fraction of tasks in which profile 1 was chosen; the adjusted estimate is the intercept of a logit of choosing profile 1 on the attribute-level differences between the two profiles, as a probability, with respondent-clustered 95\\%% CIs.", nrow(ok)))
}
tex(pooled[, .(Tables = set, Quantity = quantity, Estimate = estimate, `CI low` = ci_lo, `CI high` = ci_hi)],
    "left_bias_pooled", "Meta-analysis of the adjusted left-profile bias (logit scale unless stated), with random effects for deposit and for table within deposit and standard errors clustered by deposit, on all fitted tables and on tables with no data-quality flags. The prediction interval is for a new table from a new deposit.")
tex(mr[, .(Moderator = moderator, Term = term, Estimate = estimate, SE = se, p = p)],
    "left_bias_metareg", "Bivariate meta-regressions of the adjusted left-profile bias (logit) on design features, one moderator per model.")

# ---- figures (labels are LaTeX: see save_fig in R/common.R)
theme_set(theme_paper())
ALPHA_P <- "$\\mathrm{logit}^{-1}(\\hat\\alpha)$"   # adjusted P(choose profile 1), Eqn (model) in the paper
if (nrow(ok) <= 40) {
  fo <- ok[order(p_adj)]; fo[, table := factor(table, levels = table)]
  p <- ggplot(fo, aes(x = p_adj, y = table)) +
    geom_vline(xintercept = 0.5, colour = REF_LINE, linewidth = 0.35) +
    geom_vline(xintercept = p_all, linetype = "22", colour = INK) +
    geom_errorbar(aes(xmin = p_adj_lo, xmax = p_adj_hi), width = 0, orientation = "y", colour = INK, linewidth = 0.4) +
    geom_point(aes(size = n_tasks), colour = INK) +
    scale_size_area(max_size = 3.5, guide = "none") +
    scale_y_discrete(labels = tex_escape) +
    theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 7)) +
    labs(x = ALPHA_P, y = NULL)
  save_fig(p, "left_bias_forest", w = 6, h = 0.22 * nrow(ok) + 1)
}

# Paper figure: distribution of the per-table estimates.
p <- ggplot(ok, aes(x = p_adj)) +
  geom_histogram(binwidth = 0.01, fill = INK, colour = "white", linewidth = 0.25, boundary = 0.5) +
  geom_vline(xintercept = 0.5, colour = REF_LINE, linewidth = 0.35, linetype = "22") +
  geom_rug(sides = "b", colour = ACCENT, alpha = 0.6, linewidth = 0.3, length = unit(0.03, "npc")) +  # makes the lone tail tables visible
  scale_y_continuous(expand = expansion(c(0.04, 0.05))) +
  theme(panel.grid.major.x = element_blank()) +
  labs(x = ALPHA_P, y = "Tables")
save_fig(p, "left_bias_hist", w = 5, h = 2.4)

# Alternative (not in the paper): tables ranked by estimate, with 95% CIs,
# coloured by whether the CI excludes 0.5. Truncated at 0.35 and 0.85.
rk <- ok[order(p_adj)][, rk := .I]
rk[, side := factor(fifelse(p_adj_lo > 0.5, "CI above 0.5", fifelse(p_adj_hi < 0.5, "CI below 0.5", "CI includes 0.5")),
                    c("CI above 0.5", "CI includes 0.5", "CI below 0.5"))]
p <- ggplot(rk, aes(rk, p_adj, colour = side)) +
  geom_hline(yintercept = 0.5, colour = REF_LINE, linewidth = 0.35) +
  geom_linerange(aes(ymin = p_adj_lo, ymax = p_adj_hi), linewidth = 0.25, alpha = 0.6) +
  geom_point(size = 0.45) +
  scale_colour_manual(values = c(`CI above 0.5` = INK, `CI includes 0.5` = MUTED, `CI below 0.5` = ACCENT)) +
  guides(colour = guide_legend(override.aes = list(size = 1.5, linewidth = 0.6))) +
  coord_cartesian(ylim = c(0.35, 0.85)) + scale_x_continuous(expand = expansion(c(0.01, 0.01))) +
  labs(x = paste("Tables, ranked by", ALPHA_P), y = ALPHA_P)
save_fig(p, "left_bias_ranked", w = 5, h = 3.2)

p <- ggplot(ok, aes(x = raw_share, y = p_adj)) +
  geom_abline(colour = REF_LINE, linewidth = 0.35, linetype = "22") +
  geom_point(colour = INK, size = if (nrow(ok) > 100) 1 else 2, alpha = 0.7) +
  labs(x = "Raw share choosing profile 1", y = ALPHA_P)
save_fig(p, "left_bias_raw_vs_adj", w = 4, h = 4)

write_provenance(OUT, n_tables_requested = N_TABLES, seed = SEED, min_tasks = MIN_TASKS, tables = tabs)
message("done: ", OUT)
