# Task-order effects: does attribute sensitivity decay, and does left bias
# drift, as a respondent moves through the sequence of tasks?
#
# Per table: (1) pooled logit of y (chose profile 1) on attribute differences D
# gives a utility index s = D %*% beta; (2) a per-position model
#   logit P(y=1) = delta_t + lambda_t * s
# gives sensitivity lambda_t and left bias delta_t at each task position t;
# (3) a linear-trend model  logit P(y=1) = d0 + d1*(t-1) + (l0 + l1*(t-1)) * s
# gives one drift (d1, logit per task) and one decay (l1/l0, proportional change
# in sensitivity per task) per table. Respondent-clustered SEs throughout.
#
# Run from the project root:  Rscript 03_task_order.R
# Uses the tables 02_left_bias.R fitted (results/left_bias/per_table.csv) that
# have recorded task order and >= 3 tasks. REFIT=0 rebuilds outputs from the
# per-table fits cached in results/task_order/per_table/<table>.rds (full
# coefficients and clustered covariance of both models, all task positions);
# delete a file to refit that table.

source("R/common.R")
suppressPackageStartupMessages({ library(ggplot2); library(scales); library(metafor); library(sandwich) })
pdf(NULL)

OUT    <- file.path(RES_DIR, "task_order"); dir.create(OUT, showWarnings = FALSE)
PT_DIR <- file.path(OUT, "per_table"); dir.create(PT_DIR, showWarnings = FALSE)
REFIT  <- Sys.getenv("REFIT", "1") == "1"
MIN_TASKS_FIT    <- 20    # positions with fewer tasks are not estimated at all
MIN_TASKS_AT_POS <- 200   # plotting only: positions with fewer tasks are left off the curves
MAX_POS_PLOT     <- 10    # plotting only

tl   <- fread(file.path(RES_DIR, "descriptives", "table_level.csv"))
prev <- fread(file.path(RES_DIR, "left_bias", "per_table.csv"))[is.na(note) | note == ""]
elig <- merge(prev[, .(table, n_flags_02 = n_flags)],
              tl[, .(table, n_tasks_design = n_tasks, task_source, n_attr_design = n_attributes,
                     presentation, attr_order, analysis_set, doi_paper)], by = "table")
elig <- elig[analysis_set == "02/03/04"]                  # recorded task order, >= 3 tasks
# tasks per respondent measured from the rows (see 02 for why not conj_metadata n_tasks)
elig <- merge(elig, fread(file.path(RES_DIR, "inventory", "inventory.csv"))[, .(table, tasks_per_resp_median)], by = "table")
message(nrow(elig), " of ", nrow(prev), " left-bias tables have recorded task order and >= 3 tasks")

fit_one <- function(tab) {
  f_out <- file.path(PT_DIR, paste0(tab, ".rds"))
  if (file.exists(f_out)) return(readRDS(f_out))
  if (!REFIT) return(NULL)
  d  <- read_conj(tab)
  tf <- tasks_frame(d); t <- tf$t; D <- tf$D
  t[, pos := frank(task, ties.method = "dense"), by = id]      # position in the sequence shown
  y <- t$y
  b <- coef(glm(y ~ D, family = binomial))[-1]
  keep <- !is.na(b)
  t[, s := drop(D[, keep, drop = FALSE] %*% b[keep])]
  t[, tc := pos - 1]
  # (3) linear-trend model
  m  <- glm(y ~ tc + s + s:tc, family = binomial, data = t)
  V  <- vcovCL(m, cluster = t$id); cf <- coef(m)
  inm <- grep(":", names(cf), value = TRUE)                     # glm names it "tc:s"
  l0 <- cf["s"]; l1 <- cf[inm]
  g  <- c(0, 0, -l1 / l0^2, 1 / l0)                            # delta method for l1/l0
  decay_se <- sqrt(drop(t(g) %*% V %*% g))
  # (2) per-position model, positions with enough tasks
  np <- t[, .N, by = pos][N >= MIN_TASKS_FIT, pos]
  tp <- t[pos %in% np]; tp[, fp := factor(pos)]
  mp <- glm(y ~ 0 + fp + fp:s, family = binomial, data = tp)
  Vp <- vcovCL(mp, cluster = tp$id); cp <- coef(mp)
  nm <- names(cp)
  byp <- data.table(table = tab, pos = sort(np),
                    delta = cp[grep("^fp[0-9]+$", nm)], delta_se = sqrt(diag(Vp))[grep("^fp[0-9]+$", nm)],
                    lambda = cp[grep(":s$", nm)], lambda_se = sqrt(diag(Vp))[grep(":s$", nm)],
                    n = tp[, .N, by = pos][order(pos), N])
  byp[, lambda_rel := lambda / lambda[pos == 1]]
  res <- list(summary = data.table(table = tab, n_resp = uniqueN(t$id), n_tasks = nrow(t),
                            max_pos = max(t$pos), n_pos_used = length(np),
                            lambda1 = l0, lambda1_se = sqrt(V["s", "s"]),
                            decay = l1 / l0, decay_se = decay_se,
                            drift = cf["tc"], drift_se = sqrt(V["tc", "tc"]),
                            delta1 = cf["(Intercept)"], note = ""),
       by_pos = byp,
       coef_trend = cf, vcov_trend = V, coef_pos = cp, vcov_pos = Vp,
       beta_index = b, n_by_pos = t[, .N, by = pos][order(pos)])
  saveRDS(res, f_out); res
}

fits <- lapply(elig$table, function(tab) {
  if (REFIT && !file.exists(file.path(PT_DIR, paste0(tab, ".rds")))) message("  ", tab)
  tryCatch(fit_one(tab), error = function(e) list(summary = data.table(table = tab, note = conditionMessage(e)), by_pos = NULL))
})
res <- rbindlist(lapply(fits, `[[`, "summary"), fill = TRUE)
res <- merge(res, elig, by = "table", sort = FALSE)
byp <- rbindlist(lapply(fits, `[[`, "by_pos"))
# flags: a weak or wrong-signed task-1 slope makes the decay ratio unstable
# Fixed sequences: when everyone sees the same choice set at a given position, the
# utility index does not vary within that position, its per-position slope is not
# estimable (NA), and task position is confounded with task content.
fixed_seq <- byp[, .(flag_fixed_sequence = any(is.na(lambda))), by = table]
res <- merge(res, fixed_seq, by = "table", all.x = TRUE, sort = FALSE)
res[, `:=`(flag_weak_lambda1 = !(lambda1 / lambda1_se > 2),
           flag_few_positions = n_pos_used < 3)]
res[, n_flags := n_flags_02 + rowSums(.SD, na.rm = TRUE), .SDcols = c("flag_weak_lambda1", "flag_few_positions", "flag_fixed_sequence")]
fwrite(res, file.path(OUT, "per_table.csv")); fwrite(byp, file.path(OUT, "by_position.csv"))
ok <- res[note == ""]
# Analysis set: tables with no flags (02's data-quality and estimation flags, a weak
# task-1 slope, fewer than 3 positions, or a fixed sequence). The all-tables pooled
# estimate is kept in pooled.csv for reference only.
clean <- ok[n_flags == 0]
message(nrow(ok), " tables fitted; ", nrow(clean), " with no flags (analysis set)")
print(ok[, .(weak_lambda1 = sum(flag_weak_lambda1, na.rm = TRUE), few_positions = sum(flag_few_positions, na.rm = TRUE),
             fixed_sequence = sum(flag_fixed_sequence, na.rm = TRUE))])

# ---- pooling, on all fitted tables and on unflagged ones
pool_one <- function(dd, set) {
  ma_decay <- rma(yi = decay, sei = decay_se, data = dd, method = "REML", control = list(stepadj = 0.5, maxiter = 1000))
  ma_drift <- rma(yi = drift, sei = drift_se, data = dd, method = "REML", control = list(stepadj = 0.5, maxiter = 1000))
  rbindlist(list(
    data.table(set = set, quantity = "Sensitivity change per task (proportion)", estimate = coef(ma_decay),
               ci_lo = ma_decay$ci.lb, ci_hi = ma_decay$ci.ub, tau = sqrt(ma_decay$tau2), I2 = ma_decay$I2, k = ma_decay$k),
    data.table(set = set, quantity = "Left-bias drift per task (logit)", estimate = coef(ma_drift),
               ci_lo = ma_drift$ci.lb, ci_hi = ma_drift$ci.ub, tau = sqrt(ma_drift$tau2), I2 = ma_drift$I2, k = ma_drift$k)))
}
pooled <- rbind(pool_one(clean, "no flags"), pool_one(ok, "all"))
decay_clean <- pooled[set == "no flags" & grepl("^Sensitivity", quantity), estimate]
fwrite(pooled, file.path(OUT, "pooled.csv")); print(pooled)

clean[, log_tasks_per_resp := log(tasks_per_resp_median)]
mr <- rbindlist(lapply(c("log_tasks_per_resp", "n_attr_design"), function(v) rbindlist(lapply(
  c("decay", "drift"), function(o) {
    f <- rma(yi = clean[[o]], sei = clean[[paste0(o, "_se")]], mods = clean[[v]], method = "REML", control = list(stepadj = 0.5, maxiter = 1000))
    data.table(outcome = o, moderator = v, estimate = f$beta[2], se = f$se[2], p = f$pval[2], k = f$k)
  }))))
fwrite(mr, file.path(OUT, "meta_regressions.csv")); print(mr)

# ---- LaTeX (per-table listing only when short enough to print)
if (nrow(clean) <= 40)
tex(clean[order(decay), .(Table = table, Respondents = n_resp, `Tasks/resp.` = tasks_per_resp_median,
                       `Sensitivity change/task` = decay, SE = decay_se,
                       `Left-bias drift/task` = drift, `SE ` = drift_se)],
    "task_order_per_table", sprintf("Task-order effects in %d conjoint tables. Sensitivity change is the proportional change per task in the slope on the attribute utility index; drift is the change per task in the left-profile intercept (logit). Respondent-clustered SEs.", nrow(clean)))
tex(pooled[, .(Tables = set, Quantity = quantity, Estimate = estimate, `CI low` = ci_lo, `CI high` = ci_hi, tau = tau, `I$^2$` = I2, Tables = k)],
    "task_order_pooled", "Random-effects meta-analysis of task-order effects. The analysis set is tables with no flags; all fitted tables are shown for reference.")
tex(mr[, .(Outcome = outcome, Moderator = moderator, Estimate = estimate, SE = se, p = p)],
    "task_order_metareg", "Bivariate meta-regressions of task-order effects on design features, in tables with no flags.")

# ---- figures
theme_set(theme_paper())
line_alpha <- if (nrow(clean) > 100) 0.08 else 0.3

# Curves for the analysis set. Its flags already exclude fixed sequences (per-position
# slope not estimable) and weak task-1 slopes (the denominator of lambda_rel).
plot_tabs <- clean$table
bp <- byp[table %in% plot_tabs & pos <= MAX_POS_PLOT & n >= MIN_TASKS_AT_POS]
pooled_curve <- bp[, .(lambda_rel = median(lambda_rel), n_tables = .N), by = pos][n_tables >= 5]
p <- ggplot(bp, aes(pos, lambda_rel, group = table)) +
  geom_hline(yintercept = 1, colour = "grey60") +
  geom_line(colour = INK, alpha = line_alpha, linewidth = 0.4) +
  geom_line(data = pooled_curve, aes(group = NULL), colour = INK, linewidth = 1.2) +
  scale_x_continuous(breaks = 1:MAX_POS_PLOT) +
  coord_cartesian(ylim = c(0.5, 1.5)) +
  theme(panel.grid.major.x = element_blank()) +
  labs(x = "Task position", y = "Attribute sensitivity relative to task 1")
save_fig(p, "task_order_sensitivity")

bp[, p_left := plogis(delta)]
pooled_d <- bp[, .(p_left = median(p_left), n_tables = .N), by = pos][n_tables >= 5]
p <- ggplot(bp, aes(pos, p_left, group = table)) +
  geom_hline(yintercept = 0.5, colour = "grey60") +
  geom_line(colour = INK, alpha = line_alpha, linewidth = 0.4) +
  geom_line(data = pooled_d, aes(group = NULL), colour = INK, linewidth = 1.2) +
  scale_x_continuous(breaks = 1:MAX_POS_PLOT) +
  coord_cartesian(ylim = c(0.4, 0.65)) +
  theme(panel.grid.major.x = element_blank()) +
  labs(x = "Task position", y = "Adjusted P(choose profile 1)")
save_fig(p, "task_order_left_bias")

if (nrow(clean) <= 40) {
fo <- clean[order(decay)]; fo[, table := factor(table, levels = table)]
p <- ggplot(fo, aes(x = decay, y = table)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_vline(xintercept = decay_clean, linetype = 2, colour = INK) +
  geom_errorbar(aes(xmin = decay - 1.96 * decay_se, xmax = decay + 1.96 * decay_se), width = 0,
                orientation = "y", colour = INK, linewidth = 0.4) +
  geom_point(aes(size = n_tasks), colour = INK) +
  scale_size_area(max_size = 3.5, guide = "none") +
  scale_x_continuous(labels = label_percent()) +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 7)) +
  labs(x = "Change in attribute sensitivity per task", y = NULL)
save_fig(p, "task_order_forest", w = 6, h = 0.22 * nrow(clean) + 1)
}

write_provenance(OUT, min_tasks_fit = MIN_TASKS_FIT, tables = elig$table)
message("done: ", OUT)
