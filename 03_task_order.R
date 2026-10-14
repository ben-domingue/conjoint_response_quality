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
# Uses the same tables as 02_left_bias.R (results/left_bias/per_table.csv).

source("R/common.R")
suppressPackageStartupMessages({ library(ggplot2); library(scales); library(metafor); library(sandwich) })
pdf(NULL)

OUT <- file.path(RES_DIR, "task_order"); dir.create(OUT, showWarnings = FALSE)
TEX <- file.path(RES_DIR, "tables")
MIN_TASKS_AT_POS <- 200   # positions with fewer tasks are dropped from the per-position curves
MAX_POS_PLOT     <- 10

tl   <- fread(file.path(RES_DIR, "descriptives", "table_level.csv"))
prev <- fread(file.path(RES_DIR, "left_bias", "per_table.csv"))[is.na(note) | note == ""]
elig <- merge(prev[, .(table)], tl[, .(table, n_tasks_design = n_tasks, task_source, n_attr_design = n_attributes,
                                      presentation, attr_order)], by = "table")
elig <- elig[task_source == "recorded" & n_tasks_design >= 3]
message(nrow(elig), " of ", nrow(prev), " left-bias tables have recorded task order and >= 3 tasks")

fit_one <- function(tab) {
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
  np <- t[, .N, by = pos][N >= MIN_TASKS_AT_POS, pos]
  tp <- t[pos %in% np]; tp[, fp := factor(pos)]
  mp <- glm(y ~ 0 + fp + fp:s, family = binomial, data = tp)
  Vp <- vcovCL(mp, cluster = tp$id); cp <- coef(mp)
  nm <- names(cp)
  byp <- data.table(table = tab, pos = sort(np),
                    delta = cp[grep("^fp[0-9]+$", nm)], delta_se = sqrt(diag(Vp))[grep("^fp[0-9]+$", nm)],
                    lambda = cp[grep(":s$", nm)], lambda_se = sqrt(diag(Vp))[grep(":s$", nm)],
                    n = tp[, .N, by = pos][order(pos), N])
  byp[, lambda_rel := lambda / lambda[pos == 1]]
  list(summary = data.table(table = tab, n_resp = uniqueN(t$id), n_tasks = nrow(t),
                            max_pos = max(t$pos), n_pos_used = length(np),
                            lambda1 = l0, lambda1_se = sqrt(V["s", "s"]),
                            decay = l1 / l0, decay_se = decay_se,
                            drift = cf["tc"], drift_se = sqrt(V["tc", "tc"]),
                            delta1 = cf["(Intercept)"], note = ""),
       by_pos = byp)
}

fits <- lapply(elig$table, function(tab) {
  message("  ", tab)
  tryCatch(fit_one(tab), error = function(e) list(summary = data.table(table = tab, note = conditionMessage(e)), by_pos = NULL))
})
res <- rbindlist(lapply(fits, `[[`, "summary"), fill = TRUE)
res <- merge(res, elig, by = "table", sort = FALSE)
byp <- rbindlist(lapply(fits, `[[`, "by_pos"))
fwrite(res, file.path(OUT, "per_table.csv")); fwrite(byp, file.path(OUT, "by_position.csv"))
ok <- res[note == ""]
message(nrow(ok), " tables fitted")

# ---- pooling
ma_decay <- rma(yi = decay, sei = decay_se, data = ok, method = "REML", control = list(stepadj = 0.5, maxiter = 1000))
ma_drift <- rma(yi = drift, sei = drift_se, data = ok, method = "REML", control = list(stepadj = 0.5, maxiter = 1000))
pooled <- rbindlist(list(
  data.table(quantity = "Sensitivity change per task (proportion)", estimate = coef(ma_decay),
             ci_lo = ma_decay$ci.lb, ci_hi = ma_decay$ci.ub, tau = sqrt(ma_decay$tau2), I2 = ma_decay$I2, k = ma_decay$k),
  data.table(quantity = "Left-bias drift per task (logit)", estimate = coef(ma_drift),
             ci_lo = ma_drift$ci.lb, ci_hi = ma_drift$ci.ub, tau = sqrt(ma_drift$tau2), I2 = ma_drift$I2, k = ma_drift$k)))
fwrite(pooled, file.path(OUT, "pooled.csv")); print(pooled)

ok[, log_n_tasks_design := log(n_tasks_design)]
mr <- rbindlist(lapply(c("log_n_tasks_design", "n_attr_design"), function(v) rbindlist(lapply(
  c("decay", "drift"), function(o) {
    f <- rma(yi = ok[[o]], sei = ok[[paste0(o, "_se")]], mods = ok[[v]], method = "REML", control = list(stepadj = 0.5, maxiter = 1000))
    data.table(outcome = o, moderator = v, estimate = f$beta[2], se = f$se[2], p = f$pval[2], k = f$k)
  }))))
fwrite(mr, file.path(OUT, "meta_regressions.csv")); print(mr)

# ---- LaTeX
options(knitr.kable.NA = "")
tex <- function(d, name, caption, label = name, digits = 3) {
  d <- copy(as.data.table(d))
  for (j in names(d)) if (is.numeric(d[[j]])) {
    whole <- all(d[[j]] == round(d[[j]]), na.rm = TRUE)
    d[[j]] <- ifelse(is.na(d[[j]]), "", formatC(d[[j]], format = "f", digits = if (whole) 0 else digits, big.mark = ","))
  }
  writeLines(knitr::kable(d, format = "latex", booktabs = TRUE, caption = caption, label = label,
                          linesep = "", escape = TRUE), file.path(TEX, paste0(name, ".tex")))
}
tex(ok[order(decay), .(Table = table, Respondents = n_resp, `Tasks/resp.` = n_tasks_design,
                       `Sensitivity change/task` = decay, SE = decay_se,
                       `Left-bias drift/task` = drift, `SE ` = drift_se)],
    "task_order_per_table", sprintf("Task-order effects in %d conjoint tables. Sensitivity change is the proportional change per task in the slope on the attribute utility index; drift is the change per task in the left-profile intercept (logit). Respondent-clustered SEs.", nrow(ok)))
tex(pooled[, .(Quantity = quantity, Estimate = estimate, `CI low` = ci_lo, `CI high` = ci_hi, tau = tau, `I$^2$` = I2, Tables = k)],
    "task_order_pooled", "Random-effects meta-analysis of task-order effects.")
tex(mr[, .(Outcome = outcome, Moderator = moderator, Estimate = estimate, SE = se, p = p)],
    "task_order_metareg", "Bivariate meta-regressions of task-order effects on design features.")

# ---- figures
INK <- "#3b4f6b"
theme_set(theme_minimal(base_size = 11) +
          theme(panel.grid.minor = element_blank(), axis.title = element_text(colour = "grey30")))
save_fig <- function(p, name, w = 5, h = 3.2)
  ggsave(file.path(FIG_DIR, paste0(name, ".pdf")), p, width = w, height = h, device = cairo_pdf)

bp <- byp[pos <= MAX_POS_PLOT]
pooled_curve <- bp[, .(lambda_rel = median(lambda_rel), n_tables = .N), by = pos][n_tables >= 5]
p <- ggplot(bp, aes(pos, lambda_rel, group = table)) +
  geom_hline(yintercept = 1, colour = "grey60") +
  geom_line(colour = INK, alpha = 0.3, linewidth = 0.4) +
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
  geom_line(colour = INK, alpha = 0.3, linewidth = 0.4) +
  geom_line(data = pooled_d, aes(group = NULL), colour = INK, linewidth = 1.2) +
  scale_x_continuous(breaks = 1:MAX_POS_PLOT) +
  coord_cartesian(ylim = c(0.4, 0.65)) +
  theme(panel.grid.major.x = element_blank()) +
  labs(x = "Task position", y = "Adjusted P(choose profile 1)")
save_fig(p, "task_order_left_bias")

fo <- ok[order(decay)]; fo[, table := factor(table, levels = table)]
p <- ggplot(fo, aes(x = decay, y = table)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_vline(xintercept = coef(ma_decay), linetype = 2, colour = INK) +
  geom_errorbar(aes(xmin = decay - 1.96 * decay_se, xmax = decay + 1.96 * decay_se), width = 0,
                orientation = "y", colour = INK, linewidth = 0.4) +
  geom_point(aes(size = n_tasks), colour = INK) +
  scale_size_area(max_size = 3.5, guide = "none") +
  scale_x_continuous(labels = label_percent()) +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 7)) +
  labs(x = "Change in attribute sensitivity per task", y = NULL)
save_fig(p, "task_order_forest", w = 6, h = 0.22 * nrow(ok) + 1)

writeLines(c(paste("meta_version:", META_VERSION), paste("run_date:", Sys.Date()),
             "tables:", ok$table), file.path(OUT, "provenance.txt"))
message("done: ", OUT)
