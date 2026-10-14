# Left-profile bias: how often is profile 1 (left/first) chosen once attribute
# content is accounted for? Per-table logit intercepts, pooled by meta-analysis.
#
# Run from the project root:  Rscript 02_left_bias.R
# N_TABLES (default 25) tables are sampled from the eligible *cached* set with a
# fixed seed; set N_TABLES=all for every eligible cached table.

source("R/common.R")
suppressPackageStartupMessages({ library(ggplot2); library(scales); library(metafor); library(sandwich) })
pdf(NULL)

N_TABLES <- Sys.getenv("N_TABLES", "25")
SEED     <- 20261014
OUT      <- file.path(RES_DIR, "left_bias"); dir.create(OUT, showWarnings = FALSE)
TEX      <- file.path(RES_DIR, "tables")
EXCLUDE  <- c("joo_2026_descriptive_rep")      # outcomes misaligned with profiles

# ---- eligibility: forced choice, two profiles, position recorded in the source
tl <- fread(file.path(RES_DIR, "descriptives", "table_level.csv"))
cached <- sub("^.*__", "", sub("\\.csv\\.gz$", "", list.files(ROWS_DIR)))
elig <- tl[has_choice == TRUE & n_profiles == 2 & profile_source == "recorded" & !table %in% EXCLUDE]
message("eligible: ", nrow(elig), " of ", nrow(tl), "; cached: ", sum(elig$table %in% cached))
pool <- elig[table %in% cached, table]
set.seed(SEED)
tabs <- if (N_TABLES == "all") pool else
  unique(c("hainmueller_2014_immigrant", sample(setdiff(pool, "hainmueller_2014_immigrant"), as.integer(N_TABLES) - 1)))

# ---- per-table estimates
fit_one <- function(tab) {
  d  <- read_conj(tab)
  tf <- tasks_frame(d); t <- tf$t; D <- tf$D
  n_optout <- d[!is.na(choice), .(s = sum(choice)), by = .(id, task)][s == 0, .N]
  if (nrow(t) < 100) return(data.table(table = tab, n_tasks = nrow(t), note = "too few tasks"))
  raw <- mean(t$y)
  raw_se <- sqrt(drop(vcovCL(glm(y ~ 1, family = binomial, data = t), cluster = t$id)))
  y  <- t$y
  m  <- glm(y ~ D, family = binomial)
  V  <- vcovCL(m, cluster = t$id)
  b0 <- unname(coef(m)[1]); se0 <- sqrt(V[1, 1])
  data.table(table = tab, n_resp = uniqueN(t$id), n_tasks = nrow(t), n_optout_tasks = n_optout,
             n_attr = tf$n_attr, n_dummies = ncol(D),
             raw_share = raw,
             logit_raw = qlogis(raw), logit_raw_se = raw_se,
             logit_adj = b0, logit_adj_se = se0,
             p_adj = plogis(b0), p_adj_lo = plogis(b0 - 1.96 * se0), p_adj_hi = plogis(b0 + 1.96 * se0),
             note = "")
}
res_file <- file.path(OUT, "per_table.csv")
res <- rbindlist(lapply(tabs, function(tab) {
  message("  ", tab)
  tryCatch(fit_one(tab), error = function(e) data.table(table = tab, note = conditionMessage(e)))
}), fill = TRUE)
res <- merge(res, tl[, .(table, presentation, attr_order, n_tasks_design = n_tasks, country,
                         display_language, domain, year)], by = "table", sort = FALSE)
fwrite(res, res_file)
ok <- res[note == ""]
message(nrow(ok), " tables fitted")

# ---- pooling: random-effects meta-analysis on the adjusted logit intercept
ma <- rma(yi = logit_adj, sei = logit_adj_se, data = ok, method = "REML")
pooled <- data.table(quantity = c("Pooled bias (logit)", "Pooled P(choose profile 1)", "tau (between-table SD, logit)",
                                  "I^2 (%)", "Tables"),
                     estimate = c(coef(ma), plogis(coef(ma)), sqrt(ma$tau2), ma$I2, ma$k),
                     ci_lo = c(ma$ci.lb, plogis(ma$ci.lb), NA, NA, NA),
                     ci_hi = c(ma$ci.ub, plogis(ma$ci.ub), NA, NA, NA))
fwrite(pooled, file.path(OUT, "pooled.csv")); print(pooled)

# Bivariate meta-regressions (one moderator at a time).
ok[, presentation := factor(presentation, levels = c("grid", "text", "image", "unknown"))]
ok[, attr_order := factor(attr_order, levels = c("fixed", "respondent", "task", "unknown"))]
ok[, log_n_tasks_design := log(n_tasks_design)]
mods <- c("n_attr", "log_n_tasks_design", "presentation", "attr_order")
mr <- rbindlist(lapply(mods, function(v) {
  if (is.factor(ok[[v]]) && nlevels(droplevels(ok[[v]])) < 2) return(NULL)
  f <- rma(yi = logit_adj, sei = logit_adj_se, mods = as.formula(paste("~", v)), data = ok, method = "REML")
  data.table(moderator = v, term = rownames(f$beta)[-1], estimate = f$beta[-1], se = f$se[-1],
             p = f$pval[-1], QM_p = f$QMp, k = f$k)
}))
fwrite(mr, file.path(OUT, "meta_regressions.csv")); print(mr)

# ---- LaTeX tables
options(knitr.kable.NA = "")
tex <- function(d, name, caption, label = name, digits = 2) {
  d <- copy(as.data.table(d))
  for (j in names(d)) if (is.numeric(d[[j]])) {
    whole <- all(d[[j]] == round(d[[j]]), na.rm = TRUE)
    d[[j]] <- ifelse(is.na(d[[j]]), "", formatC(d[[j]], format = "f", digits = if (whole) 0 else digits, big.mark = ","))
  }
  writeLines(knitr::kable(d, format = "latex", booktabs = TRUE, caption = caption, label = label,
                          linesep = "", escape = TRUE), file.path(TEX, paste0(name, ".tex")))
}
pt <- ok[order(-p_adj), .(Table = gsub("_", "\\\\_", table), Respondents = n_resp, Tasks = n_tasks,
                          Attributes = n_attr, `Raw share` = raw_share, `Adjusted P(left)` = p_adj,
                          `95\\% CI` = sprintf("[%.3f, %.3f]", p_adj_lo, p_adj_hi))]
pt[, Table := gsub("\\\\_", "_", Table)]   # kable escapes underscores itself
tex(pt, "left_bias_per_table", sprintf("Left-profile bias in %d conjoint tables. The raw share is the fraction of tasks in which profile 1 was chosen; the adjusted estimate is the intercept of a logit of choosing profile 1 on the attribute-level differences between the two profiles, as a probability, with respondent-clustered 95\\%% CIs.", nrow(ok)), digits = 3)
tex(pooled[, .(Quantity = quantity, Estimate = estimate, `CI low` = ci_lo, `CI high` = ci_hi)],
    "left_bias_pooled", "Random-effects meta-analysis of the adjusted left-profile bias (logit scale unless stated).", digits = 3)
tex(mr[, .(Moderator = moderator, Term = term, Estimate = estimate, SE = se, p = p)],
    "left_bias_metareg", "Bivariate meta-regressions of the adjusted left-profile bias (logit) on design features, one moderator per model.", digits = 3)

# ---- figures
INK <- "#3b4f6b"
theme_set(theme_minimal(base_size = 11) +
          theme(panel.grid.minor = element_blank(), axis.title = element_text(colour = "grey30")))
save_fig <- function(p, name, w = 5, h = 3.2)
  ggsave(file.path(FIG_DIR, paste0(name, ".pdf")), p, width = w, height = h, device = cairo_pdf)

fo <- ok[order(p_adj)]; fo[, table := factor(table, levels = table)]
p <- ggplot(fo, aes(x = p_adj, y = table)) +
  geom_vline(xintercept = 0.5, colour = "grey60") +
  geom_vline(xintercept = plogis(coef(ma)), linetype = 2, colour = INK) +
  geom_errorbar(aes(xmin = p_adj_lo, xmax = p_adj_hi), width = 0, orientation = "y", colour = INK, linewidth = 0.4) +
  geom_point(aes(size = n_tasks), colour = INK) +
  scale_size_area(max_size = 3.5, guide = "none") +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 7)) +
  labs(x = "Adjusted P(choose profile 1)", y = NULL)
save_fig(p, "left_bias_forest", w = 6, h = 0.22 * nrow(ok) + 1)

p <- ggplot(ok, aes(x = p_adj)) +
  geom_histogram(binwidth = 0.01, fill = INK, colour = "white", linewidth = 0.3, boundary = 0.5) +
  geom_vline(xintercept = 0.5, colour = "grey40") +
  theme(panel.grid.major.x = element_blank()) +
  labs(x = "Adjusted P(choose profile 1)", y = "Tables")
save_fig(p, "left_bias_hist")

p <- ggplot(ok, aes(x = raw_share, y = p_adj)) +
  geom_abline(colour = "grey70") + geom_point(colour = INK, size = 2) +
  labs(x = "Raw share choosing profile 1", y = "Adjusted P(choose profile 1)")
save_fig(p, "left_bias_raw_vs_adj", w = 4, h = 4)

writeLines(c(paste("meta_version:", META_VERSION), paste("conj_versions:", paste(CONJ_VERSIONS, collapse = ", ")),
             paste("n_tables_requested:", N_TABLES), paste("seed:", SEED), paste("run_date:", Sys.Date()),
             "tables:", tabs), file.path(OUT, "provenance.txt"))
message("done: ", OUT)
