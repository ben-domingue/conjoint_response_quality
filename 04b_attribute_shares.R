# Where respondents disagree: each attribute's share of a table's heterogeneity.
#
# 04_heterogeneity.R summarizes the random-slope variances as
#   h^2 = mean_it sum_a s_ita^2 sigma_a^2,
# so attribute a contributes mean_it(s_ita^2) * sigma_a^2. This script splits h^2
# that way per table, from the variances cached by 04 (no refitting). The scores
# s_ita are rebuilt as 04 builds them (same respondent cap and seed), and each
# table's h is checked against the cached value.
#
# Columns: slope_sd = sigma_a (proportional spread around the pooled effect);
# rms_s = sqrt(mean s_ita^2) (size of the attribute's pooled contribution, logit);
# share_h2 = its share of h^2. A large slope_sd with a small rms_s contributes little.
#
# Run from the project root:  Rscript 04b_attribute_shares.R
# TABLES="a,b" names tables (default: the examples discussed in the paper);
# TABLES=all uses every table 04 fitted without a runaway variance. Needs the
# row-level tables (read through read_conj, cached in data/rows).
# Writes results/heterogeneity/attribute_shares.csv.

source("R/common.R")

MAX_RESP <- 3000        # must match 04_heterogeneity.R
SEED     <- 20261010    # must match 04_heterogeneity.R
HET_DIR  <- file.path(RES_DIR, "heterogeneity")
PT_DIR   <- file.path(HET_DIR, "per_table")

pt <- fread(file.path(HET_DIR, "per_table.csv"))
tabs <- Sys.getenv("TABLES", "hainmueller_2014_immigrant,miller_2024_news_selection,miller_2024_scandal_candidates")
tabs <- if (tabs == "all") pt[!(flag_runaway %in% TRUE) & (is.na(note) | note == ""), table] else strsplit(tabs, ",")[[1]]

shares_one <- function(tab) {
  x <- readRDS(file.path(PT_DIR, paste0(tab, ".rds")))
  d <- read_conj(tab); tf <- tasks_frame(d); t <- tf$t; D <- tf$D
  attrs <- grep("^attr_", names(d), value = TRUE); attrs <- attrs[order(-nchar(attrs))]
  attr_of <- vapply(colnames(D), function(cn) attrs[startsWith(cn, attrs)][1], character(1))
  set.seed(SEED); ids <- unique(t$id); if (length(ids) > MAX_RESP) ids <- sample(ids, MAX_RESP)
  keep <- t$id %in% ids; t <- t[keep]; D <- D[keep, , drop = FALSE]
  b <- coef(glm(t$y ~ D, family = binomial))[-1]; b[is.na(b)] <- 0
  S <- sapply(split(seq_along(attr_of), attr_of), function(j) drop(D[, j, drop = FALSE] %*% b[j]))
  S <- S[, apply(S, 2, sd) > 0, drop = FALSE]
  sig2 <- x$vc[-1]                                   # slope variances, in the column order of S
  stopifnot(length(sig2) == ncol(S))
  contrib <- colMeans(S^2) * sig2
  h <- sqrt(sum(contrib))
  if (abs(h - x$summary$het) > 1e-6 * max(1, h)) stop(tab, ": rebuilt h ", h, " != cached ", x$summary$het)
  data.table(table = tab, attribute = sub("^attr_", "", colnames(S)), slope_sd = sqrt(sig2),
             rms_s = sqrt(colMeans(S^2)), share_h2 = contrib / sum(contrib), h = h)
}

out <- rbindlist(lapply(tabs, function(tab) tryCatch(shares_one(tab), error = function(e) {
  message("  ", tab, ": ", conditionMessage(e)); NULL })))
out <- merge(out, pt[, .(table, n_flags, flag_runaway, flag_not_converged)], by = "table", sort = FALSE)
setorder(out, table, -share_h2)
fwrite(out, file.path(HET_DIR, "attribute_shares.csv"))
print(out, digits = 2)
