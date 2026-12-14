# Every number main.tex quotes, from the result files (no fitting). Run after 01-04.
#   Rscript 07_paper_numbers.R                              # current results
#   Rscript 07_paper_numbers.R results/archive/v60_0        # an archived set
suppressPackageStartupMessages(library(data.table))
R <- commandArgs(TRUE); R <- if (length(R)) R[1] else "results"
rd <- function(f) fread(file.path(R, f)); say <- function(...) cat(sprintf(...), "\n")
q3 <- function(x) sprintf("%.3f", x)
tl <- rd("descriptives/table_level.csv")
say("\n## tables %d; respondents %.2fM; profile judgements %.1fM", nrow(tl), sum(tl$n_respondents) / 1e6, rd("descriptives/sample_sizes.csv")[variable == "Profile judgements", total] / 1e6)
say("countries %d; deposits %d; two-profile %.0f%%; median respondents %.0f; median attributes %.0f, 4-7: %.0f%%; >10 attributes: %d",
    uniqueN(setdiff(trimws(unlist(strsplit(tl$country, ";"))), c("", NA, "unknown"))), uniqueN(tl$doi_data), 100 * mean(tl$n_profiles == 2), median(tl$n_respondents),
    median(tl$n_attributes), 100 * mean(tl$n_attributes %in% 4:7), sum(tl$n_attributes > 10))
L <- rd("left_bias/per_table.csv")[is.na(note) | note == ""]; P <- rd("left_bias/pooled.csv")
pp <- P[set == "all" & quantity == "Pooled P(choose profile 1)"]; pi <- P[set == "all" & grepl("prediction", quantity)]
if (nrow(pi)) say("prediction interval for a new table [%s, %s]; deposits %d", q3(pi$ci_lo), q3(pi$ci_hi), as.integer(P[set == "all" & quantity == "Deposits", estimate]))
say("\n## left bias: %d tables; pooled %s [%s, %s]; in .48-.56: %.0f%%; outside .40-.60: %d", nrow(L), q3(pp$estimate), q3(pp$ci_lo), q3(pp$ci_hi),
    100 * mean(L$p_adj >= .48 & L$p_adj <= .56), sum(L$p_adj < .4 | L$p_adj > .6))
out <- L[p_adj < .4 | p_adj > .6, .(table, p_adj = round(p_adj, 3), raw = round(raw_share, 3), optout = flag_optout_in_forced, aliased = n_aliased, tpr = tasks_per_resp_median, n_resp, n_tasks)][order(-p_adj)]
print(out, nrows = 60)
dd <- 100 * abs(L$raw_share - L$p_adj); say("raw vs adjusted: median gap %.2f points; 90th pct %.2f; mean raw %.3f", median(dd), quantile(dd, .9), mean(L$raw_share))
O <- rd("task_order/per_table.csv"); B <- rd("task_order/by_position.csv"); ok <- O[n_flags == 0, table]
fx <- O$flag_fixed_sequence %in% TRUE; rp <- if ("flag_repeated_profiles" %in% names(O)) O$flag_repeated_profiles %in% TRUE else rep(FALSE, nrow(O))
oth <- O$n_flags - fx - rp > 0
say("\n## task order: fitted %d; analysis %d; set aside %d: fixed %d, repeated %d, other flags %d; in more than one group %d", nrow(O), length(ok), sum(O$n_flags > 0), sum(fx), sum(rp), sum(oth), sum(fx + rp + oth > 1))
b <- B[table %in% ok & n >= 200 & pos <= 10]; say("tables in the figure %d; with no usable position %d", uniqueN(b$table), length(ok) - uniqueN(b$table))
print(b[, .(tables = .N, ratio = round(median(lambda_rel), 3), p_left = round(median(plogis(delta)), 4)), by = pos][order(pos)])
C1 <- rd("task_order/task1_check/pooled.csv"); print(C1)
H <- rd("heterogeneity/per_table.csv")[is.na(note) | note == ""]; S <- H[!(flag_runaway %in% TRUE) & !is.na(null_het_mean)]
say("\n## heterogeneity: fitted %d; shown %d; runaway %d; >3,000 respondents %d, of those shown %d", nrow(H), nrow(S), sum(H$flag_runaway %in% TRUE), sum(H$n_resp_total > 3000), sum(S$n_resp_total > 3000))
r <- S$het / S$signal
say("above noise q95: %d (%.0f%%); median ratio to noise mean %.1f; median ratio to pooled %.2f; above 1 in %.0f%%; share ranking opposite %.2f",
    sum(S$het > S$null_het_q95), 100 * mean(S$het > S$null_het_q95), median(S$het / S$null_het_mean), median(r), 100 * mean(r > 1), pnorm(-1 / median(r)))
say("unflagged shown: %d", sum(S$n_flags == 0))
