# 09: Appendix table comparing the full hierarchical mixed logit (05, MODEL=full) with the paper's
# one-multiplier-per-attribute model (05, MODEL=scaled) on the ten tables plus the lemi pilot.
# Cheap: reads results/full_model/ten_summary.csv (written by notes/checks/full_model_ten_summary.R
# from the Sherlock fits). Writes results/tables/full_model.tex and copies it to Overleaf.
#   Rscript 09_full_model_table.R
source("R/common.R")
s <- fread(file.path(RES_DIR, "full_model", "ten_summary.csv"))
f2 <- function(x) sprintf("%.2f", x)
d <- s[, .(
  Table = tex_escape(table),
  N,
  `Reordering` = sprintf("%.2f [%.2f, %.2f]", D_real, D_real_lo, D_real_hi),
  `Zero truth` = paste0(f2(pmax(D_rep1_hi, D_rep2_hi))),
  `Clear` = ifelse(D_clear, "yes", ""),
  `$\\Delta\\ell$ (SE)` = sprintf("%+.3f (%.3f)", dll_full_minus_scaled, dll_se),
  `$\\hat h$ (full/ours)` = paste(f2(h_full), f2(h_scaled), sep = " / "),
  `Fit` = ifelse(poor_diag == "", "clean", "poor"))]
setorder(d, Table)
cap <- paste(
  "The full hierarchical mixed logit compared with the paper's one-multiplier model in eleven tables.",
  "$N$ is the number of respondents fit (at most 1,000).",
  "Reordering: posterior median [95\\% interval] of the share of person-level heterogeneity in attributes",
  "with three or more levels that lies off the pooled pattern of levels, from the full model.",
  "Zero truth: the larger of the two 97.5th percentiles of the same share when the full model is fit to choices",
  "simulated from the one-multiplier fit, in which nobody reorders levels. Clear: the real interval lies above it.",
  "$\\Delta\\ell$: held-out log-likelihood per choice, full model minus one-multiplier model, on one task per respondent",
  "(paired SE).",
  "$\\hat h$: the heterogeneity summary of Section \\ref{het.sec} under each model.",
  "Fit is poor if any of the table's four fits has $\\hat R > 1.05$ or bulk ESS $< 100$.")
# tex() escapes every cell; this table carries LaTeX in its cells and headers, so call kable directly.
d[, N := formatC(N, format = "d", big.mark = ",")]
d[, `$\\Delta\\ell$ (SE)` := sub("^[+-]0\\.000 ", "0.000 ", `$\\Delta\\ell$ (SE)`)]
k <- knitr::kable(d, format = "latex", booktabs = TRUE, caption = cap, label = "full_model", linesep = "",
                  escape = FALSE, align = "lrlrlrrl")
k <- sub("\\label{tab:", "\\label{", k, fixed = TRUE)
k <- sub("\\begin{table}", "\\begin{table}[tb]\n\\centering\n\\scriptsize\n\\setlength{\\tabcolsep}{3pt}", k, fixed = TRUE)
writeLines(k, file.path(TEX_DIR, "full_model.tex"))
file.copy(file.path(TEX_DIR, "full_model.tex"), "~/Dropbox/Apps/Overleaf/conjoint_data/tables/full_model.tex", overwrite = TRUE)
