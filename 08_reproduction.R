# Appendix: reproduction of published estimates from IRW tables, at scale.
# The reproductions come from the prespecified E3 study in the orchestra project
# (/home/ben/Dropbox/projects/orchestra/conjoint_automated_duplication, plan/prespec_E3.md):
# deposits in random order within design type, plus three hand-picked anchors; one
# published table of estimates per deposit; step 1 matches the published specification,
# step 2 is an unweighted linear probability model with respondent-clustered SEs.
# Its rank scripts were rerun unchanged on the tables pinned in R/common.R, in
# data/repro_v95/ (git-ignored: the typed targets carry article and level text).
# This script turns that run's summary into results/reproduction/ and results/tables/reproduction.tex.
source("R/common.R")
W <- "data/repro_v95/analysis/out"; OUT <- file.path(RES_DIR, "reproduction"); dir.create(OUT, showWarnings = FALSE)
st <- fread(file.path(W, "e3_status.csv")); sm <- fread(file.path(W, "e3_summary.csv"))
short_ref <- function(r) {
  au <- trimws(sub("\\s+(19|20)[0-9]{2}.*$", "", r)); yr <- regmatches(r, regexpr("(19|20)[0-9]{2}", r))
  a <- trimws(unlist(strsplit(au, ",|&"))); a <- a[a != "" & a != "et al."]
  paste(if (length(a) == 1) a else if (length(a) == 2) paste(a, collapse = " \\& ") else paste(a[1], "et al."), yr)
}
cause_lab <- function(x) { if (is.na(x) || x == "") return("")
  x <- unlist(strsplit(x, ";")); paste(c(analysis = "analysis", source = "source", harmonization = "IRW table", unresolved = "unresolved")[x], collapse = ", ") }
s1 <- sm[step == 1][order(set != "anchor", rank)]
s1[, `:=`(study = vapply(article_ref, short_ref, ""), n_tab = lengths(strsplit(tables, ";")),
          cause = vapply(cause_categories, cause_lab, ""))]
fwrite(sm[, !"causes"], file.path(OUT, "summary.csv")); fwrite(st[, .(rank, set, tables, decision, reason_code = substr(reason, 1, 1))], file.path(OUT, "screening.csv"))
row <- function(d) sprintf("%s & %d & %d & %d & %d & %d & %s & %s \\\\", d$study, d$n_tab, d$n_estimated, d$exact, d$close, d$discrepant,
                           c(reproduced = "yes", mostly = "mostly", `not reproduced` = "no")[as.character(d$deposit_class)], d$cause)
tot <- function(g) s1[set == g, sprintf("\\textit{Total} & %d & %d & %d & %d & %d & & \\\\", sum(n_tab), sum(n_estimated), sum(exact), sum(close), sum(discrepant))]
writeLines(c("\\begin{table}[p]", "\\centering", "\\footnotesize", "\\setlength{\\tabcolsep}{4pt}",
  "\\caption{Reproduction of published estimates from IRW tables (step 1: the published specification). Each row is a deposit and its target, the first numbered table of main conjoint estimates in the article or its appendix. An estimate is exact if it matches the published value to the published rounding with a standard-error ratio in [0.95, 1.05], close if it is within 0.25 published standard errors with a ratio in [0.8, 1.25], and discrepant otherwise. A deposit is reproduced if every estimate is exact or close and mostly reproduced if at least 80\\% are. The cause of each discrepancy is an analysis choice the article does not report, the source (printed values, or a deposit that does not match the article), or the IRW table.}",
  "\\label{reproduction.tab}", "\\begin{tabular}{lrrrrrll}", "\\toprule",
  "Study & Tables & Estimates & Exact & Close & Discrepant & Reproduced & Cause \\\\", "\\midrule",
  "\\multicolumn{8}{l}{\\textit{Chosen by hand}} \\\\", row(s1[set == "anchor"]), tot("anchor"), "\\midrule",
  "\\multicolumn{8}{l}{\\textit{Drawn at random}} \\\\", row(s1[set == "random"]), tot("random"),
  "\\bottomrule", "\\end{tabular}", "\\end{table}"), file.path(RES_DIR, "tables", "reproduction.tex"))
print(s1[, .N, by = .(set, deposit_class)])
print(sm[step == 2, .(deposits = .N, est = sum(n_estimated), exact = sum(exact), close = sum(close), disc = sum(discrepant)), by = .(set, deposit_class)])
print(st[, .N, by = .(set, decision, code = substr(reason, 1, 1))])
