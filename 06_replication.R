# Appendix table: Bansak, Hainmueller & Hangartner (2016) from the IRW table, next to the
# effects reported in the article's text (accepted manuscript, pp. 4-5; their Fig. 2 and
# Table S9, Model 1). Linear probability model on all nine attributes, survey weights
# top-coded at 6, standard errors clustered by respondent, as in the paper.
# Writes results/tables/replication.tex and results/replication/estimates.csv.
source("R/common.R"); suppressPackageStartupMessages(library(sandwich))
OUT <- file.path(RES_DIR, "replication"); dir.create(OUT, showWarnings = FALSE)
d <- as.data.frame(read_conj("bansak_2016_asylum"))
base <- c(consistency = "Major inconsistencies", gender = "Female", origin = "Iraq", age = "21 years", occupation = "Unemployed",
          vulnerability = "None", reason = "Seeking better", religion = "Christian", language = "Speaks fluent")
for (k in names(base)) { v <- paste0("attr_", k); f <- factor(d[[v]])
  d[[v]] <- relevel(f, grep(paste0("^", base[k]), levels(f), value = TRUE)) }
m <- lm(reformulate(paste0("attr_", names(base)), "choice"), d, weights = pmin(cov_survey_weight, 6))
e <- data.table(term = names(coef(m)), est = 100 * coef(m), se = 100 * sqrt(diag(vcovCL(m, cluster = d$id))))
fwrite(e, file.path(OUT, "estimates.csv"))
show <- rbindlist(list(                        # article's wording: level, reference, reported effect (points)
  list("occupationDoctor", "Doctor", "unemployed", "13"), list("occupationTeacher", "Teacher", "unemployed", "9"),
  list("occupationAccountant", "Accountant", "unemployed", "8"), list("occupationFarmer", "Farmer", "unemployed", "5--6"),
  list("occupationCleaner", "Cleaner", "unemployed", "5--6"),
  list("languageSpeaks broken", "Broken host-country language", "fluent", "$-6$"), list("languageSpeaks no", "No host-country language", "fluent", "$-12$"),
  list("age62", "Age 62", "age 21", "$-6$"),
  list("reasonPersecution for political", "Political persecution", "economic opportunities", "15"),
  list("reasonPersecution for religious", "Religious persecution", "economic opportunities", "15"),
  list("reasonPersecution for ethnicity", "Ethnic persecution", "economic opportunities", "15"),
  list("consistencyNo", "No inconsistencies in testimony", "major inconsistencies", "11"),
  list("vulnerabilityVictim", "Victim of torture", "no vulnerability", "over 11"),
  list("religionMuslim", "Muslim", "Christian", "$-11$")))
setnames(show, c("key", "level", "ref", "pub"))
i <- vapply(show$key, function(k) { j <- which(startsWith(e$term, paste0("attr_", k))); stopifnot(length(j) == 1); j }, 1L)
num <- function(x) ifelse(x < 0, sprintf("$-%.1f$", -x), sprintf("%.1f", x))
rows <- sprintf("%s & %s & %s & %s (%.1f) \\\\", show$level, show$ref, show$pub, num(e$est[i]), e$se[i])
writeLines(c("\\begin{table}[ht]", "\\centering", "\\small",
  sprintf("\\caption{Replication of \\cite{bansak2016economic} using data from the IRW (%s respondents, %s profiles). Entries are effects on the probability that an asylum seeker is chosen, in percentage points, relative to the reference level. Published values are those given in the text of the article, which rounds them. IRW estimates are from a linear probability model with all nine attributes and the article's survey weights (top-coded at 6), with respondent-clustered standard errors in parentheses.}",
          format(uniqueN(d$id), big.mark = ","), format(nrow(d), big.mark = ",")),
  "\\label{replication.tab}", "\\begin{tabular}{llrr}", "\\toprule", "Level & Reference & Published & IRW (SE) \\\\", "\\midrule", rows, "\\bottomrule", "\\end{tabular}", "\\end{table}"),
  file.path(RES_DIR, "tables", "replication.tex"))
cat(rows, sep = "\n")
