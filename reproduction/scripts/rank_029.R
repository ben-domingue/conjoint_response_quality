## E3 rank 29: Leal & Musgrave (2022, Foreign Policy Analysis), Appendix Table A12 col (1) "Main Model".
## IRW table: leal_2022_cyber_attribution (1,233 MTurk respondents x 5 tasks x 2 scenarios).
##
## STEP-ONE SPECIFICATION (from appendix Table A12, Tables A10-A11, and the authors' deposited code
## "Figure 4 Figure 5 MTurk.do" and "Conjoint Data Cleaning.do", read only; written before any run):
##   Outcome: rating_confidence (0-100 confidence in the attribution; authors' `confident`).
##   Estimator: OLS, Stata `reg confident white age college female republican7 i.target i.economic
##     i.death i.confidence i.aggressortype i.aggressororigin i.purpose i.indconcur
##     i.policymakertype##i.policymakerconcur task choice, vce(cluster caseid)`.
##   Regressors (authors' cleaning do-file, wave-1 answers):
##     white = 1 if race is exactly "White" and Hispanic "No", else 0;
##     age = 2019 - birth year; college = 1 for Bachelor's/Master's/Professional/Doctorate, 0 for the
##     other four categories; female = 1 Female, 0 Male, missing for other;
##     republican7 = 1 if party Republican or leans Republican, 0 if party Democrat or leans
##     Democratic, else missing (pure independents with no lean);
##     task = task number (linear), choice = scenario number 1/2 (the reshape index `pchoice`; IRW
##     `profile`).
##   Baselines (Stata lowest code = authors' 0 level): target Large U.S. corporations; economic
##     Minimal; deaths No; intel confidence Somewhat certain; type An individual; origin Israel;
##     purpose No clear motivation; experts mostly reject it; policymaker Secretary of Defense
##     Shanahan; reaction disputed it; Trump x reaction interaction.
##   Sample: all rows; Stata listwise deletion on missing regressors (article N = 12,290). The
##     "implausible scenarios" of the article are design restrictions on type x origin (appendix
##     Table A10), not exclusions of rows.
##   Weights: none. SE: CR1 clustered by respondent (Stata vce(cluster)); estimatr se_type="stata".
##   Table prints t statistics; the comparison derives se = |b / t|.
## STEP TWO: OLS of rating_confidence on the 10 attributes only (main effects, no interaction, no
##   covariates/task/choice), same baselines, unweighted, CR1 clustered by respondent. Step-2 rows only
##   for attribute main-effect targets (the Trump and reaction main effects in the table are
##   conditional effects of the interaction model; they get a step-2 row with the main-effect AMCE).
## CHANGE LOG: (2026-11-15) cause_guess column filled in the results file after 14_e3_compare.py
##   ("analysis" for discrepant rows, blank otherwise); no change to the specification or estimates.
suppressMessages({library(data.table); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/leal_2022_cyber_attribution.csv.gz",
           na.strings = c("NA", ""), colClasses = "character")
d[, y := as.numeric(rating_confidence)]
d[, white := as.integer(cov_race == "White" & cov_hispanic == "No")]
d[, age := 2019 - as.numeric(cov_birth_year)]
col1 <- c("Bachelor's degree (e.g. BA, BS)", "Doctorate (e.g. PhD, EdD)", "Master's degree (e.g. MA, MS, M.Ed.)",
          "Professional degree (e.g. JD, MD, DDS)")
col0 <- c("Associate degree (e.g. AA, AS)", "Less than a high school diploma", "Some college, no degree",
          "High school degree or equivalent (e.g., GED)")
d[, college := fifelse(cov_education %in% col1, 1L, fifelse(cov_education %in% col0, 0L, NA_integer_))]
d[, female := fifelse(cov_gender == "female", 1L, fifelse(cov_gender == "male", 0L, NA_integer_))]
d[, republican7 := NA_integer_]
d[cov_party_id == "Republican" | cov_party_lean %in% "Republican", republican7 := 1L]
d[cov_party_id == "Democrat" | cov_party_lean %in% "Democratic", republican7 := 0L]
d[, task_n := as.numeric(task)]; d[, choice_n := as.numeric(profile)]
base <- c(attr_target = "Large U.S. corporations", attr_economic_damage = "Minimal", attr_deaths = "No",
          attr_intel_confidence = "Somewhat certain", attr_perpetrator_type = "An individual",
          attr_perpetrator_origin = "Israel", attr_purpose = "No clear motivation", attr_experts = "mostly reject it",
          attr_policymaker = "Secretary of Defense Shanahan", attr_policymaker_reaction = "disputed it")
for (a in names(base)) { stopifnot(base[[a]] %in% d[[a]]); d[[a]] <- relevel(factor(d[[a]]), ref = base[[a]]) }
f1 <- as.formula(paste("y ~ white + age + college + female + republican7 +",
                       paste(names(base)[1:8], collapse = " + "), "+ attr_policymaker * attr_policymaker_reaction + task_n + choice_n"))
m1 <- lm_robust(f1, data = d, clusters = id, se_type = "stata")
u1 <- d[complete.cases(d[, c("y", "white", "age", "college", "female", "republican7"), with = FALSE])]
cat("N step1", nobs(m1), uniqueN(u1$id), "\n")
tg <- fread("analysis/private/e3/targets_final.csv", colClasses = "character", na.strings = NULL)[rank == "29"]
covterm <- c(cov_race = "white", cov_birth_year = "age", cov_education = "college", cov_gender = "female", cov_party_id = "republican7")
tg[, term := fcase(irw_attr %in% names(covterm), covterm[irw_attr],
                   irw_attr == "task", "task_n", irw_attr == "(unknown)", "choice_n", irw_attr == "(intercept)", "(Intercept)",
                   irw_attr == "attr_policymaker:attr_policymaker_reaction",
                   paste0("attr_policymaker", sub(":.*", "", irw_level), ":attr_policymaker_reaction", sub(".*:", "", irw_level)),
                   default = paste0(irw_attr, irw_level))]
stopifnot(all(tg$term %in% names(coef(m1))))
r1 <- data.table(target_id = tg$target_id, step = 1L, estimate = coef(m1)[tg$term], se = m1$std.error[tg$term],
                 n_obs = nobs(m1), n_resp = uniqueN(u1$id), spec_note = "OLS as authors do-file; CR1 cluster id; listwise", cause_guess = "")
r1[tg$irw_attr == "(unknown)", spec_note := "choice = scenario number (authors reshape index); CR1 cluster id"]
f2 <- as.formula(paste("y ~", paste(names(base), collapse = " + ")))
m2 <- lm_robust(f2, data = d, clusters = id, se_type = "stata")
s2 <- tg[grepl("^attr_", irw_attr) & !grepl(":", irw_attr)]
r2 <- data.table(target_id = s2$target_id, step = 2L, estimate = coef(m2)[s2$term], se = m2$std.error[s2$term],
                 n_obs = nobs(m2), n_resp = uniqueN(d$id), spec_note = "OLS AMCE attributes only; CR1 cluster id", cause_guess = "")
res <- rbind(r1, r2); res[, `:=`(estimate = signif(estimate, 6), se = signif(se, 6))]
print(res[, 1:6])
fwrite(res, "analysis/out/e3_results/rank_029.csv")
