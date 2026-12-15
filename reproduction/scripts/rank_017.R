## E3 rank 017 -- Bergquist, Mildenberger & Stokes 2020 ERL, Appendix Table A-5 (Conjoint 2, average effects)
## IRW table: bergquist_2020_gnd_energy. Authors' code read (not run): analysis_main.R (lmfunc2),
## analysis_stackdata.R (stack2 construction).
##
## STEP-ONE SPECIFICATION (written from the appendix and the authors' code before any run):
##  - Sample: all Experiment-2 rows (stack2 = 3 tasks x 2 packages per respondent, no drops; the
##    authors' file is the 2,427 respondents of gnd_weighted_conjoint2, as in IRW).
##  - Outcome: selected (IRW choice; forced choice, one package per task).
##  - Estimator: weighted lm, selected ~ Carbon + Legacy + Energy + Investments + Cost + Size +
##    Transportation + factor(vignette_id), weights = raked weight (IRW cov_survey_weight);
##    vignette_id = scenario 1-3 within the experiment (IRW task).
##  - Baselines: No carbon tax; (not shown) for fossil fuel companies, electricity generation,
##    investments, transportation (authors: "no ... policy"); $10 per month; $100 billion per year.
##  - SE: authors' vcovCluster by respondent id: sandwich with dfc = M/(M-1) * (N-1)/(N-K),
##    K = model rank. Intercept and task dummies are targets too.
##  - Step 2: unweighted LPM, same attributes and baselines, no task dummies, respondent-clustered
##    CR1 SEs. Intercept and task-dummy targets get no step-2 row (not AMCEs).
## CHANGES AFTER FIRST RUN: none.
## ANNOTATION after first run (no specification change): step-2 rows are unweighted and drop task FE,
##  so differences from the weighted published table are cause_guess = analysis.
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/bergquist_2020_gnd_energy.csv.gz", na.strings = c("NA", ""))
stopifnot(d[, sum(choice), .(id, task)][, all(V1 == 1)])
rl <- function(v, ref) relevel(factor(v), ref = ref)
d[, `:=`(carbon = rl(attr_carbon_tax, "No carbon tax"), legacy = rl(attr_fossil_fuel_companies, "(not shown)"),
         energy = rl(attr_electricity_generation, "(not shown)"), invest = rl(attr_investments, "(not shown)"),
         cost = rl(attr_energy_costs, "$10 per month"), size = rl(attr_government_spending, "$100 billion per year"),
         transp = rl(attr_transportation, "(not shown)"), vig = factor(task))]
lv <- c(`017-002` = "carbonCarbon tax, with revenues used to reduce income taxes for all Americans",
        `017-003` = "carbonCarbon tax, with revenues distributed as monthly payments to all Americans",
        `017-004` = "carbonCarbon tax, with revenues invested in clean energy infrastructure",
        `017-005` = "legacyPay companies to shut down coal plants",
        `017-006` = "legacyEliminate government subsidies for fossil fuels",
        `017-007` = "legacyProsecute fossil fuel companies for promoting false information about climate change",
        `017-008` = "energyAll electricity comes from solar, wind, and hydro power by 2040",
        `017-009` = "energyAll electricity comes from clean coal, natural gas, solar, wind and hydro power by 2040",
        `017-010` = "energyAll electricity comes from nuclear, solar, wind, and hydro power by 2040",
        `017-011` = "energyAll coal-fired power plants shut down by 2030",
        `017-012` = "investFund a program to make buildings more energy-efficient",
        `017-013` = "investInvest in technologies that remove carbon pollution from the air and store it underground",
        `017-014` = "investPay farmers to store carbon in their soils and forests",
        `017-015` = "cost$35 per month", `017-016` = "cost$55 per month",
        `017-017` = "size$250 billion per year", `017-018` = "size$500 billion per year",
        `017-019` = "transpRequire that only electric cars can be sold starting in 2030",
        `017-020` = "transpInvest billions per year in public transit")
terms1 <- c(`017-001` = "(Intercept)", lv, `017-021` = "vig2", `017-022` = "vig3")
m <- lm(choice ~ carbon + legacy + energy + invest + cost + size + transp + vig, data = d, weights = cov_survey_weight)
M <- uniqueN(d$id); N <- nrow(d); K <- m$rank
uj <- apply(estfun(m), 2, function(x) tapply(x, d$id, sum))
V <- (M / (M - 1)) * ((N - 1) / (N - K)) * sandwich(m, meat = crossprod(uj) / N)
stopifnot(all(terms1 %in% names(coef(m))))
s1 <- data.table(target_id = names(terms1), step = 1, estimate = coef(m)[terms1], se = sqrt(diag(V))[terms1],
                 n_obs = N, n_resp = M, spec_note = "WLS LPM raked weight, task FE, cluster id (authors vcovCluster)")
m2 <- lm_robust(choice ~ carbon + legacy + energy + invest + cost + size + transp, data = d, clusters = id, se_type = "stata")
s2 <- data.table(target_id = names(lv), step = 2, estimate = coef(m2)[lv], se = m2$std.error[lv],
                 n_obs = N, n_resp = M, spec_note = "unweighted LPM AMCE, CR1 cluster id")
out <- rbind(s1, s2); out[, cause_guess := ""]
out[step == 2, cause_guess := "analysis"]
print(out[, .(target_id, step, estimate = round(estimate, 4), se = round(se, 4))])
fwrite(out, "analysis/out/e3_results/rank_017.csv")
