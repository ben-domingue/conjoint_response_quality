## E3 rank 013 -- Oluoch-Aridi, Adam, Wafula & Kokwaro 2020 PLOS ONE, Table 4 (conditional logit, base model)
## IRW table: oluocharidi_2020_nairobi.  Deposit (figshare) ships data only (xlsx), no code.
##
## STEP-ONE SPECIFICATION (written from the article before any run):
##  - Estimator: conditional logit (Stata 15 clogit), one stratum per woman x choice set, three
##    alternatives: facility A, facility B, opt-out (home delivery). Article: "No. of Observ. 20208" =
##    421 women x 16 sets x 3 alternatives, so the model uses all 421 women and all 16 sets as stored
##    (the text's N = 411 / 8 sets per woman is not what the table's N implies).
##  - Rebuild the opt-out alternative: IRW dropped it; a task where both profiles have choice 0 is a
##    chosen opt-out. Opt-out row: all attribute dummies 0, cost 0, ASC = 1.
##  - Coding: dummy coding, one dummy per binary attribute for the level labelled "Ref" in Table 4
##    (clean, equipment available, kind/supportive, good clinical quality, close distance); the other
##    level is 0 (Stata drops the second dummy of each pair as collinear). Expected signs "+" imply the
##    coefficient is good-vs-bad.
##  - ASC: indicator for the opt-out alternative (Table 4 row label "ASC (opt-out)"). The methods text
##    also calls the constant "general preference for ... a health facility compared to ... opting
##    out"; that coding would only flip the ASC sign (other coefficients unchanged). Row label used.
##  - Cost: linear, in Ksh (3000/5000/8000), opt-out = 0.
##  - Weights: none. SE: model-based (clogit default; clustering not stated).
##  - Step 2 (LPM AMCE) skipped: target is a conditional-logit coefficient.
## CHANGES AFTER FIRST RUN: none.
## ANNOTATION after first run (no specification change): cause_guess filled from the comparison.
##  013-001: printed SE 0.434 contradicts its own CI (1.403-1.573 -> 0.043): source (print error).
##  013-007: SE ratio 0.94; published SEs/CIs imply a vce not stated in the article (log-likelihood
##  -3397 matches -3396.87, so the model is the same): analysis.
suppressMessages({library(data.table); library(survival)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/oluocharidi_2020_nairobi.csv.gz", na.strings = c("NA", ""))
d[, `:=`(clean = as.integer(attr_cleanliness == "Clean health facility"),
         equip = as.integer(attr_equipment == "Medical equipment and supplies available"),
         kind = as.integer(attr_attitude == "Kind and supportive healthcare worker"),
         good = as.integer(attr_quality == "Good quality of clinical services"),
         close = as.integer(attr_distance == "Health facility is close to residence"),
         cost = as.numeric(sub("Ksh", "", attr_cost)), asc = 0L)]
oo <- d[, .(choice = as.integer(sum(choice) == 0)), .(id, task)]
oo[, `:=`(profile = 3L, clean = 0L, equip = 0L, kind = 0L, good = 0L, close = 0L, cost = 0, asc = 1L)]
x <- rbind(d[, .(id, task, profile, choice, clean, equip, kind, good, close, cost, asc)], oo, use.names = TRUE)
x[, strat := paste(id, task)]
stopifnot(x[, sum(choice), strat][, all(V1 == 1)])
m <- clogit(choice ~ clean + equip + asc + kind + good + close + cost + strata(strat), data = x)
cf <- coef(m); se <- sqrt(diag(vcov(m)))
print(cbind(cf, se)); cat("n rows", nrow(x), " LL", m$loglik[2], "\n")
map <- c(`013-001` = "clean", `013-002` = "equip", `013-003` = "asc", `013-004` = "kind",
         `013-005` = "good", `013-006` = "close", `013-007` = "cost")
out <- data.table(target_id = names(map), step = 1, estimate = unname(cf[map]), se = unname(se[map]),
                  n_obs = nrow(x), n_resp = uniqueN(x$id),
                  spec_note = "clogit 3 alts incl rebuilt opt-out; good-level dummies; cost linear Ksh; ASC=opt-out; model SE")
out[, cause_guess := ""]
out[target_id == "013-001", cause_guess := "source"]
out[target_id == "013-007", cause_guess := "analysis"]
fwrite(out, "analysis/out/e3_results/rank_013.csv")
