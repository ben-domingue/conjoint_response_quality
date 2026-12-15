## E3 rank 008 -- ornelasherrera_2023_circular_farming; target: Table 6 (total WTP vs NONE),
## Ornelas Herrera, Baba, Kallas et al. 2025, Agricultural and Food Economics 13:7
##
## STEP-ONE SPECIFICATION (from the article pp. 6-11, Tables 1-3 and 5, before any run; no authors'
## code in the deposit)
##   Model     : random-parameter (mixed) logit, one model per country x product (18 models).
##               Labelled design, 4 alternatives per task: ORG, CONV, CIRC and NONE (NONE = 0).
##               V_j = ASC_j + alpha_j * P_j, j in {ORG, CONV, CIRC}; ASC_j ~ independent normal
##               (random), alternative-specific own-price coefficients fixed (Table 5 lists only
##               own-price alphas, so the "universal logit" cross-price terms of eq. 4 are not in
##               the estimated model).  Panel: random ASCs constant within respondent over the 4
##               tasks of the product (NLOGIT RPL panel; article silent -> standard panel RPL).
##               500 draws (article: NLOGIT 6.0, "500 random draws"; here Halton draws, logitr).
##   Outcome   : choice; NONE chosen when none of the 3 profiles has choice = 1.
##   WTP       : WTP_j = -mean(ASC_j) / alpha_j (eq. 5), 95% CI by delta method on the
##               model-based (inverse Hessian) covariance; se = delta-method se.
##   Prices    : HARMONIZATION REPAIR, pre-specified.  IRW attr_price carries the Belgium price
##               vector for every country (status note).  The article prints each country's price
##               vector (Tables 1-3, 4 ascending levels per product x system).  Price used = the
##               country's level with the same rank (1-4, ascending) as the IRW (Belgium) level
##               within product x system.  Assumption: the country designs share the level-index
##               design.  Prices in EUR (estimating in local currency and converting WTP to EUR is
##               equivalent, WTP scales with the price unit).
##   Sample    : all respondents of the country who answered that product's tasks; no weights.
## STEP TWO: skipped (WTP from a mixed logit; the standardized LPM AMCE does not suit this target).
## CHANGE LOG (after first run): no specification change.  First run: all 54 WTPs discrepant,
##   including Belgium (prices unaffected by the repair); Belgium pork LL -2636 vs published -2605
##   with the same N, several price coefficients positive.  cause_guess added (constant by country):
##   analysis (model not recoverable: the "universal logit" cross-price terms of eq. 4 may be in the
##   estimated RPL; draws/panel unstated) plus, outside Belgium, harmonization (IRW prices are the
##   Belgium vector; country prices rebuilt by an assumed rank mapping).  Source issues also present:
##   several printed CIs exclude their own estimate.  Not changed, to avoid fitting to the targets.
suppressMessages({library(data.table); library(logitr)})
set.seed(20261116)
d <- fread("~/.cache/conjoint_automated_duplication/raw/ornelasherrera_2023_circular_farming.csv.gz",
           na.strings = c("NA", ""), colClasses = list(character = "cov_birth_year"))
d[, p_be := as.numeric(sub("EUR ([0-9.]+) per.*", "\\1", attr_price))]
sys <- c("Organic farming" = "ORG", "Conventional farming" = "CONV", "Circular farming" = "CIRC")
d[, alt := sys[attr_farming_system]]
ctry <- c("Spain", "Poland", "Italy", "Hungary", "Croatia", "Belgium")
vec <- list(  # article Tables 1-3, ascending levels, columns in ctry order
  pork = list(ORG = rbind(c(9,5.65,8,5.5,6.6,12), c(10,6.3,10,6,6.9,14), c(11,6.95,12,6.5,7.2,16), c(12,7.6,14,7,7.5,18)),
              CONV = rbind(c(3,2.2,3,3,3.3,5), c(4,2.6,3.8,3.2,3.8,6), c(5,3,4.6,3.4,4.3,7), c(6,3.4,5.4,3.6,4.8,8)),
              CIRC = rbind(c(5,3,4.6,3.4,4.2,7), c(6,3.5,5.4,3.6,4.7,8), c(7,4,6.2,3.8,5.2,9), c(8,4.5,7,4,5.7,10))),
  milk = list(ORG = rbind(c(1.2,.9,1.5,1.3,1.6,1.4), c(1.3,1.7,1.6,1.4,1.75,1.5), c(1.4,2.15,1.7,1.5,1.9,1.6), c(1.5,2.6,1.8,1.6,2.05,1.7)),
              CONV = rbind(c(.6,.45,.9,.7,.5,.8), c(.7,.5,1,.8,.65,.9), c(.8,.55,1.1,.9,.8,1), c(.9,.6,1.2,1,.95,1.1)),
              CIRC = rbind(c(.9,.55,1.1,.9,.85,1), c(1,.6,1.2,1,1,1.1), c(1.1,.7,1.3,1.1,1.15,1.2), c(1.2,.75,1.4,1.2,1.3,1.3))),
  bread = list(ORG = rbind(c(2.5,2.8,1.4,1.5,2.1,2.1), c(3,3.3,1.6,1.6,2.4,2.3), c(3.5,3.8,1.8,1.7,2.7,2.5), c(4,4.3,2,1.8,2.9,2.7)),
               CONV = rbind(c(.8,.9,.8,.9,1,1.4), c(1,1.2,.9,1,1.2,1.5), c(1.2,1.5,1,1.1,1.4,1.6), c(1.4,1.8,1.1,1.2,1.6,1.7)),
               CIRC = rbind(c(1.2,1.5,1,1.1,1.4,1.6), c(1.4,1.8,1.1,1.2,1.6,1.7), c(1.6,2.2,1.2,1.3,1.8,1.8), c(1.8,2.5,1.3,1.4,2,1.9))))
# check IRW levels equal the Belgium column, then map by rank
for (p in names(vec)) for (a in names(vec[[p]])) {
  lv <- sort(unique(d[trial_product == p & alt == a, p_be]))
  stopifnot(isTRUE(all.equal(lv, vec[[p]][[a]][, 6])))
}
d[, price := mapply(function(p, a, pb, c) { v <- vec[[p]][[a]]; v[match(pb, v[, 6]), match(c, ctry)] },
                    trial_product, alt, p_be, cov_country)]
stopifnot(!anyNA(d$price))
tg <- fread("analysis/private/e3/targets_final.csv", colClasses = "character", na.strings = NULL)
tg <- tg[startsWith(target_id, "008-")]
tg[, country := sub("cov_country == ([A-Za-z]+);.*", "\\1", sample_notes)]
tg[, product := sub(".*trial_product == ([a-z]+);.*", "\\1", sample_notes)]
tg[, alt := sys[irw_level]]
rows <- list(); fits <- list()
for (p in c("pork", "milk", "bread")) for (cc in ctry) {
  s <- d[trial_product == p & cov_country == cc]
  # long data with NONE alternative
  w <- dcast(s, id + task ~ alt, value.var = c("price", "choice"))
  w[, choice_NONE := as.integer(choice_ORG + choice_CONV + choice_CIRC == 0)]
  L <- rbindlist(lapply(c("ORG", "CONV", "CIRC", "NONE"), function(a) data.table(
    id = w$id, task = w$task, alt = a, choice = w[[paste0("choice_", a)]],
    asc_org = as.integer(a == "ORG"), asc_conv = as.integer(a == "CONV"), asc_circ = as.integer(a == "CIRC"),
    p_org = if (a == "ORG") w$price_ORG else 0, p_conv = if (a == "CONV") w$price_CONV else 0,
    p_circ = if (a == "CIRC") w$price_CIRC else 0)))
  setorder(L, id, task, alt); L[, obsID := .GRP, by = .(id, task)]
  m <- logitr(data = L, outcome = "choice", obsID = "obsID", panelID = "id",
              pars = c("asc_org", "asc_conv", "asc_circ", "p_org", "p_conv", "p_circ"),
              randPars = c(asc_org = "n", asc_conv = "n", asc_circ = "n"),
              numDraws = 500, drawType = "halton", numMultiStarts = 5, numCores = 1)
  b <- coef(m); V <- vcov(m)
  cat(sprintf("%s %s n_resp=%d LL=%.2f | %s\n", p, cc, uniqueN(L$id), m$logLik,
              paste(names(b), round(b, 3), collapse = " ")))
  for (a in c("ORG", "CONV", "CIRC")) {
    an <- paste0("asc_", tolower(a)); pn <- paste0("p_", tolower(a))
    wtp <- -b[an] / b[pn]; g <- c(-1 / b[pn], b[an] / b[pn]^2)
    se <- sqrt(drop(t(g) %*% V[c(an, pn), c(an, pn)] %*% g))
    id_ <- tg[country == cc & product == p & alt == a, target_id]
    rows[[length(rows) + 1]] <- data.table(target_id = id_, step = 1, estimate = unname(wtp), se = se,
      n_obs = uniqueN(L$obsID), n_resp = uniqueN(L$id),
      spec_note = "panel RPL random normal ASCs, fixed own-price; WTP=-ASC/price delta; prices mapped by rank to country vector",
      cause_guess = if (cc == "Belgium") "analysis: RPL spec (cross-price terms, draws, panel) not recoverable; published LL better"
                    else "harmonization+analysis: IRW prices are Belgium's (rebuilt by rank); RPL spec not recoverable")
  }
}
out <- rbindlist(rows); setorder(out, target_id)
fwrite(out, "analysis/out/e3_results/rank_008.csv")
print(out[, .(target_id, round(estimate, 2), round(se, 3), n_resp)], nrows = 60)
