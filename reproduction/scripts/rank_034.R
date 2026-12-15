# E3 rank 034 -- Donnaloja & Vink 2023 JEMS, Supplementary Table S4 (AMCEs, 24 targets).
# Table: donnaloja_2023_birthright_citizenship.
#
# STEP-ONE SPECIFICATION (written from the article, SI and the authors' 1-Replication.do, 2-AMCEs.do,
# 4-TableS4.do, read only, before any run)
#  - Estimator: Stata `reg outcome i.sex i.religion i.residence i.occupation i.education i.language
#    i.friends i.team_support i.children i.country##i.legal_status [pweight=weight], cl(caseid)`:
#    weighted OLS (YouGov weight = IRW cov_survey_weight), CR1 respondent-clustered vcov (Stata factor
#    G/(G-1)*(N-1)/(N-K); sandwich::vcovCL type HC1 on the weighted lm).
#  - Outcome: IRW rating (authors' recode: 1 if this profile granted, incl. "both").
#  - Baselines (from the .do recodes): sex Maschio; religion Musulmana; residence 3 anni; occupation
#    "Nessuno dei genitori lavora" (vreverse); education elementare; language Limitata; friends "Tutti
#    stranieri" (vreverse); team support "Paese d'origine" (recode 2=1); children "Quattro figli"
#    (vreverse); country Argentina; legal status "Senza permesso" (vreverse: irregular = 1, base).
#  - Romania appears only with a permit, so the Romania x irregular cell is empty (interaction dropped).
#    Linear combinations as in 4-TableS4.do (lincomest): Romania = b[Romania]; China/Pakistan/Senegal =
#    b[c] + b[c x regular]/2; Regular = b[regular] + (b[China x reg] + b[Pak x reg] + b[Sen x reg])/4.
#    SEs of the combinations from the clustered vcov.
#  - Sample: all IRW rows (IRW already keeps only Italian citizens, 1,463 respondents, as the .do).
# STEP TWO: same model and linear combinations (the interaction is needed for the country/legal-status
#  restriction), unweighted, lm_robust CR2 clustered by id.
# CHANGES AFTER FIRST RUN: none to the estimation. Post-run attribution only: step-2 rows get cause_guess
#  "analysis" (the standardized run drops the YouGov weights the published table uses; step 1 matches).
suppressMessages({library(data.table); library(sandwich); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/donnaloja_2023_birthright_citizenship.csv.gz", na.strings = c("NA", ""))
f_ <- function(x, l) { stopifnot(all(x %in% l)); factor(x, levels = l) }
d[, `:=`(
  sex = f_(attr_sex, c("Maschio", "Femmina")),
  religion = f_(attr_religion, c("Musulmana", "Cattolica", "Non credenti")),
  residence = f_(attr_residence_length, c("3 anni", "5 anni", "10 anni", "20 anni")),
  occupation = f_(attr_employment, c("Nessuno dei genitori lavora", "Solo il padre lavora", "Solo la madre lavora", "Entrambe i genitori lavorano")),
  education = f_(attr_education, c("Diploma di scuola elementare", "Diploma di scuola superiore", "Laurea")),
  language = f_(attr_italian, c("Limitata", "Sufficiente per la comunicazione efficace", "Eccellente")),
  friends = f_(attr_friends, c("Tutti stranieri", "Due italiani e due stranieri", "Tutti italiani")),
  team = f_(attr_team_support, c("Paese d'origine", "Italia", "Sia Italia che Paese d'origine")),
  children = f_(attr_children, c("Quattro figli", "Due figli", "Un figlio")),
  country = f_(attr_country, c("Argentina", "Cina", "Romania", "Pakistan", "Senegal")),
  regular = as.integer(attr_legal_status == "Con permesso di soggiorno"))]
stopifnot(all(d$attr_legal_status %in% c("Con permesso di soggiorno", "Senza permesso di soggiorno")),
          !anyNA(d$rating), !anyNA(d$cov_survey_weight))
# country x regular with Romania's (empty-cell) interaction left out, as Stata omits it
d[, `:=`(cn_reg = (country == "Cina") * regular, pk_reg = (country == "Pakistan") * regular, sn_reg = (country == "Senegal") * regular)]
f <- rating ~ sex + religion + residence + occupation + education + language + friends + team + children + country + regular + cn_reg + pk_reg + sn_reg
direct <- c("sexFemmina", "religionCattolica", "religionNon credenti", "residence5 anni", "residence10 anni", "residence20 anni",
            "occupationSolo il padre lavora", "occupationSolo la madre lavora", "occupationEntrambe i genitori lavorano",
            "educationDiploma di scuola superiore", "educationLaurea", "languageSufficiente per la comunicazione efficace",
            "languageEccellente", "friendsDue italiani e due stranieri", "friendsTutti italiani", "teamItalia",
            "teamSia Italia che Paese d'origine", "childrenDue figli", "childrenUn figlio")
combos <- function(b, V) {
  L <- matrix(0, 5, length(b), dimnames = list(c("rom", "chn", "pak", "sen", "reg"), names(b)))
  L["rom", "countryRomania"] <- 1
  L["chn", c("countryCina", "cn_reg")] <- c(1, .5)
  L["pak", c("countryPakistan", "pk_reg")] <- c(1, .5)
  L["sen", c("countrySenegal", "sn_reg")] <- c(1, .5)
  L["reg", c("regular", "cn_reg", "pk_reg", "sn_reg")] <- c(1, .25, .25, .25)
  est <- c(b[direct], drop(L %*% b))
  se <- c(sqrt(diag(V))[direct], sqrt(diag(L %*% V %*% t(L))))
  list(est = unname(est), se = unname(se))
}
m1 <- lm(f, d, weights = cov_survey_weight)
stopifnot(!anyNA(coef(m1)))
r1 <- combos(coef(m1), vcovCL(m1, cluster = ~id, type = "HC1"))
m2 <- lm_robust(f, d, clusters = id, se_type = "CR2")
r2 <- combos(coef(m2), vcov(m2))
ids <- sprintf("034-%03d", 1:24)
out <- rbind(
  data.table(target_id = ids, step = 1, estimate = r1$est, se = r1$se, spec_note = "weighted OLS (cov_survey_weight) all attrs + country x legal status; CR1 by id; country/legal AMCEs as lincomest combinations (4-TableS4.do)"),
  data.table(target_id = ids, step = 2, estimate = r2$est, se = r2$se, spec_note = "unweighted OLS all attrs + country x legal status; CR2 by id; same linear combinations"))
out[, `:=`(n_obs = nrow(d), n_resp = uniqueN(d$id), cause_guess = "")]
out[step == 2, `:=`(cause_guess = "analysis", spec_note = paste0(spec_note, "; differs from published by design: unweighted vs weighted"))]
setcolorder(out, c("target_id", "step", "estimate", "se", "n_obs", "n_resp", "spec_note", "cause_guess"))
fwrite(out, "analysis/out/e3_results/rank_034.csv")
print(out[, 1:4], digits = 3)
