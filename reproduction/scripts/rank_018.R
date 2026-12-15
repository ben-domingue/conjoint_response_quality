## E3 rank 018 -- Wrona, Gajderowicz & Jakubowski 2025 EJTE, Table 3 (MNL coef.; RPL mean and SD)
## IRW table: wrona_2025_teacher_jobs. Deposit (doi:10.58132/43ILCE, danebadawcze.uw.edu.pl): data and a
## codebook only, no authors' code; the codebook has no value labels for BENEFITS / CONDITIONS.
##
## CODE MAPPING (settled from the deposit before any run): the article's example choice card (Table 2:
## option 1 = 20 h classes, 4 h extracurricular, 2 h admin, influence on setting working hours,
## supervisor Yes, private medical care, 3500 PLN; option 2 = 19/1/1 h, reading room, No, cinema/theatre
## tickets, 4500 PLN) is design choice set 61 of Data_Teachers.tab, with conditions = 5 / 3,
## benefits = 5 / 2, supervisor = 1 / 0. This agrees with the Table 1 order with 0 = baseline:
##   conditions 0 none, 1 laptop, 2 subject lab, 3 reading rooms, 4 lockable shared rooms, 5 influence on hours;
##   benefits   0 none, 1 public transport, 2 cinema/theatre, 3 integration trips, 4 sports pass, 5 medical care.
## Codes 1 and 4 are not on the card and follow the Table 1 order.
##
## OPT-OUT: the deposit's third alternative (altnr 3, all attributes blank) is dropped in IRW, where
## choice = 0 on both job profiles when the opt-out was chosen. It is rebuilt here: one extra row per
## (id, task), chosen iff neither job profile was chosen, attributes set to 0, and an opt-out
## alternative-specific constant (ASC). The article does not report or mention an ASC; including one is
## the standard specification for an unlabelled opt-out (decided before any run; the ASC is not a target).
##
## STEP-ONE SPECIFICATION (written from the article before any run):
##  - Sample: all IRW choice sets (1,799 sets, 225 respondent keys; article: 1,798 sets, 224 teachers;
##    IRW splits one deposit userid that holds two people, and has one set more than the article).
##  - MNL: conditional logit over the 3 alternatives, utility = b'x + ASC_optout * optout, x = compulsory
##    class hours, extracurricular hours, administrative hours (linear, hours per week), 5 working-condition
##    dummies, supervisor dummy, 5 fringe-benefit dummies, monthly net salary (linear, PLN). survival::clogit
##    stratified by choice set; model-based SEs (inverse Hessian). Software in the article not stated.
##  - RPL (NOT RUN in this pass; held for the machine coordinator's approval): panel mixed logit
##    (logitr), the 14 non-salary attribute coefficients independent normal, salary fixed, ASC fixed;
##    50 Halton draws per respondent (Stata mixlogit default; the deposit's Stata display formats
##    suggest Stata; draws not stated in the article), panel over IRW id, 10 multistarts; model-based SEs.
##    SD targets compared as |SD|. Set RUN_RPL=1 to run it.
##  - Step 2: skipped (conditional / mixed logit targets); no step-2 rows, as for rank 23.
## CHANGES AFTER FIRST RUN: none.
## ANNOTATION after first run and 14_e3_compare.py (no specification change): MNL log-likelihood is -1845 vs
##  the published -613.4 for 1,798 sets (null LL with 3 alternatives = -1975), and all coefficients and
##  SEs are about 0.7-0.8 of the published ones: the published model differs in sample or structure
##  (opt-out coding / ASC / data used), which the article does not document. cause_guess = analysis for
##  the MNL rows (the close row included); RPL rows stay unresolved until run.
suppressMessages({library(data.table); library(survival)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/wrona_2025_teacher_jobs.csv.gz", na.strings = c("NA", ""))
num <- function(x) as.numeric(sub("^([0-9.]+).*$", "\\1", x))
d[, `:=`(classes = num(attr_class_hours), extra = num(attr_extracurricular_hours), admin = num(attr_admin_hours),
         sup = as.integer(attr_class_supervisor == "Yes"), wage = num(attr_salary), optout = 0L)]
stopifnot(!anyNA(d[, .(classes, extra, admin, wage)]), all(d$attr_class_supervisor %in% c("Yes", "No")))
for (k in 1:5) { d[, paste0("cond", k) := as.integer(attr_working_conditions == k)]
                 d[, paste0("ben", k) := as.integer(attr_fringe_benefits == k)] }
chk <- d[, .(n = .N, s = sum(choice)), .(id, task)]; stopifnot(all(chk$n == 2), all(chk$s <= 1))
xv <- c("classes", "extra", "admin", paste0("cond", 1:5), "sup", paste0("ben", 1:5), "wage")
oo <- chk[, .(id, task, profile = 3L, choice = as.integer(s == 0), optout = 1L)]
for (v in xv) oo[, (v) := 0]
L <- rbind(d[, c("id", "task", "profile", "choice", "optout", xv), with = FALSE], oo, use.names = TRUE)
setorder(L, id, task, profile); L[, set := .GRP, .(id, task)]
cat("sets:", uniqueN(L$set), " resp:", uniqueN(L$id), " opt-out share:", round(mean(oo$choice), 3), "\n")
fm <- as.formula(paste("choice ~", paste(c(xv, "optout"), collapse = " + "), "+ strata(set)"))
m <- clogit(fm, data = L)
cat("MNL logLik:", m$loglik[2], "\n")
## target order in Table 3 rows: classes, extracurricular, admin, cond1-5, supervisor, ben1-5, wage
rows <- c("classes", "extra", "admin", paste0("cond", 1:5), "sup", paste0("ben", 1:5), "wage")
mnl_ids <- sprintf("018-%03d", c(seq(1, 42, 3), 43)); rpl_m_ids <- sprintf("018-%03d", c(seq(2, 42, 3), 44))
rpl_s_ids <- sprintf("018-%03d", seq(3, 42, 3))
out <- data.table(target_id = mnl_ids, step = 1, estimate = coef(m)[rows], se = sqrt(diag(vcov(m)))[rows],
                  n_obs = uniqueN(L$set), n_resp = uniqueN(L$id),
                  spec_note = "MNL clogit, opt-out rebuilt (attrs 0 + ASC), linear hours and wage, model-based SE",
                  cause_guess = "analysis")
out[, spec_note := paste0(spec_note, "; LL ", round(m$loglik[2], 1), " vs published -613.4")]
if (Sys.getenv("RUN_RPL") == "1") {
  stop("RPL run requires the coordinator's approval; not implemented in this pass")
} else {
  blank <- function(ids) data.table(target_id = ids, step = 1, estimate = NA_real_, se = NA_real_,
                                    n_obs = uniqueN(L$set), n_resp = uniqueN(L$id),
                                    spec_note = "RPL not run: mixed-logit fit held pending machine-coordinator approval (memory rule)",
                                    cause_guess = "unresolved")
  out <- rbind(out, blank(rpl_m_ids), blank(rpl_s_ids))
}
setorder(out, target_id)
print(out[, .(target_id, estimate = signif(estimate, 4), se = signif(se, 4))])
fwrite(out, "analysis/out/e3_results/rank_018.csv")
