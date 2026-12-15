## E3 rank 010 -- zhu_2023_corruption_competence; target: Table 3 (Zhu & Yang 2023, PSRM)
##
## STEP-ONE SPECIFICATION (from the article p.887 and the authors' tradeoff_analysis.do, l.32-50,
## read only, before any run)
##   Design    : between-subject 2x2x2 vignette, one vignette per respondent (5,527 rows).
##   Outcome   : choice_demotion (1 = supports demoting the official).
##   Cells     : the 8 proportions are cell means of demotion (no SE printed; point targets).
##   Diffs     : column diff = competent - incompetent within integrity x level; row diff =
##               honest - corrupt within competence x level.  Authors: `reg demotion i.QK if
##               QK==a|QK==b, r` = two-cell OLS, HC1 robust SE (estimatr se_type="HC1").
##   Sample    : full sample, no restriction; no weights; no clustering (one row per respondent).
##   Cell means are reported with their HC1 SE from a cell-dummy regression (not compared; the
##   published row has no SE).
## STEP TWO (standardized): unweighted LPM with all three attributes entered together and fully
##   interacted (the only LPM that identifies the published cell-conditional contrasts), SE
##   clustered by respondent (CR1; one row per respondent so this is HC1 up to df); cells and
##   contrasts as linear combinations of the saturated model.  A pooled main-effects AMCE would
##   estimate a different quantity from these conditional contrasts, so it is not used.
## CHANGE LOG (after first run): none.
suppressMessages({library(data.table); library(estimatr)})
d <- fread("~/.cache/conjoint_automated_duplication/raw/zhu_2023_corruption_competence.csv.gz",
           na.strings = c("NA", ""))
d[, cell := paste(attr_integrity, attr_competence, attr_government_level, sep = ";")]
tg <- fread("analysis/private/e3/targets_final.csv", colClasses = "character", na.strings = NULL)
tg <- tg[startsWith(target_id, "010-")]
# saturated model (no intercept, one mean per cell)
sat1 <- lm_robust(choice_demotion ~ 0 + cell, data = d, se_type = "HC1")
sat2 <- lm_robust(choice_demotion ~ 0 + cell, data = d, clusters = id, se_type = "stata")
lc <- function(m, w) { b <- coef(m); V <- vcov(m); nm <- paste0("cell", names(w))
  c(sum(w * b[nm]), sqrt(drop(t(w) %*% V[nm, nm] %*% w))) }
# parse condition from sample_notes for diffs
cond <- function(note) {
  x <- regmatches(note, regexpr("within [^;]+", note)); x <- sub("within ", "", x)
  parts <- trimws(strsplit(x, ",")[[1]]); kv <- strsplit(parts, "=")
  setNames(sapply(kv, `[`, 2), sapply(kv, `[`, 1)) }
rows <- list()
for (i in seq_len(nrow(tg))) {
  r <- tg[i]
  if (grepl(";", r$irw_attr)) {                       # cell proportion
    lv <- strsplit(r$irw_level, ";")[[1]]; at <- strsplit(r$irw_attr, ";")[[1]]
    key <- paste(lv[match(c("attr_integrity", "attr_competence", "attr_government_level"), at)], collapse = ";")
    w <- setNames(1, key); s1 <- lc(sat1, w); s2 <- lc(sat2, w); n <- sum(d$cell == key)
    note1 <- "cell mean of demotion (HC1 se, not published)"
  } else {
    cc <- cond(r$sample_notes)
    lev <- c(attr_integrity = cc["attr_integrity"], attr_competence = cc["competence"],
             attr_government_level = cc["attr_government_level"])
    names(lev) <- c("attr_integrity", "attr_competence", "attr_government_level")
    if (r$irw_attr == "attr_competence") { hi <- lev; lo <- lev
      hi["attr_competence"] <- "competent (good performance)"; lo["attr_competence"] <- "incompetent (bad performance)"
    } else { hi <- lev; lo <- lev; hi["attr_integrity"] <- "honest"; lo["attr_integrity"] <- "corrupt" }
    kh <- paste(hi, collapse = ";"); kl <- paste(lo, collapse = ";")
    sub <- d[cell %in% c(kh, kl)]; sub[, x := as.integer(cell == kh)]
    m <- lm_robust(choice_demotion ~ x, data = sub, se_type = "HC1")
    s1 <- c(coef(m)["x"], m$std.error["x"]); n <- nrow(sub)
    s2 <- lc(sat2, setNames(c(1, -1), c(kh, kl)))
    note1 <- "two-cell OLS difference, HC1 robust (authors' do file)"
  }
  rows[[length(rows) + 1]] <- data.table(target_id = r$target_id, step = 1, estimate = s1[1], se = s1[2],
    n_obs = n, n_resp = n, spec_note = note1, cause_guess = "")
  rows[[length(rows) + 1]] <- data.table(target_id = r$target_id, step = 2, estimate = s2[1], se = s2[2],
    n_obs = nrow(d), n_resp = nrow(d), spec_note = "saturated LPM, CR1 cluster id, linear combination", cause_guess = "")
}
out <- rbindlist(rows)
fwrite(out, "analysis/out/e3_results/rank_010.csv")
print(out[, .(target_id, step, round(estimate, 4), round(se, 4), n_obs)])
