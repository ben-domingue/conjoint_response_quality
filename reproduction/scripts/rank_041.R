# E3 rank 041 -- Berntzen, Cappelen, Mason & Midtbo 2026, Public Opinion Quarterly, Appendix Table A1
# (Overall column only; 6 targets). Table: berntzen_2025_political_violence.
#
# STEP-ONE SPECIFICATION (from the SI and the authors' mind_the_gap_replication.R, read only, before any run)
#  - Estimand: cell mean of the 1-7 justifiability rating for each party-condition x severity cell
#    (2 x 3 factorial vignette, one vignette per respondent).
#  - SE = sd / sqrt(N) within cell; the published 95% CI is mean +/- qt(0.975, N-1) * SE
#    (replication script, block "A1"). We report SE = sd/sqrt(N); the comparison script derives the
#    published SE from the CI with z = 1.96 (difference from the t quantile ~0.4% at N ~ 250).
#  - Sample: whole IRW table (= attentive partisans, n = 1,521, as in the article). Unweighted
#    ("Analyses are unweighted"; cov_survey_weight not used).
#  - Mapping: article "Outparty" (victims are the opposing party) = IRW "own party attendees beat
#    disruptors of the opposing party"; "Inparty" = "opposing party attendees beat disruptors of the
#    respondent's own party"; "No Party" = "(not shown)".
# STEP TWO: skipped. The targets are descriptive cell means, not AMCEs; the standardized
#    main-effects AMCE regression does not estimate them (a saturated cell-mean OLS with HC2/CR2 SEs
#    would reproduce step one identically, so it adds nothing).
# CHANGES AFTER FIRST RUN: none.
suppressMessages(library(data.table))
d <- fread("~/.cache/conjoint_automated_duplication/raw/berntzen_2025_political_violence.csv.gz", na.strings = c("NA", ""))
# v5.0 ADAPTATION (IRW 724 keep-all rebuild; logged in plan/prespec_E3.md): restrict to the authors' sample with the
# flag documented in the IRW header. No-op on v4.2, where the flag column does not exist.
if ("cov_attention_pass" %in% names(d)) d <- d[cov_attention_pass %in% 1]
pc <- c("(not shown)", "own party attendees beat disruptors of the opposing party",
        "opposing party attendees beat disruptors of the respondent's own party")
sv <- c("mild: the disruptors shout and scream", "severe: the disruptors physically block the entrance to the venue")
cells <- CJ(p = 1:3, s = 1:2, sorted = FALSE)[order(p, s)]
res <- rbindlist(lapply(seq_len(nrow(cells)), function(i) {
  x <- d[attr_party_condition == pc[cells$p[i]] & attr_disruption_severity == sv[cells$s[i]], rating]
  data.table(target_id = sprintf("041-%03d", i), step = 1L, estimate = mean(x), se = sd(x) / sqrt(length(x)),
             n_obs = length(x), n_resp = length(x), spec_note = "cell mean; se = sd/sqrt(N) (t-based CI in source)", cause_guess = "")
}))
fwrite(res, "analysis/out/e3_results/rank_041.csv")
print(res)
