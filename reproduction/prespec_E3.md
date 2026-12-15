# E3 prespecification: reproduction of published results

Committed before any article is read for targets and before any estimate is computed. Changes after
this commit are logged at the bottom with a date and reason; nothing above the log is edited.

## Sample

- **Frame.** `analysis/out/e3_frame.csv`, built by `analysis/09_e3_frame.py` from the frozen snapshot
  alone. The unit is a deposit with ledger status `uploaded` (851 deposits).
- **Anchors (6 deposits, ranks 1–6).** These are the provisional list in the plan, chosen by hand for
  their design features. They are reported separately from the random set and never pooled with it.
- **Random set (ranks 7+).** The order is random within design type (seed 20261116), interleaved
  round-robin over the five design types (single_rating, single_choice, multi_rating, multi_choice,
  multi_choice_optout). Any prefix of the list is therefore balanced over design type.
- **Processing order.** Deposits are processed strictly in rank order. A deposit is either
  *included*, *excluded* (with one of the reasons below), or *pending* (article not accessible to us).
  Pending deposits keep their rank; when Ben supplies the article they are processed at that rank. The
  reported random set is the longest prefix with no pending deposits, plus a count of those beyond.
- **Exclusion reasons** (decided from the article alone, before estimation):
  1. no associated publication can be identified (thesis, unpublished data, working paper only is
     *allowed* if it reports targets);
  2. the article reports no numeric estimate with uncertainty for a quantity identifiable from the
     IRW table (results shown only in figures are excluded; we do not digitize figures);
  3. the target needs a variable the IRW table does not carry (a respondent covariate that was not
     kept, a behavioural outcome, a manipulation outside the conjoint);
  4. the deposit's IRW tables cover a different experiment from any reported in the article.
  Survey weights that were not kept are **not** an exclusion; the estimate is computed unweighted and
  the cause is recorded (it is an analysis gap, not a harmonization gap).
- **Stopping.** First pass: the anchors plus random ranks until 20 random deposits are included or
  pending, whichever is reached first, then continue while articles are openly accessible up to rank 60.

## Target per deposit

One published table (article or its supplementary appendix) of point estimates with standard errors
or confidence intervals. The choice rule is fixed: the first numbered table in the article, else in the
appendix, that reports the main conjoint estimates for the full sample on the main outcome. If several
qualify, the one for the first IRW table in alphabetical order. All rows of that table are targets
(attribute levels; baseline rows reported as 0 are skipped). Values are typed in by hand into
`analysis/out/e3_targets.csv` (deposit, table, article reference, article table, row label, mapped
IRW attribute and level, estimate, se or ci, rounding in decimals, estimator, sample notes) before any
estimation for that deposit.

## Estimation

- **Step one (match the original).** Estimand (AMCE, marginal mean, conditional-logit coefficient,
  willingness to pay, OLS on ratings), sample restrictions, baselines, coding, weights and
  uncertainty (respondent-clustered, bootstrap, or model-based) as published. Where the authors' code
  shipped with the deposit, it is read (not executed) to resolve ambiguities.
- **Step two (standardized).** Unweighted AMCE by linear probability with respondent-clustered
  standard errors, or marginal means, where that estimator suits the design.

## Tolerances (from the plan, unchanged)

- **Exact:** |estimate − published| no larger than the rounding of the published value, and standard
  error ratio in [0.95, 1.05].
- **Close:** difference within 0.25 published standard errors, and standard error ratio in [0.8, 1.25].
- **Discrepant:** otherwise. Agreement in statistical significance alone counts for nothing.
- Classes are assigned per estimate and summarized per deposit as the share of estimates in each class.
  When only a confidence interval is published, se = (upper − lower) / (2 × 1.96) unless the article
  states another level.

## Attribution of discrepancies

Each discrepant estimate gets one cause: **harmonization** (rows, levels or coding differ from the
source deposit), **analysis** (sample, weights, baseline or estimator not recoverable from the article),
**source** (the deposit itself does not reproduce the article), or **unresolved**. Harmonization is
established by re-reading the source deposit, not the IRW table.

## Change log

- 2026-11-15. Article identification uses the DOIs cited in the IRW processing-script headers as the
  first source (`analysis/10_e3_lookup.py`); repository metadata linked only 13 of the first 80
  deposits to an article. No change to the sample or the rules.
- 2026-11-15. The hand-typed targets carry attribute-level text (from the article and the IRW table),
  so they are kept in the git-ignored `analysis/private/e3/` rather than `analysis/out/e3_targets.csv`.
  Committed outputs will identify levels by attribute column and level index. Articles are kept
  outside the repository (`~/.cache/conjoint_automated_duplication/articles/`).
- 2026-11-15. Rule clarifications applied after extraction and before any estimation
  (`analysis/12_e3_select.py`). (i) "Full sample" is enforced at the column level: subgroup columns are
  dropped (ranks 41, 43), as are columns that need variables the IRW table does not carry (rank 15,
  columns 2, 3, 5, 6; reason 3 applied per column). (ii) A deposit whose only numeric table is not the
  main conjoint estimates is excluded under reason 2 (rank 20) or, where an unread supplement could
  hold them, kept pending (rank 49). (iii) A deposit with only subgroup tables is excluded under
  reason 2 (rank 28). (iv) The alphabetical tie-break picks among qualifying tables that belong to
  different IRW tables of the same deposit (rank 17: Appendix Table A-5, `bergquist_2020_gnd_energy`).
  (v) Rank 1 stays excluded: its estimates are given only in figures and prose, and the rule requires a
  numbered table.
- 2026-11-15. Typed values are checked against the saved article text by `analysis/11_e3_verify.py`
  (value in the quoted line, or for standard errors and intervals within the next four lines; quoted
  line present in the article). All rows pass.
- 2026-11-15. A fourth decision, **unavailable**: the article or the supplement holding the target
  could be obtained neither automatically nor by Ben. Unavailable deposits are reported as a count and
  do not end the random prefix (they are not pending). Rank 5 (anchor) is unavailable.
- 2026-11-15. Estimates whose published row carries no uncertainty (no se, no interval; e.g. cell
  proportions, or t statistics only) are classed only on the point estimate, `exact_point` or
  `discrepant_point`, and reported separately (`analysis/14_e3_compare.py`). Where only a t statistic is
  printed, se = |estimate / t| is used and the row is classed normally.
- 2026-11-15. Specification discipline for step one: the specification is written from the article,
  its appendix and (read-only) the authors' code before the first run. Any change after a run is logged
  in the script header with its reason; a change made only because a result missed a target is not
  allowed.
- 2026-11-15. Rank 37: the published online appendix could not be obtained; the SSRN version reports the
  same experiment and its appendix has no numeric conjoint table, so the deposit is excluded under
  reason 2 (treating the SSRN appendix as equivalent). Rank 2: both full-sample forced-choice columns of
  Table S9 (weighted Model 1, unweighted Model 2) are targets.
- 2026-11-15 (post hoc, after the first results). The standard-error ratio bands are widened by the
  rounding of the printed standard error (half a unit in its last digit; for an interval-derived standard
  error, the bounds' rounding divided by z). Reason: with published standard errors printed to two
  decimals (e.g. 0.01), a ratio band of 5% is narrower than the rounding, so reproductions that match
  every printed digit were classed discrepant (ranks 6, 12). This was decided after seeing results, so
  both classifications are reported: `class` (rounding-aware) and `class_strict` (as first written).
- 2026-11-15. Third batch of supplied material: ranks 21, 25, 31, 49 excluded; 18, 24, 32, 50, 60
  included. Rank 50: only column (1) is a target (columns 2-4 add controls whose set the supplement does
  not list). Rank 60: the appendix table is an image; the hand transcription was checked against a
  render of the page by a second reader (all seven targets agree).
- 2026-11-15. Rerun on the IRW 724 release (irw_conjoint v5.0 / irw_conjoint_2 v3.0) for the before/after comparison. The rank scripts are otherwise unchanged, with one adaptation for a renamed table. rank_050's table gereke_2023_trust is split into gereke_2023_trust_{us,za,ch}, so the script stacks the three country tables, with respondent ids made distinct across countries, and fits the same model. v4.2 results are archived in `analysis/out_v4.2/` (tag `irw-v4.2-results`).
- 2026-11-15. **Rerun on IRW 724: result.**
  - **Keep-all rebuilds:** the release rebuilds three reproduced tables to keep every respondent, with flag covariates marking the authors' sample: bechard_2024_bond_referendums (rank 15), berntzen_2025_political_violence (rank 41) and becker_2026_housing_text (rank 55). Step 1 reproduces the original analysis, so each of these scripts now applies the flag rule documented in the table's IRW header, and only when the flag column exists, so it is a no-op on v4.2:
    - `cov_duration_sec >= 60 & cov_complete_covariates == 1` (rank 15);
    - `cov_attention_pass == 1` (rank 41);
    - `cov_recaptcha_score >= 0.5 & cov_duration_sec > 120 & cov_attention_pass == 1` (rank 55).
  - **Outcome:** with these filters and the rank_050 stacking, all 1,094 target × step estimates on v5.0 equal the v4.2 estimates (same estimate, SE, n_obs and n_resp), and every class is unchanged (`analysis/out/e3_before_after.csv`).
  - **Without the filters:** 30 estimates in those three ranks change, and rank 15's step-1 class drops from "mostly" to "not reproduced". This shows that the flags are what reproduce the authors' samples.
- 2026-11-15. **Cause labels are now a committed table.**
  - The reviewed cause labels were added to some v4.2 result files after the scripts ran (ranks 18, 19, 23, 26 and 29), so rerunning the scripts did not reproduce them.
  - The labels are now frozen in `analysis/e3/causes.csv` (target_id, step, cause), taken from the v4.2 results, and `15_e3_summary.py` reads them from there.
  - The v5.0 summary is byte-identical to v4.2.
  - Tidying the labels into the four cause categories will be done in that file.
- 2026-11-15. **Cause categories.**
  - `analysis/e3/causes.csv` gains a `category` column, derived mechanically from each reviewed label. A label is assigned every one of {harmonization, analysis, source, unresolved} that it names. A label starting with "rounding" means the source's printed precision, so it is assigned `source`. A non-empty label naming none of the four would be assigned `unresolved`; none occurs.
  - The per-deposit summary reports `cause_categories`.
  - **Step 1, among the not-reproduced and mostly-reproduced deposits:**
    - analysis: ranks 15, 18, 23, 26, 46;
    - source: ranks 6, 32, 48;
    - analysis + source: rank 13;
    - harmonization + analysis: rank 8 (IRW prices; reported to IRW and pending in ben-domingue/irw#3547).
