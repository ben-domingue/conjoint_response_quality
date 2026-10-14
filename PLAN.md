# Plan: conjoint response quality, corpus-level study (Phase 0 first)

Saved 2026-10-11. On execution, copy this file to `~/Dropbox/projects/conjoint_response_quality/PLAN.md` so it travels with the project.

## How this differs from the conjoint vignette (datapages/irw#330)

The vignette asks one question: how much do attributes, then individual preferences, predict held-out choices, compared with person ability in IRT tables. It answers with two IMV numbers per table plus the HHY replication, as a public site page with a widget. Ben ruled on 2026-10-08 that fatigue and left-pull were out of the vignette's scope (possible separate position-effects audit). This study is that audit plus two more questions:

- **Q1 reliability on the repeated task**: entirely new. ~15 tables with `trial_repeat_of`, content-matched repeats, IRR/τ per table, meta-analysis, comparison with Clayton et al.
- **Q2 position and fatigue**: new in R and pooled. Left bias by task with clustered SEs, scale-decay λ_t model, direction-change comparison, attribute-row-position effects. (The Python demo had only a crude left share and per-task IMV, never ported.)
- **Q3 heterogeneity vs noise**: the only overlap. The vignette's person-preference IMV (ridge MAP deviations, tuned λ, within-respondent task hold-out) is re-done here with a mixed logit that estimates random-slope variances, which enables what the vignette cannot: σ vs a noise-only benchmark of simulated refits, a baseline-invariant spread of person utilities, and predicted vs observed IRR on Q1 tables. The Q3 IMV should land near the vignette's 0.03 median; report that agreement as a check, not a finding.

Reused from the vignette: login-free readers, row cache, pair difference coding, IMV helpers. Different in kind: repeat reliability, fatigue/position models, noise benchmark, and a research write-up rather than a site page.

## Context

Ben wants the IRW's first corpus-level study of conjoint *responses* (reliability on repeated tasks, left-profile bias, fatigue, heterogeneity vs noise), not attribute effects. This session is read-only toward the IRW: no uploads, no commits to IRW repos. The brief has hard stops at Checkpoint A (after the inventory) and Checkpoint B (after Phase 3 on two tables). This plan covers the full project shape but only Phase 0 runs before Checkpoint A.

## What exploration established (verified 2026-10-10)

- **Corpus**: `irw_list_tables(source="conj")` returns 849 tables (shards `irw_conjoint` v4.2 + `irw_conjoint_2` v1.0), 17M rows total, median 12.9k rows/table. `irw_metadata(source="conj")` returns 849 rows with design columns already joined: `n_respondents, n_tasks, n_profiles, n_attributes, outcomes, n_optout_tasks, country, display_language, label_language, restrictions, level_weights, restrictions_note, attr_order, survey_weight, presentation, task_source, profile_source`.
  - n_profiles: 1→149, 2→676, 3→18, 4→4, 6→1, 9→1. Has `choice`: 691 (627 of them 2-profile). n_tasks median 5 (max 120). attr_order: respondent 232, task 26, fixed 194, unknown 397. survey_weight kept 171. presentation: grid 370, text 159, image 18, unknown 302.
- **Repeated task**: neither design CSV has a repeat column; `trial_repeat_of` (task number of the original, NA elsewhere; standard page `irw_site/conjoint_standard.qmd:24`, validator rule J8 in `src/irw_validate/conjoint.py:208`) is present in ~15 tables per script grep: aanesen_2021_cold_water_coral, aspide_2025_debt_austerity, barnett_2024_journal_choice, binningsbo_2025_party_platforms, cho_2026_asian_coethnic/_panethnic, diessner_2026_welfare_deservingness, elmendorf_2024_housing_platforms, finseraas_2026_muslim_candidates, horiuchi_2024_f35, inouye_2026_sympathies_2023/_2025, miller_2024_news_selection, miller_2024_scandal_candidates, schick_2026_hazard_adaptation, zhou_2026_zainichi_hiring_s1/_s2. Some are not clean reliability repeats (aanesen: cards re-shown after a discussion; miller_news: different format; barnett: repeats task 2/3). Must be confirmed from the data, not the grep. jurado_2022_brexit_* have ~95 accidental repeats each (unmarked, per Ben's 10-08 ruling) — note, don't use.
- **Design records**: `src/data/conjoint/design_tables.csv` (806 rows in the checked-out branch; live metadata has 849) and `design_outcomes.csv` (per table × outcome: `type, question, opt_out, scale_min/max`). README at `src/data/conjoint/README.md` defines every column. `profile_source`/`task_source` = recorded vs inferred-from-row-order: inferred position is meaningless for left bias.
- **Known defects**: `joo_2026_descriptive_rep` outcomes misaligned with profiles (wrong-now, in v4.2) → exclude everywhere, log in data_issues.md. kodapanakkal_2020_* show 73–80% profile-1 choices (unflagged, worth noting).
- **Reusable code** (`~/irw-wt/conjoint-vignette/vignettes/conjoint_compute.R`, site repo worktree — read only, copy functions out):
  - `rows_url()/read_rows()/read_conj()`: login-free CSV reads via `https://redivis.com/api/v1/tables/datapages.<dataset>.<table>/rows?format=csv`, 429 backoff, gz cache. Its cache `vignettes/conjoint_data/fits/rows/` already holds **624 of the 849 current-version tables** (603 v4_2 + 21 conjoint_2 v1_0; 323 MB total).
  - `tasks_frame()`: wide → pair difference matrix D = X(profile 1) − X(profile 2), y = chose profile 1, keeps tasks with exactly 2 rows and exactly one chosen. Intercept = left bias.
  - `imv()/w_of()/mean_ll()` and within-respondent task folds (`fold = task position %% min(5, ntask)`).
  - Python twin in `oneoff/conjoint-scouting/demo/scripts/analyze.py` already computes left share with clustered SE and per-task IMV (reference for sanity checks only).
- **Toolchain**: R 4.6.1; irw 1.3.1.9000, metafor 5.2.1, glmmTMB 1.1.14, lme4, imv 0.3, furrr/future, sandwich, data.table, arrow, quarto CLI. `projoint` NOT installed (optional step; would need install — ask before). 20 cores, 30 GB RAM; keep `nice`, workers ≤ 8 for glmmTMB.
- **Credentials**: `irw_fetch`/`irw_info` need `~/.redivis_api_token` (read-only token). The rows-URL path needs nothing. The brief says ask before any credential use → question below.

## Working directory

`~/Dropbox/projects/conjoint_response_quality/` (sibling project, per the house rule that research that may become a paper gets its own repo, not `irw/oneoff/`). `git init` locally; **no GitHub remote unless Ben asks**. Layout:

```
conjoint_response_quality/
  README.md            what prompted it, status, how to rerun
  R/common.R           readers, cache, tasks_frame, imv helpers (ported from vignette, credited)
  00_inventory.R  -> inventory.csv
  01_reliability_compute.R -> results/q1_*.csv
  02_position_fatigue_compute.R -> results/q2_*.csv
  03_heterogeneity_compute.R -> results/q3_*.csv
  data/rows/           per-table csv.gz cache (gitignored)
  results/             per-table csvs (skip-if-exists)
  report.qmd, decisions.md, data_issues.md
```

## Phase 0: `00_inventory.R` → `inventory.csv` (then STOP, Checkpoint A)

1. Pin versions: `irw_conjoint:v4_2`, `irw_conjoint_2:v1_0`, `irw_meta:v41_0`; record fetch date.
2. Metadata: `irw_metadata(source="conj")` (849 rows) joined with `design_outcomes` (read login-free from `irw_meta` `conj_outcomes`, as the vignette does; fall back to `src/data/conjoint/design_outcomes.csv`) and `conj_biblio` for citations. Log tables missing a design row to data_issues.md.
3. Rows: for every table, read via the chosen access path (question 1) into `data/rows/<shard>__<table>.csv.gz`. Seed the cache by copying the 624 matching files from the vignette cache (same versions, same URL format) so only ~225 tables are fetched. Expected total < 1 GB; the 5 GB stop is not reached.
4. Per-table facts computed from the data (not metadata): N respondents; tasks per respondent min/median/max; profiles per task (mode, and whether constant); n attributes and levels per attribute (`attr_*` distinct values, counting `(not shown)` separately); outcomes present; `choice` forced vs opt-out (per task: exactly one 1 vs any zero-chosen tasks; compare against design `opt_out`); `trial_repeat_of` present + n respondents with a repeat + whether repeat profiles match originals by content (and whether swapped); `attrpos_*` present (and how many attributes); `cov_survey_weight` present; standard violations (two chosen in a forced task, blank attr cells, duplicate id×task×profile rows).
5. Design-record columns carried through: restrictions, level_weights, attr_order, survey_weight, presentation, country, display_language, task_source, profile_source.
6. Classification:
   - Q1: `trial_repeat_of` present AND repeats verified identical by content (report separately those with a column but non-identical bundles).
   - Q2: forced choice (`choice` present, no opt-out tasks after excluding structural NA), n_profiles ≥ 2, `profile_source == "recorded"` (position inferred from row order cannot measure left bias — recorded as a plan decision; tables with inferred position listed separately). Attribute-order sub-part additionally needs `attrpos_*`.
   - Q3: forced choice, 2 profiles (paired difference model; 3+ profile tables noted but deferred — scope question for Ben), median tasks ≥ 3, and N·tasks large enough (report threshold used, e.g. ≥ 200 respondents).
   - Everything: exclude `joo_2026_descriptive_rep`.
7. Write `inventory.csv`, start `decisions.md` and `data_issues.md`, and a short Checkpoint A report: eligible counts per question, the Q1 list with repeat design per table, surprises (repeat tables that aren't reliability repeats, opt-out mismatches between data and design records, standard violations), and whether Q1 counts support a meta-regression (likely ~10–15 tables → bivariate associations only).

Parallelism: `future::plan(multisession, workers = 8)` + `furrr::future_map` over tables with skip-if-exists per-table RDS in `results/inventory/`.

## Phases 1–3 (only after Ben approves Checkpoint A; summarized so the approach is visible)

- **Phase 1 (Q1)**: match repeat to original by sorted attribute bundle, not profile index; flag swap; agreement = same bundle chosen (opt-out designs: full response incl. neither, reported separately). IRR + respondent bootstrap CI (B = 2000), τ, flag IRR ≤ 0.5. `metafor::rma` on logit(IRR) or raw proportion with binomial SEs; bivariate meta-regressions on n_attributes, n_tasks, n_profiles, presentation, country. Forest plot. Compare to Clayton et al. 0.73–0.81 (labelled comparison values). `projoint` cross-check only if Ben OKs installing it.
- **Phase 2 (Q2)**: per table, `tasks_frame()` → P(choose 1) − 0.5 overall and by task with `sandwich::vcovCL(cluster = id)`; scale-decay logit via `glm` with task-specific λ_t fitted by nonlinear ML (or equivalently interact D·β̂ index... no: fit jointly with `optim`/`nlminb` on P = logit⁻¹(δ_t + λ_t·Dβ), λ₁ = 1) with respondent-cluster bootstrap CIs; slope of log λ_t on t; comparison model with task-specific β (direction change) via LRT/AIC on held-out; attrpos interaction model (effect × row position, summarized per row moved down). Pool with `rma`; spaghetti plot of λ_t. Weighted sensitivity where `cov_survey_weight` exists.
- **Phase 3 (Q3)**: subsample ≤ 3000 respondents (seed 20261010 recorded); `glmmTMB` logit on D with random slopes `diag` by id; fall back to attribute-grouped difference scores on non-convergence (logged); baseline-invariant summary = SD across persons of predicted utility differences over observed pairs; 50 noise-only simulated refits from the fixed-effects fit on the real design; within-respondent task hold-out folds + `imv::imv.binary` (or `irw_imv`) fixed vs random slopes; predicted vs observed IRR on Q1 tables. **Run on 2 tables (e.g. hainmueller_2014_immigrant for size; one Q1 table such as elmendorf_2024_housing_platforms) → Checkpoint B.**
- **Report**: `report.qmd` with `echo: false`, one section per Q, eligible-studies table with citations from `conj_biblio`, Limitations, reproducibility footer (`sessionInfo()`, versions, table list + fetch date). Rendered locally with quarto; not published anywhere.

## Verification

- `00_inventory.R` reruns idempotently (cache hits, no refetch) and `nrow(inventory.csv) == 849`.
- Spot-check 3 tables against `irw_info` output (variable lists) and against design records (opt_out, n_tasks, n_profiles agree, disagreements logged).
- For each claimed Q1 table, print one respondent's original + repeat profiles side by side to confirm content matching works and swap detection is right.
- hainmueller_2014_immigrant: left-bias and pair logit reproduce the vignette's cached numbers for that table (same `tasks_frame` logic).

## Decisions from Ben (2026-10-10)

1. **Data access: login-free rows URLs.** No credential use at all. Port `rows_url()/read_rows()/read_conj()` from the vignette into `R/common.R`; copy the 624 matching cached files from `~/irw-wt/conjoint-vignette/vignettes/conjoint_data/fits/rows/` into `data/rows/`; fetch the remaining ~225 tables tokenless (429 backoff kept). `irw_metadata(source="conj")` also needs the token, so metadata is read the same way: `read_rows("irw_meta:v41_0", "conj_metadata" / "conj_outcomes" / "conj_biblio")`. The `irw` package is not loaded by any script. `irw_info` is not used; variable lists come from the fetched CSV headers.
2. **Location: `~/Dropbox/projects/conjoint_response_quality/`** with `git init`; no GitHub remote unless asked.
