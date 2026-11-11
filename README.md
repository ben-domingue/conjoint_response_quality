# IRW conjoint data paper

Code for a paper introducing the conjoint family of the Item Response Warehouse
(standard: https://itemresponsewarehouse.org/conjoint_standard.html). The
longer-run analysis plan (repeat reliability, position and fatigue effects,
heterogeneity vs noise) is in `PLAN.md`; we are building toward it in steps.

## Status

- `01_descriptives.R`: corpus descriptives from metadata only (no row-level
  pulls). Tabulates data repositories and licenses, journals and years of the
  source papers, sample-size and design distributions, countries, languages,
  domains. Writes `results/descriptives/` and `figures/`.
- `02_left_bias.R`: left-profile bias. Per table, a logit of "chose profile 1"
  on attribute-level differences; the intercept is the bias net of content,
  with respondent-clustered SEs. Pooled with `metafor::rma`, bivariate
  meta-regressions on design features. Currently a 25-table pilot drawn from
  the cached eligible tables (seed in the script); `N_TABLES=all` runs every
  cached eligible table. Writes `results/left_bias/`, `results/tables/left_bias_*.tex`,
  `figures/left_bias_*.pdf`.
- `03_task_order.R`: task-order effects on the same tables (those with recorded
  task order and >= 3 tasks). Per table, a utility index from the pooled logit,
  then per-position sensitivity and left bias, and a linear-trend model giving
  one sensitivity-decay and one left-bias-drift estimate per table; pooled with
  `metafor::rma`. Writes `results/task_order/`, `results/tables/task_order_*.tex`,
  `figures/task_order_*.pdf`.
- `03b_task1_check.R`: robustness of 03's task-1 left bias. Per table in 03's
  analysis set, the gap delta_1 - mean(later delta_t) under six versions (raw
  shares; 03's index model; beta fit jointly; beta re-fit per position; complete
  sequences only, model and raw), pooled with `metafor::rma`. Writes
  `results/task_order/task1_check/` (`per_table.csv`, `pooled.csv`). About 15 min
  on 5 cores; `REFIT=0` re-pools from `per_table.csv`.
- `04_heterogeneity.R`: preference heterogeneity vs noise on the same tables
  (>= 3 tasks). Per table, a mixed logit with respondent random slopes on
  per-attribute utility scores (a full random-slope model on every dummy is not
  identified with ~5 tasks/person), summarized as the across-respondent SD of
  the utility difference over observed pairs; compared with 50 noise-only
  refits on choices simulated from the fixed-effects fit; plus within-respondent
  hold-out IMV of mixed over fixed. Per-table results cached in
  `results/heterogeneity/per_table/*.rds` (skip-if-exists). Writes
  `results/heterogeneity/`, `results/tables/heterogeneity_per_table.tex`,
  `figures/heterogeneity_scatter.pdf` (paper figure; `heterogeneity_vs_null.pdf` only when <= 40 tables).

## How to run

```sh
Rscript 01_descriptives.R          # CROSSREF=0 skips the journal lookup; MIRROR_OVERLEAF=1 copies .tex tables to Overleaf
Rscript 00_inventory.R             # after 01: fetches the eligible tables' rows, inventories them from the data
Rscript 02_left_bias.R             # N_TABLES=all (default) or an integer sample; TABLES=a,b; REFIT=0 rebuilds from cached fits
Rscript 03_task_order.R            # uses the tables 02 fitted; REFIT=0 as above
Rscript 03b_task1_check.R          # after 03; CORES=5, TABLES=a,b, REFIT=0 re-pools
Rscript 04_heterogeneity.R         # N_TABLES=all (default), 2 for the two-table check; N_SIM, WORKERS, REFIT
```

Per-table fits are cached as `.rds` in `results/<analysis>/per_table/` (gitignored);
delete a file to refit that table. The v43_0 pilot outputs are kept in
`results/archive/v43_0/`.

Everything reads from the public Redivis rows endpoint (no token). Versions are
pinned in `R/common.R`; metadata is cached in `data/meta/` (gitignored).
Crossref lookups are cached in `data/meta/crossref.csv`.

## Layout

```
R/common.R                 readers (ported from the IRW site vignette), paths, pinned versions
01_descriptives.R          metadata-only descriptives
02_left_bias.R             left-profile bias, per table + meta-analysis
03_task_order.R            attribute-sensitivity decay and left-bias drift over task position
03b_task1_check.R          robustness checks on the task-1 left bias
04_heterogeneity.R         respondent heterogeneity vs a noise-only benchmark, hold-out IMV
04b_attribute_shares.R     each attribute's share of h^2, from 04's cached variances (no refit)
results/descriptives/      csv tables, provenance.txt
figures/                   pdf (via tikzDevice + pdflatex; see save_fig in R/common.R)
PLAN.md                    full study plan
```
