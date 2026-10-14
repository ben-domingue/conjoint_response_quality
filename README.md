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

## How to run

```sh
Rscript 01_descriptives.R          # CROSSREF=0 skips the journal lookup
Rscript 02_left_bias.R             # N_TABLES=25 (default) or all
Rscript 03_task_order.R            # uses the tables 02 fitted
```

Everything reads from the public Redivis rows endpoint (no token). Versions are
pinned in `R/common.R`; metadata is cached in `data/meta/` (gitignored).
Crossref lookups are cached in `data/meta/crossref.csv`.

## Layout

```
R/common.R                 readers (ported from the IRW site vignette), paths, pinned versions
01_descriptives.R          metadata-only descriptives
02_left_bias.R             left-profile bias, per table + meta-analysis
03_task_order.R            attribute-sensitivity decay and left-bias drift over task position
results/descriptives/      csv tables, provenance.txt
figures/                   pdf + png
PLAN.md                    full study plan
```
