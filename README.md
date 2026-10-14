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

## How to run

```sh
Rscript 01_descriptives.R          # CROSSREF=0 skips the journal lookup
Rscript 02_left_bias.R             # N_TABLES=25 (default) or all
```

Everything reads from the public Redivis rows endpoint (no token). Versions are
pinned in `R/common.R`; metadata is cached in `data/meta/` (gitignored).
Crossref lookups are cached in `data/meta/crossref.csv`.

## Layout

```
R/common.R                 readers (ported from the IRW site vignette), paths, pinned versions
01_descriptives.R          metadata-only descriptives
02_left_bias.R             left-profile bias, per table + meta-analysis
results/descriptives/      csv tables, provenance.txt
figures/                   pdf + png
PLAN.md                    full study plan
```
