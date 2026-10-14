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

## How to run

```sh
Rscript 01_descriptives.R          # CROSSREF=0 skips the journal lookup
```

Everything reads from the public Redivis rows endpoint (no token). Versions are
pinned in `R/common.R`; metadata is cached in `data/meta/` (gitignored).
Crossref lookups are cached in `data/meta/crossref.csv`.

## Layout

```
R/common.R                 readers (ported from the IRW site vignette), paths, pinned versions
01_descriptives.R          metadata-only descriptives
results/descriptives/      csv tables, provenance.txt
figures/                   pdf + png
PLAN.md                    full study plan
```
