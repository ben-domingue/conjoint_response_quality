# Reproduction of published estimates (paper Appendix B)

Copied from a separate, AI-run project on the same data (orchestra `conjoint_automated_duplication`, E3).
- `prespec_E3.md`: the plan, fixed before any target was read or estimate computed, with its dated change log.
- `scripts/rank_NNN.R`: one script per deposit (step 1: the published specification; step 2: unweighted
  LPM with respondent-clustered SEs). They read each IRW table from a local CSV; edit the path at the top.
- `scripts/14_e3_compare.py`, `15_e3_summary.py`: tolerance classes and per-deposit summary;
  `scripts/causes.csv`: the reviewed cause of each discrepancy.
- The published values typed from the articles (`targets_final.csv`) are not included: they quote article text.

To rerun on the pinned tables: `data/repro_v95/` (git-ignored) holds the tables fetched by `data/repro_v95/fetch.R`
from the versions in `R/common.R`, the scripts with paths pointed there, and the targets. On irw_conjoint v8_0 /
irw_conjoint_2 v8_1 all 1,094 estimates equal those from the original run (irw_conjoint v5.0 / irw_conjoint_2 v3.0).
`08_reproduction.R` writes `results/reproduction/` and `results/tables/reproduction.tex`.
