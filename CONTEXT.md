# Shared context: IRW conjoint data paper

Two directories work on one paper. Both import this file through their `CLAUDE.md`.

- **Code**: `/home/ben/Dropbox/projects/conjoint_response_quality`
  Git repo with a public GitHub remote (ben-domingue/conjoint_response_quality; public since
  2026-12-15, linked from main.tex). Working notes in `notes/*.md` (status and to-do list,
  correspondence, handoffs) are gitignored and stay private; `notes/checks/` scripts are tracked.
  Don't commit anything private (emails, licence correspondence, rulings on authors' data).
  R scripts `01_`–`04_`, `R/common.R`, `README.md` (status, how to run), and
  `PLAN.md` (longer-run analysis plan, to be worked toward step by step).
  This file lives here.
- **Manuscript**: `/home/ben/Dropbox/Apps/Overleaf/conjoint_data`
  Dropbox-synced Overleaf project, not under git: `main.tex`, `refs.bib`, figures
  at the root, tables in `tables/`, working notes in `lit.txt` and `scaling.txt`.
  Every file here syncs to Overleaf and coauthors can see it, so don't put
  scratch files here.

## How outputs flow
- Tables: `results/tables/*.tex` (booktabs, written through the `tex()` helper)
  are copied to `Overleaf/conjoint_data/tables/`. `01_descriptives.R` does the
  copy itself (step 7). Dropbox doesn't follow symlinks, so these have to be real
  copies.
- Figures: PDF only (no PNGs), written through `save_fig()` to `figures/*.pdf`.
  `save_fig()` draws with tikzDevice and compiles with pdflatex, so labels are
  LaTeX (math in `$...$`; escape `%`, `_`, `&`, `#`, or use `tex_escape()`).
  Colours and theme are in `R/common.R` (INK, ACCENT, MUTED, CONTEXT, REF_LINE).
  Axis labels name the parameter (e.g. `$\hat\lambda_t/\hat\lambda_1$`); the
  caption carries the intuition.
  The ones the paper uses are copied to the Overleaf root (`design_panel.pdf`,
  `left_bias_hist.pdf`, `task_order_sensitivity.pdf`, `heterogeneity_scatter.pdf`).
  `left_bias_ranked.pdf` (caterpillar) is kept as an unused alternative.
- Edit generated tables and figures in the repo and copy them again. Edits made
  in Overleaf get overwritten on the next copy.

## Data and versions
- Metadata is pinned to irw_meta v95_0 (1,306 tables; re-pinned 2026-12-14 from v60_0) and rows to irw_conjoint v8_0 + irw_conjoint_2 v8_1, in `R/common.R`. Together these are exactly IRW version 829 (`irw_use_version(829)`); the paper cites that number, not the Redivis tags. Rows come from
  the public Redivis rows endpoint (no token needed).
- Keep analyses cheap: use metadata only unless Ben asks to pull row-level tables.
- Using a table outside the pinned versions requires a deliberate version bump.
  Earlier outputs are archived in `results/archive/v43_0/` (pilot) and `results/archive/v60_0/`.
- `07_paper_numbers.R` prints every number main.tex quotes, for the current or an archived set.
- `meijer_2006_dutch_rail` is out of 02-04: its pooled model does not converge (211 fares).

## Analysis status (details in README.md)
- 01 descriptives, 02 left-profile bias, 03 task-order effects, 04 heterogeneity vs noise.
- 15 eligible tables have no plain `choice`, only judgement questions (choice_fair,
  choice_growth, ...). The first one stands in for `choice` (`primary_choice()` in
  `R/common.R`); any write-up must say so. They carry `flag_named_choice`.
- Eligibility uses the metadata's tasks per respondent for the whole table (the
  >= 3 rule for 03/04). The one table this matters for is
  vossler_2025_farmworker_projects: its median is 1 because of a single-task arm,
  so it is out of 03/04 even though the paired arm we analyze has 9 tasks.
  Mention it if the coverage funnel is described in detail.
- Q1 repeat-task reliability is set aside (only ~16 tables carry `trial_repeat_of`).
  Don't propose it unless Ben raises it.
- The 04 heterogeneity measure mixes differences in attribute weight with differences
  in preferred direction. Say which kind a number reflects.
  `chen_2025_bere_barley_scot` is a boundary fit in that model; don't quote its value.

## Writing
- Paste-ready text (captions, LaTeX snippets, emails) goes in a fenced code
  block, never a `>` blockquote.
