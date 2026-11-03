# Running 04 (heterogeneity) on Sherlock

04 fits each table independently and caches it as
`results/heterogeneity/per_table/<table>.rds`, so it runs as a Slurm array
with one table per task. Only the fitting happens on Sherlock; the summary
CSVs, flags, `.tex` table and figures are built locally from the `.rds` files.

Files here:
- `tables_04.txt`: the 596 tables eligible for 04 (irw_meta v60_0), one per line.
- `setup.R`: one-time package install plus a glmmTMB smoke test.
- `run_04.sbatch`: the array job.

## 1. Copy the project over (from your machine)

Only the code, the result files 04 reads, and the pinned row cache are needed
(about 175 MB of rows: `irw_conjoint_v4_2` and `irw_conjoint_2_v2_0`).

```sh
SH=<sunetid>@login.sherlock.stanford.edu:conjoint_response_quality
rsync -av --exclude data/ --exclude .git/ ~/Dropbox/projects/conjoint_response_quality/ $SH/
rsync -av --rsync-path="mkdir -p conjoint_response_quality/data/rows && rsync" \
  --include 'irw_conjoint_v4_2__*' --include 'irw_conjoint_2_v2_0__*' --exclude '*' \
  ~/Dropbox/projects/conjoint_response_quality/data/rows/ $SH/data/rows/
```

Sherlock's rsync (3.1.2) won't create the missing `data/rows` folder itself, hence
the `--rsync-path` prefix. Each login asks for Duo; an SSH `ControlMaster` entry in
`~/.ssh/config` (with `ControlPersist 8h`) lets later commands reuse the first login.

The first command also copies any tables already fitted locally
(`results/heterogeneity/per_table/*.rds`), which the array then skips.

## 2. One-time setup (on Sherlock, on a compute node)

```sh
cd ~/conjoint_response_quality
sh_dev -c 4 -m 8GB
module spider R               # pick the newest version, 4.4 or later
# set R_VERSION in sherlock/modules.sh to that version, then:
source sherlock/modules.sh
Rscript sherlock/setup.R      # ends with a line reporting glmmTMB converged: TRUE
```

The default `module load R` is R 4.2, which is too old: current CRAN versions of
glmmTMB's dependencies (Deriv, RTMB) won't install on it. `modules.sh` is sourced by
both setup and `run_04.sbatch`, so the two use the same R.

## 3. Test on two tables, then submit

```sh
mkdir -p sherlock/logs
sbatch --array=1-2 sherlock/run_04.sbatch
# check sherlock/logs/het_1.out and het_2.out, and that two .rds files appeared
sbatch sherlock/run_04.sbatch                     # all 596 (finished ones are skipped)
squeue -u $USER                                   # progress
ls results/heterogeneity/per_table | wc -l        # tables done
```

Failed tasks: `grep -l failed sherlock/logs/*.out` or `sacct -j <jobid> --state=FAILED,TIMEOUT`.
Resubmit with `sbatch --array=<ids> sherlock/run_04.sbatch`.

## 4. Bring the fits back and build the outputs (on your machine)

```sh
rsync -av $SH/results/heterogeneity/per_table/ \
  ~/Dropbox/projects/conjoint_response_quality/results/heterogeneity/per_table/
cd ~/Dropbox/projects/conjoint_response_quality
REFIT=0 Rscript 04_heterogeneity.R
```

This writes `per_table.csv`, the flags, `corpus_summary.csv`, the summary `.tex`
table and the figures, and reports any table without a fit.

Note: Sherlock's R version may differ from the local one, which can move glmmTMB
estimates in the last decimal places. Each fit records its R and glmmTMB versions
and host in the `.rds` (`env`); the 32 tables fitted locally on 2026-11-03 predate this
field.
