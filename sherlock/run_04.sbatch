#!/bin/bash
#SBATCH --job-name=conj_het
#SBATCH --partition=normal
#SBATCH --array=1-596%50
#SBATCH --cpus-per-task=4
#SBATCH --mem=8G
#SBATCH --time=01:00:00
#SBATCH --output=sherlock/logs/het_%a.out
#SBATCH --error=sherlock/logs/het_%a.err
#
# 04_heterogeneity.R, one table per array task. Submit from the repo root:
#   mkdir -p sherlock/logs && sbatch sherlock/run_04.sbatch
# Task i fits line i of sherlock/tables_04.txt and writes
# results/heterogeneity/per_table/<table>.rds (skipped if it already exists).
# FIT_ONLY=1: tasks never touch the shared outputs; build those locally with
# REFIT=0 after copying the .rds files back (see sherlock/README.md).
#
# %50 caps concurrent tasks; raise or lower to suit the queue. A task that hits
# the time limit can just be resubmitted: finished tables are skipped.
#   sbatch --array=17,203 sherlock/run_04.sbatch      # rerun specific tasks

set -euo pipefail
set +u; source sherlock/modules.sh; set -u    # same R module as setup.R (Lmod trips on set -u)

TABLE=$(sed -n "${SLURM_ARRAY_TASK_ID}p" sherlock/tables_04.txt)
echo "task ${SLURM_ARRAY_TASK_ID}: ${TABLE} on $(hostname) at $(date)"

TABLES="${TABLE}" FIT_ONLY=1 WORKERS="${SLURM_CPUS_PER_TASK}" \
  Rscript 04_heterogeneity.R

echo "done at $(date)"
