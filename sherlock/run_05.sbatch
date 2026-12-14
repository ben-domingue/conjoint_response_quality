#!/bin/bash
#SBATCH --job-name=conj_full
#SBATCH --partition=normal
#SBATCH --array=1-18
#SBATCH --cpus-per-task=4
#SBATCH --mem=16G
#SBATCH --time=12:00:00
#SBATCH --output=sherlock/logs/full_%a.out
#SBATCH --error=sherlock/logs/full_%a.err
#
# 05_full_model.R, one fit per array task: line i of sherlock/jobs_05.txt
# (table, simulated population, model, prior scale for tau, tag; x = no tag).
# Lines 1-10 are the simulation checks, 11-18 the three real tables.
# 19-24: lemi people who only scale or flip, matched to the real data (needs line 12 done);
# three replicates (sixth column), each fitted with both models.
# Draws (about 1 GB per fit) go to node-local $L_SCRATCH_JOB, which Slurm clears when the
# job ends. The summaries are a few KB each and go to results/full_model/fits in this repo.

set -euo pipefail
set +u; source sherlock/modules.sh; set -u
read -r TABLE SIM MODEL TAU_SCALE TAG REP < <(sed -n "${SLURM_ARRAY_TASK_ID}p" sherlock/jobs_05.txt)
[ "$TAG" = x ] && TAG=""
export TABLE SIM MODEL TAU_SCALE TAG REP="${REP:-1}" PRECOMPILED=1 OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1
export CMDSTAN="$(cat sherlock/cmdstan_path.txt)"          # written by setup_05.R
export DRAWS_DIR="$L_SCRATCH_JOB"
df -h "$L_SCRATCH" | tail -1
echo "task ${SLURM_ARRAY_TASK_ID}: $TABLE sim=$SIM model=$MODEL tau=$TAU_SCALE on $(hostname) at $(date)"
Rscript 05_full_model.R
echo "done at $(date)"
