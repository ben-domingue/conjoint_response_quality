#!/bin/bash
#SBATCH --job-name=conj_ten
#SBATCH --partition=normal
#SBATCH --array=1-20
#SBATCH --cpus-per-task=4
#SBATCH --mem=24G
#SBATCH --time=16:00:00
#SBATCH --output=sherlock/logs/ten_%a.out
#SBATCH --error=sherlock/logs/ten_%a.err
#
# 05_full_model.R on ten more tables (sherlock/tables_05_ten.txt), up to 1,000 respondents each.
# The tables were chosen on design alone, before any full-model fit: forced choice, recorded
# profile order, >= 8 tasks, >= 400 respondents, >= 3 attributes with 3+ levels, <= 40 levels,
# no aliasing, a usable 04 fit; then one per deposit, spread over topics.
#   1-10   Luke's full model on the real data
#   11-20  our one-multiplier model on the real data, then the full model on two data sets
#          simulated from it. Nobody in those reorders levels, so they give the person-D
#          share the full model reports when the truth is zero, for that table's design.
# The full model mixed slowly in the lemi pilot (ESS 14-72 at 750), so it gets 2,000 iterations.
# Finished fits are skipped, so a task can be resubmitted once the cause of a failure is known.

set -uo pipefail
set +u; source sherlock/modules.sh; set -u
i=${SLURM_ARRAY_TASK_ID}
export TABLE="$(sed -n "$(( (i - 1) % 10 + 1 ))p" sherlock/tables_05_ten.txt)"
export TAU_SCALE=1 MAX_RESP="${MAX_RESP:-1000}" PRECOMPILED="${PRECOMPILED:-1}" OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1
[ -f sherlock/cmdstan_path.txt ] && export CMDSTAN="$(cat sherlock/cmdstan_path.txt)"
OUT=${OUT_DIR:-results/full_model/fits}
fail=0
run() {   # sim model rep tag iterations
  local f="$OUT/${TABLE}__$1__$2${4:+__$4}.rds"
  [ -s "$f" ] && { echo "have $f"; return; }
  echo "start $TABLE sim=$1 model=$2 $4 $(date '+%F %T')"
  export DRAWS_DIR="$L_SCRATCH_JOB/$1_$2_$3"; mkdir -p "$DRAWS_DIR"
  SIM=$1 MODEL=$2 REP=$3 TAG=$4 ITER=$5 Rscript 05_full_model.R
  [ -s "$f" ] || { echo "FAILED $f"; fail=1; }
  rm -rf "$DRAWS_DIR"                       # 2-3 GB per fit, summaries already saved
}
FULL=${ITER_FULL:-2000}; SCALED=${ITER_SCALED:-1000}
if [ "$i" -le 10 ]; then
  run none full 1 "" "$FULL"
else
  run none scaled 1 "" "$SCALED"
  if [ "$fail" -eq 0 ]; then run scaledfit full 1 rep1 "$FULL"; run scaledfit full 2 rep2 "$FULL"; fi
fi
echo "done at $(date), fail=$fail"
exit $fail
