#!/bin/bash
#SBATCH --job-name=conj_het2
#SBATCH --partition=normal
#SBATCH --array=1-13
#SBATCH --cpus-per-task=4
#SBATCH --mem=8G
#SBATCH --time=04:00:00
#SBATCH --output=sherlock/logs/het2_%a.out
#SBATCH --error=sherlock/logs/het2_%a.err
#
# 04 for the 91 tables that are new or changed in irw_conjoint v8_0 / irw_conjoint_2 v8_1
# (sherlock/tables_04_update.txt). The other 565 tables' inputs are identical, so their
# earlier fits stand. Most fits take a few minutes, so each array task runs seven in turn.
# Fits go to results/heterogeneity/per_table_update/, apart from the earlier ones, because
# a changed table's old fit would otherwise be skipped as done. Resubmitting is safe:
# finished tables are skipped.
#   mkdir -p sherlock/logs && sbatch --array=1 sherlock/run_04_update.sbatch    # test
#   sbatch --array=2-13 sherlock/run_04_update.sbatch                           # the rest

set -uo pipefail
set +u; source sherlock/modules.sh; set -u
export PT_DIR=results/heterogeneity/per_table_update FIT_ONLY=1 WORKERS="${SLURM_CPUS_PER_TASK}" OMP_NUM_THREADS=1
fail=0
for TABLE in $(awk -v k="${SLURM_ARRAY_TASK_ID}" '(NR - 1) % 13 + 1 == k' sherlock/tables_04_update.txt); do
  echo "start ${TABLE} $(date '+%F %T')"
  TABLES="${TABLE}" Rscript 04_heterogeneity.R
  # the script exits 0 even when a fit errors, so check for the saved fit itself
  [ -s "${PT_DIR}/${TABLE}.rds" ] || { echo "FAILED ${TABLE}"; fail=1; }
done
echo "done at $(date), fail=${fail}"
exit ${fail}
