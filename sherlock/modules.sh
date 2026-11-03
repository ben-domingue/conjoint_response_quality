# Modules for Sherlock, sourced by run_04.sbatch and before sherlock/setup.R.
# The default `module load R` is R 4.2, too old for current glmmTMB dependencies
# (Deriv, RTMB). Set R_VERSION to the newest from `module spider R` (4.4 or later).
R_VERSION="${R_VERSION:-CHANGE_ME}"
if [ "$R_VERSION" = "CHANGE_ME" ]; then
  echo "Set R_VERSION in sherlock/modules.sh (see: module spider R)" >&2; return 1 2>/dev/null || exit 1
fi
module purge
module load "R/${R_VERSION}"
