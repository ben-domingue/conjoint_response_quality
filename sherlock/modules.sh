# Modules for Sherlock, sourced by run_04.sbatch and before sherlock/setup.R.
# The default `module load R` is R 4.2, too old for current glmmTMB dependencies
# (Deriv, RTMB). 4.6.1 matches the local R used for the other analyses.
R_VERSION="${R_VERSION:-4.6.1}"
if [ "$R_VERSION" = "CHANGE_ME" ]; then
  echo "Set R_VERSION in sherlock/modules.sh (see: module spider R)" >&2; return 1 2>/dev/null || exit 1
fi
module purge
module load "R/${R_VERSION}"
module load cmake        # nloptr (needed by lme4 -> glmmTMB) builds NLopt with CMake
