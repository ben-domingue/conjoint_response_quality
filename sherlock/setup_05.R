# One-time setup for 05 (Stan). Run on a compute node, after `source sherlock/modules.sh`.
# Sherlock has no cmdstan or stan module (checked 2026-12-14), so CmdStan is built in
# $GROUP_HOME/software/cmdstan (about 1.2 GB); its path is saved in sherlock/cmdstan_path.txt.
if (!nzchar(Sys.getenv("SLURM_JOB_ID"))) stop("run this on a compute node: sh_dev -c 4 -m 8GB -t 01:00:00")
lib <- Sys.getenv("R_LIBS_USER"); dir.create(lib, recursive = TRUE, showWarnings = FALSE); .libPaths(c(lib, .libPaths()))
need <- setdiff(c("cmdstanr", "posterior", "data.table", "curl", "R.utils"), rownames(installed.packages()))
if (length(need)) install.packages(need, lib = lib, repos = c("https://stan-dev.r-universe.dev", "https://cloud.r-project.org"), Ncpus = 4)
# Sherlock's modules set CXX to a generic name (c++), which Stan's makefiles don't recognise as gcc.
cat("CXX was:", Sys.getenv("CXX", "(unset)"), "| CC was:", Sys.getenv("CC", "(unset)"), "\n")
Sys.setenv(CXX = "g++", CC = "gcc")
system("which g++ gcc; g++ --version | head -1")
library(cmdstanr)
check_cmdstan_toolchain()
dir <- file.path(Sys.getenv("GROUP_HOME"), "software", "cmdstan"); dir.create(dir, recursive = TRUE, showWarnings = FALSE)
built <- function() Filter(function(p) file.exists(file.path(p, "bin", "stansummary")), list.files(dir, "^cmdstan-[0-9.]+$", full.names = TRUE))
if (!length(built())) install_cmdstan(dir = dir, cores = 4, overwrite = TRUE)   # overwrite: clears a half-built copy
if (!length(built())) stop("CmdStan did not build; see the messages above")
set_cmdstan_path(tail(built(), 1)); writeLines(cmdstan_path(), "sherlock/cmdstan_path.txt")
# No -march=native: the array runs on mixed CPU generations.
for (m in c("full", "scaled")) cmdstan_model(file.path("stan", paste0(m, "_mixed_logit.stan")), force_recompile = TRUE)
ok <- file.exists(file.path("stan", c("full_mixed_logit", "scaled_mixed_logit")))
cat(R.version.string, "| CmdStan", cmdstan_version(), "| models compiled:", all(ok), "\n")
