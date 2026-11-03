# One-time setup on Sherlock: install the packages 04_heterogeneity.R needs into
# the user library. Run on a compute node, not a login node (glmmTMB compiles TMB):
#   sh_dev -c 4 -m 8GB          # or: srun -p normal -c 4 --mem=8G --pty bash
#   source sherlock/modules.sh  # same R module as run_04.sbatch (not the default R 4.2)
#   Rscript sherlock/setup.R

lib <- Sys.getenv("R_LIBS_USER")
dir.create(lib, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(lib, .libPaths()))
pkgs <- c("data.table", "curl", "ggplot2", "scales", "metafor", "glmmTMB",
          "future", "furrr", "sandwich", "knitr", "patchwork", "jsonlite",
          "R.utils")      # fread() needs R.utils to read the .csv.gz row cache
need <- setdiff(pkgs, rownames(installed.packages()))
if (length(need)) install.packages(need, lib = lib, repos = "https://cloud.r-project.org", Ncpus = 4)

# Smoke test: a small glmmTMB fit.
suppressPackageStartupMessages({ library(glmmTMB); library(data.table) })
set.seed(1)
d <- data.frame(id = factor(rep(1:50, each = 6)), x = rnorm(300))
d$y <- rbinom(300, 1, plogis(0.5 * d$x + rnorm(50)[d$id]))
m <- glmmTMB(y ~ x + (1 | id), family = binomial, data = d)
cat(R.version.string, "| glmmTMB", as.character(packageVersion("glmmTMB")),
    "| converged:", m$fit$convergence == 0, "\n")
