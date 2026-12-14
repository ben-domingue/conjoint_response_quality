# 04c: does 04's heterogeneity estimate (h) recover known values?
# Keeps each table's real design, simulates respondents with known part-worths, and applies
# 04's own functions (attr_scores, fit_mixed). Populations:
#   scale075, scale150  people only strengthen, weaken or reverse the average pattern of an
#                       attribute (04's model is true); multiplier SD 0.75 or 1.5
#   free                every level varies on its own (04's model is too simple)
#   null                everyone identical
# Run from the project root (light: CORES workers, one thread each):
#   CORES=2 REPS=8 nice -n 19 Rscript 04c_bias_check.R
# Writes results/heterogeneity/bias_check.csv, one row per simulated dataset (appended as it goes).
source("R/common.R"); suppressPackageStartupMessages(library(glmmTMB))
s4 <- readLines("04_heterogeneity.R")
eval(parse(text = s4[grep("^attr_scores <-", s4):(grep("^fit_one <-", s4) - 1)]))
CORES <- as.integer(Sys.getenv("CORES", "2")); REPS <- as.integer(Sys.getenv("REPS", "8")); NTAB <- as.integer(Sys.getenv("NTAB", "8"))
MAX_N <- 1500; SEED <- 20261214; OUT <- file.path(RES_DIR, "heterogeneity", "bias_check.csv")
h <- fread(file.path(RES_DIR, "heterogeneity", "per_table.csv"))[n_flags == 0 & !is.na(het) & n_resp >= 500 & n_attr <= 10]
set.seed(SEED); h[, grp := cut(tasks_per_resp, c(0, 4, 6, 9, Inf))]
tabs <- h[, .(table = sample(table, min(.N, ceiling(NTAB / 4)))), by = grp][order(grp), table]

one_table <- function(tab) {
  tf <- tasks_frame(d <- read_conj(tab)); D <- tf$D; t <- tf$t
  attrs <- grep("^attr_", names(d), value = TRUE); attrs <- attrs[order(-nchar(attrs))]
  ao <- vapply(colnames(D), function(cn) attrs[startsWith(cn, attrs)][1], character(1))
  set.seed(SEED); ids <- unique(t$id); if (length(ids) > MAX_N) ids <- sample(ids, MAX_N)
  k <- t$id %in% ids; D <- D[k, ]; pid <- match(t$id[k], ids); N <- length(ids)
  b <- coef(glm(t$y[k] ~ D, family = binomial))[-1]; b[is.na(b)] <- 0; b <- 1.4 * b; a <- 0.07
  for (r in seq_len(REPS)) for (pop in c("scale075", "scale150", "free", "null")) {
    set.seed(SEED + 1000 * r + match(pop, c("scale075", "scale150", "free", "null")))
    fx <- drop(D %*% b); dev <- rep(0, length(fx)); h2 <- 0
    if (grepl("scale", pop)) { w <- if (pop == "scale075") 0.75 else 1.5
      for (j in split(seq_along(ao), ao)) { s <- drop(D[, j, drop = FALSE] %*% b[j]); dev <- dev + w * rnorm(N)[pid] * s; h2 <- h2 + w^2 * mean(s^2) } }
    if (pop == "free") for (j in split(seq_along(ao), ao)) {        # levels including the reference vary equally
      sd_a <- runif(1, 0.3, 1.2); U <- matrix(rnorm(N * (length(j) + 1), 0, sd_a), N); U <- U[, -1, drop = FALSE] - U[, 1]
      Dj <- D[, j, drop = FALSE]; dev <- dev + rowSums(Dj * U[pid, , drop = FALSE]); h2 <- h2 + sd_a^2 * mean(rowSums(Dj^2) + rowSums(Dj)^2) }
    y <- rbinom(length(fx), 1, plogis(a + rnorm(N, 0, 0.3)[pid] + fx + dev)); t0 <- Sys.time()
    res <- tryCatch({ sc <- attr_scores(y, D, ao); f <- fit_mixed(y, pid, sc$S)
      data.table(h = f$het, signal = sqrt(mean((sc$eta - sc$b0)^2)), ok = f$ok, max_sd = sqrt(max(f$sig2[-1]))) },
      error = function(e) data.table(h = NA_real_, signal = NA_real_, ok = FALSE, max_sd = NA_real_))
    fwrite(cbind(data.table(table = tab, N = N, tasks = round(length(y) / N, 1), n_attr = uniqueN(ao), pop = pop, rep = r,
      h_true = sqrt(h2), signal_true = sqrt(mean(fx^2))), res, secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)),
      OUT, append = file.exists(OUT))
  }
}
if (file.exists(OUT)) file.remove(OUT)
print(tabs)
r <- parallel::mclapply(tabs, function(x) tryCatch(one_table(x), error = function(e) message(x, ": ", conditionMessage(e))), mc.cores = CORES, mc.preschedule = FALSE)
