# 05: PILOT. Full hierarchical mixed logit (Luke Miratrix's memo) against the paper's
# one-multiplier-per-attribute model (04), one table per call.
#   TABLE=<table> MODEL=full|scaled SIM=none|null|scaled|scaledfit|full [REP=1] Rscript 05_full_model.R
# SIM != none keeps the table's design and replaces the choices with simulated ones.
# One random task per respondent is held out to score predictions.
# The draws are large (about 1 GB per fit) and go to DRAWS_DIR; only summaries are kept.
# Heavy: 4 cores for an hour or more per fit. Run on Sherlock (sherlock/README_05.md).
# Writes results/full_model/fits/<table>__<sim>__<model>[__tag].rds (a list of summaries).
suppressPackageStartupMessages({ library(cmdstanr) })
source("R/common.R")
env <- function(k, d) { v <- Sys.getenv(k); if (nzchar(v)) v else d }
TAB <- env("TABLE", "lemi_2020_multiracial_candidates"); MODEL <- env("MODEL", "full"); SIM <- env("SIM", "none")
TAU <- as.numeric(env("TAU_SCALE", "1")); TAG <- env("TAG", ""); SEED <- 20261214
REP <- as.integer(env("REP", "1"))     # replicate number: changes the simulated people and choices only
ITER <- as.integer(env("ITER", "750")); MAX_RESP <- as.integer(env("MAX_RESP", "3000"))
OUT <- env("OUT_DIR", file.path(RES_DIR, "full_model", "fits")); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

# ---- design: full one-hot differences, same usable tasks as tasks_frame()
d <- as.data.table(read_conj(TAB))[!is.na(choice)]
d[, `:=`(n_ = .N, s_ = sum(choice), np_ = uniqueN(profile)), by = .(id, task)]
d <- d[n_ == 2 & s_ == 1 & np_ == 2]; setorder(d, id, task, profile)
set.seed(SEED)
ids <- unique(d$id); if (length(ids) > MAX_RESP) d <- d[id %in% sample(ids, MAX_RESP)]
attrs <- grep("^attr_", names(d), value = TRUE)
for (a in attrs) { x <- as.character(d[[a]]); x[is.na(x) | x == ""] <- "(not shown)"; set(d, j = a, value = x) }
attrs <- attrs[vapply(attrs, function(a) uniqueN(d[[a]]) > 1, logical(1))]
X <- do.call(cbind, lapply(attrs, function(a) {
  lv <- sort(unique(d[[a]])); m <- outer(d[[a]], lv, `==`) * 1; colnames(m) <- paste0(a, "=", lv); m }))
att <- rep(seq_along(attrs), vapply(attrs, function(a) uniqueN(d[[a]]), integer(1)))
f <- seq(1, nrow(d), 2); D <- X[f, ] - X[f + 1, ]
y <- as.integer(d$choice[f]); pid <- match(d$id[f], unique(d$id[f])); N <- max(pid); L <- ncol(D); K <- length(attrs)
Cen <- diag(L); for (k in seq_len(K)) { j <- att == k; Cen[j, j] <- Cen[j, j] - 1 / sum(j) }   # centre within attribute
M <- crossprod(D) / nrow(D)                                                    # second moment of pair differences

pooled <- function(y, D) { b <- coef(glm(y ~ D, family = binomial)); b[is.na(b)] <- 0
                           list(a = b[[1]], b = drop(Cen %*% b[-1])) }
# ---- summaries of a covariance S of person deviations and a mean vector b
summ <- function(S, b) {
  S <- Cen %*% S %*% Cen; b <- drop(Cen %*% b)
  by_k <- t(vapply(seq_len(K), function(k) {
    j <- att == k; Mk <- M[j, j]; Sk <- S[j, j, drop = FALSE]; bk <- b[j]
    tot <- sum(Mk * Sk); q <- drop(bk %*% Mk %*% bk)
    on <- if (q > 1e-12) drop(bk %*% Mk %*% Sk %*% Mk %*% bk) / q else 0       # part along the pooled pattern
    c(h2 = tot, off = max(tot - on, 0), sig2 = q) }, numeric(3)))
  multi <- tabulate(att, K) > 2
  list(v = c(h_all = sqrt(sum(M * S)), h_within = sqrt(sum(by_k[, 1])), signal = sqrt(drop(b %*% M %*% b)),
             off_share = sum(by_k[, 2]) / sum(by_k[, 1]),
             off_share_multi = if (any(multi)) sum(by_k[multi, 2]) / sum(by_k[multi, 1]) else NA),
       h_k = sqrt(by_k[, 1]), off_k = by_k[, 2] / by_k[, 1], sd_l = sqrt(pmax(diag(S), 0)))
}
truth <- NULL
if (SIM != "none") {
  p <- pooled(y, D); set.seed(SEED + 1 + 100 * (REP - 1))
  b <- 1.4 * p$b                                          # subject-specific effects exceed pooled ones
  S0 <- switch(SIM, null = matrix(0, L, L),
    scaled = { S <- matrix(0, L, L); for (k in seq_len(K)) { j <- att == k; S[j, j] <- 1.5^2 * tcrossprod(b[j]) }; S },
    # people who only scale or flip, with the average part-worths and per-attribute
    # heterogeneity that our own model estimated from the real data (needs that fit first)
    scaledfit = { r <- readRDS(file.path(OUT, paste0(TAB, "__none__scaled.rds")))
      stopifnot(identical(r$lev$level, colnames(D)), identical(r$attr$attr, attrs))
      b <- drop(Cen %*% r$lev$beta); S <- matrix(0, L, L)
      for (k in seq_len(K)) { j <- att == k; S[j, j] <- r$attr$h[k]^2 / drop(b[j] %*% M[j, j] %*% b[j]) * tcrossprod(b[j]) }; S },
    full = { s <- runif(L, 0.3, 1.2); Cen %*% diag(s^2) %*% Cen })
  e <- eigen(S0, symmetric = TRUE); R <- e$vectors %*% diag(sqrt(pmax(e$values, 0)))
  if (SIM == "null") b <- p$b
  U <- matrix(rnorm(N * L), N) %*% t(R)
  y <- rbinom(length(y), 1, plogis(p$a + rnorm(N, 0, 0.3)[pid] + drop(D %*% b) + rowSums(D * U[pid, ])))
  truth <- summ(S0, b)
}
set.seed(SEED + 2)
hold <- vapply(split(seq_along(y), pid), function(i) if (length(i) > 2) i[sample.int(length(i), 1)] else NA_integer_, integer(1))
hold <- hold[!is.na(hold)]; tr <- setdiff(seq_along(y), hold)
dat <- list(N = N, T = length(tr), L = L, K = K, att = att, id = pid[tr], D = D[tr, ], y = y[tr],
            Th = length(hold), idh = pid[hold], Dh = D[hold, ], yh = y[hold],
            tau_scale = TAU, eta_lkj = 2, omega_scale = 3)
# PRECOMPILED=1 (Sherlock): use the binary sherlock/setup_05.R built, so array tasks never compile at once
src <- file.path("stan", paste0(MODEL, "_mixed_logit.stan"))
mod <- if (env("PRECOMPILED", "0") == "1") cmdstan_model(exe_file = sub("[.]stan$", "", src)) else cmdstan_model(src)
p <- pooled(y[tr], D[tr, ])
t0 <- Sys.time()
fit <- mod$sample(dat, chains = 4, parallel_chains = 4, iter_warmup = ITER, iter_sampling = ITER, seed = SEED, refresh = 50,
                  adapt_delta = 0.85, output_dir = env("DRAWS_DIR", tempdir()), init = function() list(alpha = 0, beta = p$b + rnorm(L, 0, .05), tau = runif(L, .2, .6),
                  omega = as.array(runif(K, .3, 1)), sd_pos = .2))
mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
dg <- fit$diagnostic_summary(quiet = TRUE)
plain <- function(v) { m <- fit$draws(v, format = "matrix"); matrix(as.numeric(m), nrow(m)) }   # drop the draws class
B <- plain("beta")
if (MODEL == "full") {
  Tau <- plain("tau"); Lc <- plain("Lc")
  Sfun <- function(s) { A <- diag(as.numeric(Tau[s, ])) %*% matrix(as.numeric(Lc[s, ]), L); tcrossprod(A) }
} else {
  Om <- plain("omega")
  Sfun <- function(s) { S <- matrix(0, L, L); for (k in seq_len(K)) { j <- att == k; S[j, j] <- Om[s, k]^2 * tcrossprod(as.numeric(B[s, j])) }; S }
}
ss <- lapply(seq_len(nrow(B)), function(s) summ(Sfun(s), as.numeric(B[s, ])))
V <- t(vapply(ss, `[[`, numeric(5), "v"))
nch <- 4; rh <- function(x) posterior::rhat(matrix(x, ncol = nch)); es <- function(x) posterior::ess_bulk(matrix(x, ncol = nch))
key <- fit$summary(c("alpha", "sd_pos", if (MODEL == "full") "tau" else "omega"), "rhat", "ess_bulk")
ph <- colMeans(plain("ph"))
p0 <- plogis(p$a + drop(D[hold, ] %*% p$b)); ll <- function(q) mean(log(ifelse(y[hold] == 1, q, 1 - q)))
out <- list(table = TAB, model = MODEL, sim = SIM, tau_scale = TAU, N = N, T = length(y), L = L, K = K, minutes = mins,
  v = data.table(stat = colnames(V), med = apply(V, 2, median), lo = apply(V, 2, quantile, .025, na.rm = TRUE), hi = apply(V, 2, quantile, .975, na.rm = TRUE),
                 rhat = apply(V, 2, rh), ess = apply(V, 2, es), truth = if (is.null(truth)) NA_real_ else truth$v),
  attr = data.table(attr = attrs, levels = tabulate(att, K), h = apply(sapply(ss, `[[`, "h_k"), 1, median), off = apply(sapply(ss, `[[`, "off_k"), 1, median),
                    h_true = if (is.null(truth)) NA_real_ else truth$h_k, off_true = if (is.null(truth)) NA_real_ else truth$off_k),
  lev = data.table(level = colnames(D), beta = apply(B %*% Cen, 2, median), sd = apply(sapply(ss, `[[`, "sd_l"), 1, median),
                   tau_raw = if (MODEL == "full") apply(Tau, 2, median) else NA_real_, sd_true = if (is.null(truth)) NA_real_ else truth$sd_l),
  divergent = sum(dg$num_divergent), treedepth = sum(dg$num_max_treedepth), ebfmi = min(dg$ebfmi),
  max_rhat = max(key$rhat, na.rm = TRUE), min_ess = min(key$ess_bulk, na.rm = TRUE),
  heldout = c(pooled = ll(p0), model = ll(ph), n = length(hold)), ph = ph, p0 = p0, yh = y[hold])
saveRDS(out, file.path(OUT, paste0(TAB, "__", SIM, "__", MODEL, if (nzchar(TAG)) paste0("__", TAG), ".rds")))
cat("DONE", TAB, SIM, MODEL, round(mins, 1), "min\n"); print(out$v); print(out$attr)
cat("divergent", out$divergent, "treedepth", out$treedepth, "max_rhat", out$max_rhat, "min_ess", out$min_ess, "\n"); print(out$heldout)
