# Robustness of 03's task-1 left bias: is the excess preference for the first
# profile at task 1 an artifact of the utility index?
#
# For each table in 03's analysis set (no flags), the left-bias gap
#   delta_1 - mean(delta_2..T)   (logit; respondent-clustered SE)
# under six versions:
#   raw          share choosing profile 1 at each position (no model; attributes are randomized)
#   plugin       03's model: y ~ 0 + pos + pos:s, s from the pooled beta (reproduces 03)
#   joint        y ~ 0 + pos + D: beta estimated jointly with delta_t, common across positions
#   bypos        y ~ 0 + pos + pos:D: beta re-estimated at every position
#   complete     plugin model on respondents who saw every position
#   complete_raw raw shares on those respondents
# Gaps are pooled per version with metafor::rma (REML). Gaps with non-finite or
# very large SEs (complete separation in bypos) are set aside before pooling.
#
# Run from the project root:  Rscript 03b_task1_check.R
#   TABLES=a,b   run only these tables (no pooling; prints per-table results)
#   CORES=5      parallel workers (default 5)
#   REFIT=0      re-pool from results/task_order/task1_check/per_table.csv
# Full run (475 tables): about 75 CPU-minutes, about 15 minutes on 5 cores.
# Needs 03's outputs (results/task_order/per_table.csv) for the analysis set.

source("R/common.R")
suppressPackageStartupMessages({ library(sandwich); library(metafor) })

OUT   <- file.path(RES_DIR, "task_order", "task1_check"); dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
REFIT <- Sys.getenv("REFIT", "1") == "1"
CORES <- as.integer(Sys.getenv("CORES", "5"))
SUBSET <- Sys.getenv("TABLES", "")
MIN_TASKS_FIT <- 20                       # as in 03: positions with fewer tasks are not estimated

tabs <- if (nzchar(SUBSET)) strsplit(SUBSET, ",")[[1]] else
  fread(file.path(RES_DIR, "task_order", "per_table.csv"))[n_flags == 0, table]

gap <- function(cf, V, nm) {              # delta_1 - mean(later deltas), clustered SE
  k <- length(nm); w <- c(1, rep(-1 / (k - 1), k - 1))
  data.table(p1 = plogis(cf[nm[1]]), p_later = mean(plogis(cf[nm[-1]])),
             gap = sum(w * cf[nm]), gap_se = sqrt(drop(t(w) %*% V[nm, nm] %*% w)))
}
fit_pos <- function(f, data) {
  m  <- glm(f, family = binomial, data = data)
  cf <- coef(m); V <- vcovCL(m, cluster = data$id)
  nm <- grep("^fp[0-9]+$", names(cf), value = TRUE)
  gap(cf, V, nm[order(as.integer(sub("fp", "", nm)))])
}
fit_one <- function(tab) {
  t0 <- Sys.time()
  tf <- tasks_frame(read_conj(tab)); t <- tf$t; D <- tf$D
  t[, pos := frank(task, ties.method = "dense"), by = id]   # position in the sequence shown
  b <- coef(glm(t$y ~ D, family = binomial))[-1]; keep <- !is.na(b)
  D <- D[, keep, drop = FALSE]; colnames(D) <- dn <- paste0("D", seq_len(ncol(D)))
  t[, s := drop(D %*% b[keep])]
  np  <- t[, .N, by = pos][N >= MIN_TASKS_FIT, pos]
  sel <- t$pos %in% np
  tp  <- cbind(t[sel], as.data.table(D[sel, , drop = FALSE])); tp[, fp := factor(pos)]
  comp_ids <- tp[, .(k = uniqueN(pos)), by = id][k == length(np), id]
  tc <- tp[id %in% comp_ids]
  r <- list(
    raw          = fit_pos(y ~ 0 + fp, tp),
    plugin       = fit_pos(y ~ 0 + fp + fp:s, tp),
    joint        = fit_pos(reformulate(c("0", "fp", dn), "y"), tp),
    bypos        = fit_pos(reformulate(c("0", "fp", paste0("fp:", dn)), "y"), tp),
    complete     = fit_pos(y ~ 0 + fp + fp:s, tc),
    complete_raw = fit_pos(y ~ 0 + fp, tc))
  rbindlist(r, idcol = "model")[, `:=`(
    table = tab, n_resp = uniqueN(tp$id), n_complete = length(comp_ids), n_pos = length(np),
    n_dummies = ncol(D), secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs"))))][]
}

f_pt <- file.path(OUT, if (nzchar(SUBSET)) "per_table_subset.csv" else "per_table.csv")
if (REFIT) {
  message(length(tabs), " tables on ", CORES, " cores")
  res <- rbindlist(parallel::mclapply(tabs, mc.cores = CORES, mc.preschedule = FALSE, FUN = function(tab)
    tryCatch(fit_one(tab), error = function(e) data.table(table = tab, model = "error", note = conditionMessage(e)))),
    fill = TRUE)
  setcolorder(res, c("table", "model"))
  fwrite(res, f_pt)
} else res <- fread(f_pt)
if (nzchar(SUBSET)) { print(res, nrows = 100); quit(save = "no") }

message(uniqueN(res[model == "error", table]), " tables errored")
d <- res[model != "error"]
d[, bad := !is.finite(gap) | !is.finite(gap_se) | gap_se <= 0 | abs(gap) > 5 | gap_se > 2]
print(d[, .(set_aside = sum(bad)), by = model])

pool1 <- function(x) {
  m <- rma(yi = x$gap, sei = x$gap_se, method = "REML", control = list(stepadj = 0.5, maxiter = 1000))
  data.table(model = x$model[1], k = nrow(x), gap = coef(m), ci_lo = m$ci.lb, ci_hi = m$ci.ub, tau = sqrt(m$tau2),
             med_p1 = median(x$p1), med_p_later = median(x$p_later), share_pos = mean(x$gap > 0),
             share_sig_pos = mean(x$gap / x$gap_se > 1.96), share_sig_neg = mean(x$gap / x$gap_se < -1.96))
}
pooled <- rbindlist(lapply(split(d[bad == FALSE], by = "model"), pool1))
fwrite(pooled, file.path(OUT, "pooled.csv"))
print(pooled[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)])

pl <- d[model == "plugin"]
w  <- dcast(d[bad == FALSE], table ~ model, value.var = "gap")
message(sum(pl$n_complete < pl$n_resp), " tables have incomplete sequences; median share complete among them ",
        round(pl[n_complete < n_resp, median(n_complete / n_resp)], 3),
        "; cor(plugin, complete) = ", round(cor(w$plugin, w$complete, use = "c"), 2),
        "; cor(plugin, bypos) = ", round(cor(w$plugin, w$bypos, use = "c"), 2))

write_provenance(OUT, min_tasks_fit = MIN_TASKS_FIT, tables = tabs)
message("done: ", OUT)
