# Summarize the Sherlock fits of 05_full_model.R on the ten tables (job 55856655).
# Cheap: reads only the .rds summaries in results/full_model/fits/. Missing fits give NA,
# so this can be rerun as more come back from Sherlock.
#   Rscript notes/checks/full_model_ten_summary.R
suppressPackageStartupMessages(library(data.table))
FITS <- "results/full_model/fits"
tabs <- c(readLines("sherlock/tables_05_ten.txt"), "lemi_2020_multiracial_candidates")   # last one: the earlier pilot
get <- function(t, tag) { f <- file.path(FITS, paste0(t, "__", tag, ".rds")); if (file.exists(f)) readRDS(f) }
st <- function(r, s, q = "med") if (is.null(r)) NA_real_ else r$v[stat == s][[q]]
bad <- function(r) !is.null(r) && (r$max_rhat > 1.05 || r$min_ess < 100)

rows <- lapply(tabs, function(t) {
  fr <- get(t, "none__full"); sc <- get(t, "none__scaled")
  r1 <- get(t, "scaledfit__full__rep1"); r2 <- get(t, "scaledfit__full__rep2")
  fits <- list(full = fr, scaled = sc, rep1 = r1, rep2 = r2)
  # paired held-out comparison: same held-out task per respondent in both real-data fits
  dll <- dse <- NA_real_
  if (!is.null(fr) && !is.null(sc) && identical(fr$yh, sc$yh)) {
    l <- function(r) log(ifelse(r$yh == 1, r$ph, 1 - r$ph)); d <- l(fr) - l(sc)
    dll <- mean(d); dse <- sd(d) / sqrt(length(d))
  }
  rep_hi <- suppressWarnings(max(st(r1, "off_share_multi", "hi"), st(r2, "off_share_multi", "hi"), na.rm = TRUE))
  data.table(
    table = t, N = if (!is.null(fr)) fr$N else if (!is.null(sc)) sc$N else NA_integer_,
    fits_in = sum(!vapply(fits, is.null, TRUE)),
    D_real = st(fr, "off_share_multi"), D_real_lo = st(fr, "off_share_multi", "lo"), D_real_hi = st(fr, "off_share_multi", "hi"),
    D_rep1 = st(r1, "off_share_multi"), D_rep1_hi = st(r1, "off_share_multi", "hi"),
    D_rep2 = st(r2, "off_share_multi"), D_rep2_hi = st(r2, "off_share_multi", "hi"),
    D_clear = if (is.finite(rep_hi) && !is.na(st(fr, "off_share_multi", "lo"))) st(fr, "off_share_multi", "lo") > rep_hi else NA,
    h_full = st(fr, "h_all"), h_scaled = st(sc, "h_all"),
    signal_full = st(fr, "signal"), signal_scaled = st(sc, "signal"),
    ll_pooled = if (!is.null(fr)) fr$heldout[["pooled"]] else NA_real_,
    ll_full = if (!is.null(fr)) fr$heldout[["model"]] else NA_real_,
    ll_scaled = if (!is.null(sc)) sc$heldout[["model"]] else NA_real_,
    dll_full_minus_scaled = dll, dll_se = dse,
    max_rhat = suppressWarnings(max(vapply(fits, function(r) if (is.null(r)) NA_real_ else r$max_rhat, 0), na.rm = TRUE)),
    min_ess = suppressWarnings(min(vapply(fits, function(r) if (is.null(r)) NA_real_ else r$min_ess, 0), na.rm = TRUE)),
    divergent = sum(vapply(fits, function(r) if (is.null(r)) 0 else r$divergent, 0)),
    minutes = round(sum(vapply(fits, function(r) if (is.null(r)) 0 else r$minutes, 0))),
    poor_diag = paste(names(fits)[vapply(fits, bad, TRUE)], collapse = ","))
})
out <- rbindlist(rows); for (v in c("max_rhat", "min_ess")) set(out, which(!is.finite(out[[v]])), v, NA_real_)
dir.create("results/full_model", showWarnings = FALSE)
fwrite(out, "results/full_model/ten_summary.csv")
num <- names(out)[vapply(out, is.double, TRUE)]
f <- function(m, lo = NULL, hi = NULL) ifelse(is.na(m), "-", if (is.null(lo)) sprintf("%.2f", m) else sprintf("%.2f [%.2f,%.2f]", m, lo, hi))
show <- out[, .(table = substr(table, 1, 30), fits = fits_in, D_real = f(D_real, D_real_lo, D_real_hi),
                D_rep1 = f(D_rep1), D_rep2 = f(D_rep2), D_clear, h = paste(f(h_full), f(h_scaled), sep = "/"),
                ll = paste(f(ll_pooled), f(ll_full), f(ll_scaled), sep = "/"),
                dll = ifelse(is.na(dll_full_minus_scaled), "-", sprintf("%+.3f (%.3f)", dll_full_minus_scaled, dll_se)),
                rhat = f(max_rhat), ess = round(min_ess), poor_diag)]
options(width = 200); print(show)
cat("h = h_all full/scaled; ll = held-out log-lik pooled/full/scaled.")
cat("\nD_* = person-D share (off_share_multi), full model; rep1/rep2 = same model on data simulated with no person D.",
    "\nD_clear = real 2.5% limit above both reps' 97.5% limits. dll = mean held-out log-lik, full minus scaled (paired).",
    "\npoor_diag lists fits with max_rhat > 1.05 or min_ess < 100.\n")
