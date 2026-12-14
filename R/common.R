# Shared helpers: login-free reads of IRW tables from Redivis, and paths.
#
# rows_url()/read_rows() are ported from the IRW site's conjoint vignette
# (irw_site, vignettes/conjoint_compute.R): the public rows endpoint needs no
# token; a 429 triggers exponential backoff; results are cached as csv.gz.

suppressPackageStartupMessages({
  library(data.table)
  library(curl)
})

# Pinned versions. Bump deliberately; a version change should re-run everything.
# Re-pinned 2026-11-03 to the then-current release (was irw_meta:v43_0, 973 tables,
# with irw_conjoint_2:v1_0; that pilot's outputs are in results/archive/v43_0/).
# Same day, moved v59_0 -> v60_0 (IRW PR #3393: n_tasks = lower median of tasks per
# respondent, new max_task; carlesi task_source "unknown") and irw_conjoint_2
# v1_8 -> v2_0 (carlesi task renumbered 1-9 within respondent).
META_VERSION  <- "irw_meta:v95_0"          # 1,306 conjoint tables; re-pinned 2026-12-14 from v60_0
# Rows moved to v8_1/v8_0 on 2026-12-14 (14 new tables; unanswered tasks restored, irw#3681).
CONJ_VERSIONS <- c("irw_conjoint_2:v8_1", "irw_conjoint:v8_0")  # row-level shards (not used by descriptives)

PROJ      <- normalizePath(".", mustWork = TRUE)
META_DIR  <- file.path(PROJ, "data", "meta")     # cached metadata tables (gitignored)
ROWS_DIR  <- file.path(PROJ, "data", "rows")     # cached row-level tables (gitignored)
RES_DIR   <- file.path(PROJ, "results")
FIG_DIR   <- file.path(PROJ, "figures")
for (d in c(META_DIR, ROWS_DIR, RES_DIR, FIG_DIR)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

rows_url <- function(dataset, table, vars = NULL) {
  paste0("https://redivis.com/api/v1/tables/datapages.", dataset, ".", table,
         "/rows?format=csv",
         if (length(vars)) paste0("&selectedVariables=", paste(vars, collapse = ",")))
}

# Read one table as a data.table. cache_dir = NULL disables caching.
read_rows <- function(dataset, table, vars = NULL, cache_dir = ROWS_DIR, missing_ok = FALSE) {
  f <- if (!is.null(cache_dir))
    file.path(cache_dir, paste0(gsub("[^A-Za-z0-9_]", "_", dataset), "__", table, ".csv.gz"))
  if (!is.null(f) && file.exists(f)) return(fread(f))
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp))
  r <- NULL
  for (k in 0:5) {
    h <- curl::new_handle()
    r <- tryCatch(curl::curl_fetch_disk(rows_url(dataset, table, vars), tmp, handle = h),
                  error = function(e) NULL)
    if (!is.null(r) && r$status_code == 200) break
    if (!is.null(r) && r$status_code == 404 && missing_ok) return(NULL)
    if (!is.null(r) && r$status_code != 429) stop("HTTP ", r$status_code, " for ", table)
    Sys.sleep(3 * 2^k)
  }
  if (is.null(r) || r$status_code != 200) stop("fetch failed for ", table)
  d <- fread(tmp)
  if (!is.null(f)) fwrite(d, f)
  d
}

# The three conjoint metadata tables from the pinned irw_meta version.
read_conj_meta <- function(name = c("conj_metadata", "conj_biblio", "conj_outcomes")) {
  name <- match.arg(name)
  read_rows(META_VERSION, name, cache_dir = META_DIR)
}

# A row-level conjoint table from whichever shard holds it.
read_conj <- function(table) {
  v <- cached_shard(table)                       # cached copy first: no 404 round-trips
  d <- if (!is.na(v)) read_rows(v, table) else {
    d <- NULL
    for (v in CONJ_VERSIONS) { d <- read_rows(v, table, missing_ok = TRUE); if (!is.null(d)) break }
    if (is.null(d)) stop(table, " is in none of ", paste(CONJ_VERSIONS, collapse = ", "))
    d
  }
  d <- primary_choice(d)
  drop <- intersect(DROP_ATTRS[[table]], names(d))
  if (length(drop)) d[, (drop) := NULL]
  d
}
# Columns stored as attributes that are really stimulus identifiers, dropped on
# read so no analysis dummy-codes them. grahn_2025_tariffs_uk: attr_name holds
# 4,173 distinct candidate names in 7,500 tasks (the name cues ethnicity and
# gender, which the other attributes don't carry); as dummies it adds ~4,000
# near-unidentified coefficients to every fit.
DROP_ATTRS <- list(grahn_2025_tariffs_uk = "attr_name")

# Some tables have no plain `choice` outcome, only question-specific ones
# (choice_fair, choice_growth, ...): judgements about the profiles rather than a
# preference. By Ben's ruling (2026-11-03) the first such column stands in as
# `choice`, and the paper reports this as a caveat. The column used is recorded
# in attr(d, "choice_outcome") ("choice" when the table has a plain one).
primary_choice <- function(d) {
  if ("choice" %in% names(d)) { setattr(d, "choice_outcome", "choice"); return(d) }
  alt <- grep("^choice_", names(d), value = TRUE)
  if (!length(alt)) stop("no choice outcome")
  d[, choice := get(alt[1])]
  setattr(d, "choice_outcome", alt[1])
  d
}

# Forced-choice tasks with two profiles and exactly one chosen (ported from the
# site vignette). Returns one row per task (id, task, y = 1 if the first profile
# was chosen) and D, the difference between the two profiles' attribute dummies.
# Attributes missing on a profile are a level of their own ("(not shown)").
# pos is the task's position in the sequence shown (task_position), numbered before
# unanswered and opt-out tasks are dropped: a respondent who skips task 2 has
# positions 1, 3, 4, ..., not 1, 2, 3.
tasks_frame <- function(d) {
  d <- as.data.table(d)
  d[, pos_ := task_position(id, task)]
  d <- d[!is.na(choice)]
  d[, `:=`(n_ = .N, s_ = sum(choice), np_ = uniqueN(profile)), by = .(id, task)]
  d <- d[n_ == 2 & s_ == 1 & np_ == 2]
  setorder(d, id, task, profile)
  attrs <- grep("^attr_", names(d), value = TRUE)
  for (a in attrs) {
    x <- as.character(d[[a]]); x[is.na(x) | x == ""] <- "(not shown)"
    set(d, j = a, value = x)
  }
  attrs <- attrs[vapply(attrs, function(a) uniqueN(d[[a]]) > 1, logical(1))]
  X <- model.matrix(~ ., data = as.data.frame(lapply(d[, ..attrs], factor)))[, -1, drop = FALSE]
  first <- seq(1, nrow(d), by = 2)
  D <- X[first, , drop = FALSE] - X[first + 1, , drop = FALSE]
  D <- D[, colSums(abs(D)) > 0, drop = FALSE]
  list(t = data.table(id = d$id[first], task = d$task[first], pos = d$pos_[first], y = as.numeric(d$choice[first])),
       D = D, n_attr = length(attrs))
}

# Position of each task in the sequence shown. The standard numbers tasks 1..K in the
# order shown, so when a table's numbers run 1..K and some respondent has all K, the
# number is the position, even for respondents whose unanswered tasks are missing from
# the table (older tables left them out). Otherwise (numbering starts above 1, or block
# numbers nobody saw all of) tasks are ranked within respondent.
task_position <- function(id, task) {
  x <- data.table(id = id, task = task)
  K <- unique(x)[, .N, by = id][, max(N)]
  if (min(task) == 1 && max(task) == K) return(as.integer(task))
  x[, pos := frank(task, ties.method = "dense"), by = id]$pos
}

# Two facts about what respondents saw, for 00_inventory.R. Two-profile tasks only,
# answered or not.
#   top_pair_share  the largest share of respondents shown the same pair at one position
#                   (positions with >= 20 tasks). Near 1 = a fixed sequence: task position
#                   is confounded with content.
#   same_pair_share share of later tasks showing the same two profiles as the respondent's
#                   first task, counting a hidden attribute as compatible with any level
#                   (as in tsai_2021, where rounds 2-6 hide attributes of round 1's pair).
#                   Near 1 = the tasks are not independent. Declared repeats
#                   (trial_repeat_of) are not counted.
# Both distributions have a wide empty range below 0.9 and 0.5, the cut-offs used.
SAME_PAIR_MAX <- 0.5; TOP_PAIR_MAX <- 0.9
sequence_stats <- function(d) {
  d <- copy(as.data.table(d))
  d[, pos_ := task_position(id, task)]
  d[, `:=`(n_ = .N, np_ = uniqueN(profile)), by = .(id, task)]
  d <- d[n_ == 2 & np_ == 2]; setorder(d, id, task, profile)
  attrs <- grep("^attr_", names(d), value = TRUE)
  attrs <- attrs[vapply(attrs, function(a) uniqueN(d[[a]]) > 1, logical(1))]
  if (!nrow(d) || !length(attrs)) return(list(top_pair_share = NA_real_, same_pair_share = NA_real_))
  M <- as.matrix(d[, lapply(.SD, as.character), .SDcols = attrs]); M[is.na(M) | M == ""] <- "(not shown)"
  f <- seq(1, nrow(d), by = 2)
  A <- M[f, , drop = FALSE]; B <- M[f + 1, , drop = FALSE]
  t <- data.table(id = d$id[f], pos = d$pos_[f],
                  rep = if ("trial_repeat_of" %in% names(d)) !is.na(d$trial_repeat_of[f]) else FALSE)
  t[, pair := paste(do.call(paste, c(as.data.frame(A), sep = "\r")), do.call(paste, c(as.data.frame(B), sep = "\r")), sep = "\n")]
  top <- t[, .N, by = .(pos, pair)][, .(n = sum(N), top = max(N) / sum(N)), by = pos][n >= 20]
  t[, row := .I]; r1 <- t[, .(row = row[which.min(pos)]), by = id]
  first <- r1$row[match(t$id, r1$id)]; j <- which(t$row != first & !t$rep); i <- first[j]
  hid <- function(X) X == "(not shown)"
  agree <- function(X) rowSums(X[j, , drop = FALSE] == X[i, , drop = FALSE] | hid(X[j, , drop = FALSE]) | hid(X[i, , drop = FALSE])) == length(attrs)
  both  <- rowSums(!hid(A[j, , drop = FALSE]) & !hid(A[i, , drop = FALSE])) > 0      # something to compare
  list(top_pair_share = if (nrow(top)) max(top$top) else NA_real_,
       same_pair_share = if (length(j)) mean(agree(A) & agree(B) & both) else NA_real_)
}

# ---- eligibility -------------------------------------------------------------
# Known-bad tables, excluded everywhere.
EXCLUDE <- c("joo_2026_descriptive_rep")      # outcomes misaligned with profiles

# Coverage funnel over table_level.csv (01's output). Each table gets the first
# stage at which it drops out, or the analysis set it reaches:
#   "02/03/04"  forced choice, 2 profiles, recorded position, >= 3 tasks, recorded task order
#   "02/04"     as above but task order not recorded (03 needs it)
#   "02"        fewer than 3 tasks per respondent (03 and 04 need 3)
# Stages are applied in order, so the counts are a funnel.
# Tasks per respondent is conj_metadata's n_tasks: from irw_meta v60_0 on, the lower
# median over all respondents in the table. Decided 2026-11-03 (Ben, no strong
# preference): use it as is, rather than counting only the paired forced-choice
# tasks the analyses model. Implication: a table that mixes designs is judged on
# the whole table. One table is affected: vossler_2025_farmworker_projects (600
# respondents with 1 task, 300 with 9 single-profile tasks, 300 with 9 paired
# tasks) has n_tasks = 1, so it is in 02 but out of 03 and 04, although its
# analyzed paired arm has 9 tasks per person.
# Tables whose `task` is a design choice-set number rather than display order but
# whose metadata says task_source = "recorded". Empty since irw_meta v60_0, which
# fixed carlesi_2023_deep_sea (the one known case) at the source.
TASK_NOT_DISPLAY_ORDER <- character(0)

funnel_stage <- function(tl) {
  tl <- copy(tl)
  tl[table %in% TASK_NOT_DISPLAY_ORDER, task_source := "set number, not display order"]
  with(tl, fcase(
    !has_choice,                    "no discrete choice (rating only)",
    n_profiles == 1,                "single profile",
    n_profiles >= 3,                "three or more profiles",
    profile_source != "recorded",   "profile position not recorded",
    table %in% EXCLUDE,             "known data defect",
    n_tasks < 3,                    "02",
    task_source != "recorded",      "02/04",
    default =                       "02/03/04"))
}
elig_left_bias <- function(tl) tl[funnel_stage(tl) %in% c("02", "02/04", "02/03/04")]

# ---- outputs -----------------------------------------------------------------
TEX_DIR <- file.path(RES_DIR, "tables"); dir.create(TEX_DIR, showWarnings = FALSE)

# booktabs LaTeX table, one file per table. Whole-number columns print without decimals.
# bare_label = TRUE writes \label{name} instead of kable's \label{tab:name}
# (the manuscript refers to some tables without the prefix).
tex <- function(d, name, caption, label = name, digits = 3, bare_label = FALSE, ...) {
  options(knitr.kable.NA = "")
  d <- copy(as.data.table(d))
  for (j in names(d)) if (is.numeric(d[[j]])) {
    whole <- all(d[[j]] == round(d[[j]]), na.rm = TRUE)
    d[[j]] <- ifelse(is.na(d[[j]]), "", formatC(d[[j]], format = "f", digits = if (whole) 0 else digits, big.mark = ","))
  }
  k <- knitr::kable(d, format = "latex", booktabs = TRUE, caption = caption, label = label,
                    linesep = "", escape = TRUE, ...)
  if (bare_label) k <- sub("\\label{tab:", "\\label{", k, fixed = TRUE)
  writeLines(k, file.path(TEX_DIR, paste0(name, ".tex")))
}

# ---- figure style. One data colour (INK), one highlight (ACCENT) for the thing
# to notice, greys for context. Labels are typeset by LaTeX (tikzDevice), so
# they can carry math ("$\\hat\\lambda_t$") and must escape %, _, & and #.
INK      <- "#1f5f8b"
ACCENT   <- "#c0612b"
MUTED    <- "#9aa5b1"   # de-emphasized data (e.g. a CI that covers the null)
CONTEXT  <- "#b9c1ca"   # reference ranges (e.g. noise-only refits)
REF_LINE <- "#5b6370"   # reference lines and annotation text
theme_paper <- function(base = 10)
  ggplot2::theme_classic(base_size = base) %+replace% ggplot2::theme(
    axis.line   = ggplot2::element_line(colour = "#8a929c", linewidth = 0.3),
    axis.ticks  = ggplot2::element_line(colour = "#8a929c", linewidth = 0.3),
    axis.ticks.length = grid::unit(2, "pt"),
    axis.text   = ggplot2::element_text(colour = REF_LINE, size = ggplot2::rel(0.9)),
    axis.title  = ggplot2::element_text(colour = "#2b2f36", size = ggplot2::rel(0.95)),
    plot.title  = ggplot2::element_text(face = "bold", colour = "#2b2f36", size = ggplot2::rel(1), hjust = 0,
                                        margin = ggplot2::margin(b = 4)),
    plot.subtitle = ggplot2::element_text(colour = REF_LINE, size = ggplot2::rel(0.9), hjust = 0,
                                          margin = ggplot2::margin(b = 6)),
    plot.title.position = "plot",
    panel.grid.major.y  = ggplot2::element_line(colour = "#eef0f3", linewidth = 0.3),
    legend.position = "top", legend.justification = "left", legend.title = ggplot2::element_blank(),
    legend.key.size = grid::unit(8, "pt"), legend.margin = ggplot2::margin(0, 0, 0, 0),
    plot.margin = ggplot2::margin(4, 6, 4, 4))
`%+replace%` <- ggplot2::`%+replace%`
tex_escape <- function(x) gsub("([_%&#])", "\\\\\\1", x)

# Draw through tikzDevice into a standalone .tex, compile with pdflatex in a
# temp dir, keep only the PDF (fonts match the paper's Computer Modern).
save_fig <- function(p, name, w = 5, h = 3.2) {
  tmp <- tempfile("fig_"); dir.create(tmp); tf <- file.path(tmp, paste0(name, ".tex"))
  tikzDevice::tikz(tf, width = w, height = h, standAlone = TRUE,
                   documentDeclaration = "\\documentclass[10pt]{article}",
                   packages = c(getOption("tikzLatexPackages"), "\\usepackage{amsmath}\n"))
  print(p); grDevices::dev.off()
  st <- system2("pdflatex", c("-interaction=batchmode", "-halt-on-error", paste0("-output-directory=", tmp), tf),
                stdout = FALSE, stderr = FALSE)
  pdf_out <- file.path(tmp, paste0(name, ".pdf"))
  if (st != 0 || !file.exists(pdf_out)) stop("pdflatex failed for figure ", name, "; see ", file.path(tmp, paste0(name, ".log")))
  file.copy(pdf_out, file.path(FIG_DIR, paste0(name, ".pdf")), overwrite = TRUE)
  invisible(file.path(FIG_DIR, paste0(name, ".pdf")))
}

# provenance.txt: pins, seed, date, commit (with a mark if the tree was dirty), tables.
write_provenance <- function(dir, ..., tables = NULL) {
  git <- tryCatch(system("git rev-parse --short HEAD", intern = TRUE), error = function(e) NA)
  dirty <- tryCatch(length(system("git status --porcelain -- '*.R' R", intern = TRUE)) > 0, error = function(e) NA)
  extra <- list(...)
  writeLines(c(paste("meta_version:", META_VERSION),
               paste("conj_versions:", paste(CONJ_VERSIONS, collapse = ", ")),
               if (length(extra)) paste0(names(extra), ": ", unlist(extra)),
               paste("run_date:", Sys.Date()),
               paste0("git_commit: ", git, if (isTRUE(dirty)) " (uncommitted changes to R code)"),
               if (!is.null(tables)) c(paste("n_tables:", length(tables)), "tables:", tables)),
             file.path(dir, "provenance.txt"))
}

# Which shard holds a table (first match in CONJ_VERSIONS order, as read_conj uses).
cached_shard <- function(table) {
  for (v in CONJ_VERSIONS) {
    f <- file.path(ROWS_DIR, paste0(gsub("[^A-Za-z0-9_]", "_", v), "__", table, ".csv.gz"))
    if (file.exists(f)) return(v)
  }
  NA_character_
}

# ---- pooling across tables ------------------------------------------------------
# Tables from one deposit can share respondents, authors and design, so estimates
# are pooled with random effects for deposit and for table within deposit
# (metafor::rma.mv, REML), with standard errors clustered by deposit (CR1).
# `pi_lo`/`pi_hi` is the 95% prediction interval for a new table from a new
# deposit; `tau_dep`/`tau_tab` are the two between-unit SDs. `deposit` falls back
# to the table name when a table has no data DOI.
deposit_of <- function(table) {
  tl <- fread(file.path(RES_DIR, "descriptives", "table_level.csv"), select = c("table", "doi_data"))
  d <- tl$doi_data[match(table, tl$table)]
  ifelse(is.na(d) | d == "", table, tolower(d))
}
pool_dep <- function(yi, sei, table, deposit = deposit_of(table)) {
  ok <- is.finite(yi) & is.finite(sei) & sei > 0
  dd <- data.frame(yi = yi[ok], vi = sei[ok]^2, dep = deposit[ok], tab = table[ok])
  m <- metafor::rma.mv(yi, vi, random = ~ 1 | dep / tab, data = dd, method = "REML", sparse = TRUE,
                       control = list(rel.tol = 1e-8))
  r <- metafor::robust(m, cluster = dd$dep, adjust = TRUE)
  s2 <- sum(m$sigma2); se <- r$se[1]; est <- coef(r)[[1]]
  data.table(estimate = est, se = se, ci_lo = r$ci.lb[1], ci_hi = r$ci.ub[1],
             pi_lo = est - 1.96 * sqrt(se^2 + s2), pi_hi = est + 1.96 * sqrt(se^2 + s2),
             tau_dep = sqrt(m$sigma2[1]), tau_tab = sqrt(m$sigma2[2]),
             k = nrow(dd), n_dep = length(unique(dd$dep)))
}
