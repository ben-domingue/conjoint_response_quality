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
META_VERSION  <- "irw_meta:v43_0"          # 973 conjoint tables (checked 2026-10-14)
CONJ_VERSIONS <- c("irw_conjoint_2:v1_0", "irw_conjoint:v4_2")  # row-level shards (not used by descriptives)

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
  for (v in CONJ_VERSIONS) {
    d <- read_rows(v, table, missing_ok = TRUE)
    if (!is.null(d)) return(d)
  }
  stop(table, " is in none of ", paste(CONJ_VERSIONS, collapse = ", "))
}

# Forced-choice tasks with two profiles and exactly one chosen (ported from the
# site vignette). Returns one row per task (id, task, y = 1 if the first profile
# was chosen) and D, the difference between the two profiles' attribute dummies.
# Attributes missing on a profile are a level of their own ("(not shown)").
tasks_frame <- function(d) {
  d <- as.data.table(d)[!is.na(choice)]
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
  list(t = data.table(id = d$id[first], task = d$task[first], y = as.numeric(d$choice[first])),
       D = D, n_attr = length(attrs))
}
