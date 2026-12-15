# Corpus-level descriptives for the IRW conjoint family, from metadata only.
# No row-level Redivis tables are pulled. Inputs: conj_metadata, conj_biblio,
# conj_outcomes (irw_meta, pinned in R/common.R) plus Crossref for journals.
# Outputs: results/descriptives/*.csv, results/tables/*.tex, figures/*.pdf.
# MIRROR_OVERLEAF=1 also copies the .tex tables into the Overleaf folder.
#
# Run from the project root:  Rscript 01_descriptives.R
# Set CROSSREF=0 to skip the journal lookup (cached in data/meta/crossref.csv).

source("R/common.R")
suppressPackageStartupMessages({ library(ggplot2); library(jsonlite); library(scales) })
pdf(NULL)  # no stray Rplots.pdf from patchwork

OUT <- file.path(RES_DIR, "descriptives"); dir.create(OUT, showWarnings = FALSE)
FETCH_DATE <- Sys.Date()

meta <- read_conj_meta("conj_metadata")
bib  <- read_conj_meta("conj_biblio")
outc <- read_conj_meta("conj_outcomes")
setnames(bib, c("table", "doi_paper", "doi_data", "reference", "url_data",
                "license_original", "license_derived", "license_custom",
                "description", "bibtex", "source_via"))
stopifnot(setequal(meta$table, bib$table))
message(nrow(meta), " tables in ", META_VERSION)

# ------------------------------------------------------------------------------
# 1. Where the data came from: repository, from the DOI prefix of the deposit.
#    Prefix -> repository was checked against the DataCite API on 2026-10-14.
# ------------------------------------------------------------------------------
REPO <- c("10.7910"  = "Harvard Dataverse",
          "10.5281"  = "Zenodo",
          "10.17605" = "OSF",
          "10.34894" = "DataverseNL",
          "10.6084"  = "figshare",
          "10.17026" = "DANS Data Station",
          "10.5683"  = "Borealis (Canadian Dataverse)",
          "10.58132" = "Dane Badawcze UW (Polish Dataverse)",
          "10.18710" = "DataverseNO",
          "10.17632" = "Mendeley Data",
          "10.5061"  = "Dryad",
          # Smaller repositories, named from the DataCite client of each prefix (2026-12-14).
          "10.4121"  = "4TU.ResearchData",
          "10.5285"  = "NERC Environmental Data Service",
          "10.25835" = "Forschungsdaten-Repositorium der LUH",
          "10.15131" = "ORDA (University of Sheffield)",
          "10.15456" = "ZBW Journal Data Archive",
          "10.18739" = "UC Santa Barbara",
          "10.25403" = "University of Pretoria (figshare)",
          "10.2905"  = "Publications Office of the European Union",
          "10.48420" = "University of Manchester (figshare)",
          "10.5255"  = "UK Data Archive",
          "10.5518"  = "University of Leeds",
          "10.22029" = "Universitaetsbibliothek Giessen",
          "10.13020" = "Data Repository for the University of Minnesota",
          "10.15139" = "UNC Dataverse",
          "10.34616" = "Uniwersytet Wroclawski",
          "10.4231"  = "Purdue University Research Repository",
          "10.57745" = "Recherche Data Gouv France",
          "10.23719" = "EPA Repository")
bib[, doi_data := trimws(doi_data)]
bib[, doi_paper := trimws(doi_paper)]
bib[doi_paper %in% c("", "NA"), doi_paper := NA_character_]   # data-only deposits with no paper
bib[, prefix := sub("^(10\\.[0-9]+)/.*", "\\1", doi_data)]
bib[, repository := REPO[prefix]]
if (anyNA(bib$repository)) {
  warning("unmapped DOI prefixes: ", paste(unique(bib[is.na(repository), prefix]), collapse = ", "))
  bib[is.na(repository), repository := paste0("other (", prefix, ")")]
}
bib[, dataverse_family := grepl("Dataverse|Borealis", repository)]

sources <- bib[, .(n_tables = .N, n_deposits = uniqueN(doi_data),
                   n_papers = uniqueN(na.omit(doi_paper))), by = repository][order(-n_tables)]
sources[, pct_tables := round(100 * n_tables / sum(n_tables), 1)]
fwrite(sources, file.path(OUT, "sources.csv"))
print(sources)

# ------------------------------------------------------------------------------
# 2. Licenses on the deposits (original) and on the IRW copy (derived).
# ------------------------------------------------------------------------------
licenses <- bib[, .(n_tables = .N, n_deposits = uniqueN(doi_data)),
                by = .(license_original, license_derived)][order(-n_tables)]
licenses[, pct_tables := round(100 * n_tables / sum(n_tables), 1)]
fwrite(licenses, file.path(OUT, "licenses.csv"))
print(licenses)
lic_by_repo <- dcast(bib[, .N, by = .(repository, license_original)],
                     repository ~ license_original, value.var = "N", fill = 0)
fwrite(lic_by_repo, file.path(OUT, "licenses_by_repository.csv"))

# ------------------------------------------------------------------------------
# 3. Journals and years, from Crossref on the paper DOI (cached).
# ------------------------------------------------------------------------------
cr_file <- file.path(META_DIR, "crossref.csv")
cr <- if (file.exists(cr_file)) fread(cr_file)[!is.na(doi_paper) & !doi_paper %in% c("", "NA")] else
  data.table(doi_paper = character(), journal = character(), year = integer(), type = character())
if (Sys.getenv("CROSSREF", "1") == "1") {
  todo <- setdiff(unique(na.omit(bib$doi_paper)), cr$doi_paper)
  message("Crossref: ", length(todo), " DOIs to look up")
  for (d in todo) {
    j <- tryCatch(fromJSON(paste0("https://api.crossref.org/works/", URLencode(d, reserved = TRUE)))$message,
                  error = function(e) NULL)
    cr <- rbind(cr, data.table(
      doi_paper = d,
      journal   = if (is.null(j) || !length(j$`container-title`)) NA_character_ else j$`container-title`[1],
      year      = if (is.null(j)) NA_integer_ else as.integer(j$issued$`date-parts`[1]),
      type      = if (is.null(j)) NA_character_ else j$type))
    Sys.sleep(0.1)
  }
  fwrite(cr, cr_file)
}
cr <- cr[!is.na(doi_paper) & doi_paper != "NA"]
for (j in c("journal", "type")) set(cr, which(cr[[j]] == ""), j, NA_character_)   # failed lookups round-trip as ""
cr[, journal := gsub("&amp;", "&", journal, fixed = TRUE)]
bib <- merge(bib, cr, by = "doi_paper", all.x = TRUE)
bib[is.na(year), year := as.integer(sub("^[^_]+_([0-9]{4})_.*", "\\1", table))]  # fall back to table name
bib[, pub_status := fcase(is.na(doi_paper), "no paper DOI (data-only deposit)",
                          type == "journal-article", "journal article",
                          type == "posted-content", "preprint",
                          !is.na(type), type,
                          default = "DOI not resolved")]
pub_status <- bib[, .(n_tables = .N, n_papers = uniqueN(na.omit(doi_paper))), by = pub_status][order(-n_tables)]
fwrite(pub_status, file.path(OUT, "publication_status.csv"))
print(pub_status)
journals <- bib[!is.na(journal), .(n_tables = .N, n_papers = uniqueN(doi_paper)), by = journal][order(-n_tables, journal)]
fwrite(journals, file.path(OUT, "journals.csv"))
years <- bib[, .(n_tables = .N, n_papers = uniqueN(na.omit(doi_paper))), by = year][order(year)]
fwrite(years, file.path(OUT, "years.csv"))
print(head(journals, 15))

# ------------------------------------------------------------------------------
# 4. Sample sizes and design facts, from conj_metadata.
# ------------------------------------------------------------------------------
meta[, n_judgements := n_rows]                    # one row = one profile judged
qs <- function(x) c(min = min(x), q25 = quantile(x, .25, names = FALSE), median = median(x),
                    mean = mean(x), q75 = quantile(x, .75, names = FALSE), max = max(x), total = sum(x))
size_vars <- c("n_respondents", "n_tasks", "n_profiles", "n_attributes", "n_judgements")
sizes <- rbindlist(lapply(size_vars, function(v) data.table(variable = v, t(round(qs(meta[[v]]), 2)))))
sizes[!variable %in% c("n_respondents", "n_judgements"), total := NA]
sizes[, variable := c(n_respondents = "Respondents", n_tasks = "Tasks per respondent",
                      n_profiles = "Profiles per task", n_attributes = "Attributes",
                      n_judgements = "Profile judgements")[variable]]
fwrite(sizes, file.path(OUT, "sample_sizes.csv"))
print(sizes)

tab <- function(v) { x <- meta[, .N, by = v][order(-N)]; setnames(x, c("level", "n_tables")); x[, variable := v]; x }
design <- rbindlist(lapply(c("n_profiles", "presentation", "attr_order", "survey_weight", "restrictions",
                             "level_weights", "task_source", "profile_source", "choice_object"), tab))
fwrite(design[, .(variable, level, n_tables)], file.path(OUT, "design_features.csv"))

# Outcomes: choice only / rating only / both, and per-outcome types.
meta[, has_choice := grepl("(^|;)choice", outcomes)]
meta[, has_rating := grepl("(^|;)rating", outcomes)]
meta[, outcome_mix := fifelse(has_choice & has_rating, "choice and rating",
                      fifelse(has_choice, "choice only", "rating only"))]
fwrite(meta[, .N, by = outcome_mix][order(-N)], file.path(OUT, "outcome_mix.csv"))
fwrite(outc[, .(n_outcomes = .N, n_tables = uniqueN(table), n_optout = sum(opt_out %in% c(TRUE, "TRUE", 1, "yes"))),
            by = type], file.path(OUT, "outcome_types.csv"))

# Countries, languages (multi-valued fields split on ';'), domains.
split_tab <- function(v) {
  x <- meta[, .(level = trimws(unlist(strsplit(get(v), ";")))), by = table]
  x <- x[, .(n_tables = .N), by = level][order(-n_tables)]
  x[, variable := v]; x
}
geo <- rbindlist(lapply(c("country", "display_language", "label_language", "domain"), split_tab))
fwrite(geo[, .(variable, level, n_tables)], file.path(OUT, "country_language_domain.csv"))

# Table-level file joining everything, for later phases.
tl <- merge(meta, bib[, .(table, doi_paper, doi_data, repository, license_original, license_derived,
                          journal, year)], by = "table")
tl[, analysis_set := funnel_stage(tl)]
fwrite(tl, file.path(OUT, "table_level.csv"))

# Coverage funnel: which tables the response analyses (02-04) can use, and why
# the rest drop out. Stages are applied in order (see funnel_stage in R/common.R).
STAGES <- c("no discrete choice (rating only)", "single profile", "three or more profiles",
            "profile position not recorded", "known data defect")
fun <- tl[, .N, by = analysis_set]
funnel <- rbindlist(list(
  data.table(step = "All conjoint tables", removed = NA_integer_, remaining = nrow(tl)),
  data.table(step = paste("Excluded:", STAGES), removed = fun[match(STAGES, analysis_set), N])), fill = TRUE)
funnel[is.na(removed) & step != "All conjoint tables", removed := 0L]
funnel[, remaining := nrow(tl) - cumsum(fifelse(is.na(removed), 0L, removed))]
n02 <- fun[analysis_set %in% c("02", "02/04", "02/03/04"), sum(N)]
n04 <- fun[analysis_set %in% c("02/04", "02/03/04"), sum(N)]
n03 <- fun[analysis_set == "02/03/04", sum(N)]
funnel <- rbind(funnel,
  data.table(step = c("Eligible for left bias (02)", "Excluded: fewer than three tasks per respondent",
                      "Eligible for heterogeneity (04)", "Excluded: task order not recorded",
                      "Eligible for task order (03)"),
             removed = c(NA, n02 - n04, NA, n04 - n03, NA), remaining = c(n02, n04, n04, n03, n03)))
stopifnot(funnel[step == "Eligible for left bias (02)", remaining] ==
          funnel[step == "Excluded: known data defect", remaining])
fwrite(funnel, file.path(OUT, "funnel.csv"))
print(funnel)

# ------------------------------------------------------------------------------
# 5. Figures
# ------------------------------------------------------------------------------
theme_set(theme_paper())
no_x_title <- theme(axis.title.x = element_blank())
# Each panel: title (with the paper's panel letter), median as subtitle, the
# median bar in ACCENT. name = NULL builds the panel without saving it.
hist_log <- function(v, title, name) {
  med <- median(meta[[v]])
  p <- ggplot(meta, aes(x = .data[[v]])) +
    geom_histogram(bins = 28, fill = INK, colour = "white", linewidth = 0.25) +
    geom_vline(xintercept = med, colour = ACCENT, linewidth = 0.5) +
    scale_x_log10(labels = label_comma(), breaks = c(100, 300, 1000, 3000, 10000, 30000, 1e5, 3e5)) +
    scale_y_continuous(expand = expansion(c(0, 0.05))) +
    labs(title = title, subtitle = paste0("median ", comma(med), ", log scale"), y = "Tables") + no_x_title
  if (!is.null(name)) save_fig(p, name); p
}
hist_log("n_respondents", "Respondents per table", "hist_respondents")
hist_log("n_judgements",  "Profile judgements (rows) per table", "hist_judgements")

bar_count <- function(v, title, name, cap = NULL) {
  x <- meta[[v]]; if (!is.null(cap)) x <- pmin(x, cap)
  med <- median(meta[[v]])
  d <- data.table(x = x)[, .N, by = x][order(x)]
  d[, lab := if (is.null(cap)) as.character(x) else fifelse(x >= cap, paste0(cap, "+"), as.character(x))]
  d[, lab := factor(lab, levels = lab)]
  d[, hi := x == med]
  p <- ggplot(d, aes(lab, N, fill = hi)) + geom_col(width = 0.72) +
    scale_fill_manual(values = c(`FALSE` = INK, `TRUE` = ACCENT), guide = "none") +
    scale_y_continuous(expand = expansion(c(0, 0.05))) +
    labs(title = title, subtitle = paste("median", med), y = "Tables") + no_x_title
  if (!is.null(name)) save_fig(p, name); p
}
bar_count("n_tasks",      "Tasks per respondent (typical)", "bar_tasks", cap = 15)
bar_count("n_profiles",   "Profiles per task", "bar_profiles")
bar_count("n_attributes", "Attributes per profile", "bar_attributes", cap = 15)

p <- ggplot(years, aes(year, n_tables)) + geom_col(fill = INK, width = 0.8) +
  scale_x_continuous(breaks = pretty_breaks(8)) + scale_y_continuous(expand = expansion(c(0, 0.05))) +
  labs(x = "Publication year of source paper", y = "Tables")
save_fig(p, "bar_years")

# Combined panel for the paper (letters match the caption's (A)-(D)).
suppressPackageStartupMessages(library(patchwork))
p_all <- (hist_log("n_respondents", "A\\quad Respondents per table", NULL) +
          bar_count("n_tasks", "B\\quad Tasks per respondent", NULL, cap = 15)) /
         (bar_count("n_profiles", "C\\quad Profiles per task", NULL) +
          bar_count("n_attributes", "D\\quad Attributes per profile", NULL, cap = 15))
save_fig(p_all, "design_panel", w = 7, h = 3.6)

# ------------------------------------------------------------------------------
# 6. LaTeX versions of the tables (booktabs), one file per table.
# ------------------------------------------------------------------------------
tex1 <- function(...) tex(..., digits = 1)       # descriptives print one decimal
pretty <- function(d, map) { d <- copy(d); setnames(d, names(map), map); d }
# For print, repositories holding a single deposit (and any unmapped prefix) are pooled into one row
# (sources.csv keeps them separate).
one_dep <- bib[, .(nd = uniqueN(doi_data)), by = repository][nd == 1, repository]
bib[, repo_print := fifelse(startsWith(repository, "other (") | repository %in% one_dep,
                            "Other repositories (one deposit each)", repository)]
sources_print <- bib[, .(n_tables = .N, n_deposits = uniqueN(doi_data), n_papers = uniqueN(na.omit(doi_paper))),
                     by = repo_print][order(repo_print == "Other repositories (one deposit each)", -n_tables)]
sources_print[, pct_tables := round(100 * n_tables / sum(n_tables), 1)]
tex1(pretty(sources_print, c(repo_print = "Repository", n_tables = "Tables", n_deposits = "Deposits",
                             n_papers = "Papers", pct_tables = "% of tables")),
    "sources", "Repositories holding the source deposits of the IRW conjoint tables.", bare_label = TRUE)
tex1(pretty(licenses[, .(license_original, n_tables, n_deposits, pct_tables)],
           c(license_original = "License", n_tables = "Tables", n_deposits = "Deposits", pct_tables = "% of tables")),
    "licenses", "Licenses attached to the source deposits (the IRW copy carries the same license).", bare_label = TRUE)
tex1(pretty(pub_status, c(pub_status = "Status", n_tables = "Tables", n_papers = "Papers")),
    "publication_status", "Publication status of the paper associated with each table.")
tex1(pretty(head(journals, 20), c(journal = "Journal", n_tables = "Tables", n_papers = "Papers")),
    "journals_top20", "The twenty journals contributing the most tables.")
tex1(pretty(sizes, c(variable = "Variable", min = "Min", q25 = "Q1", median = "Median", mean = "Mean",
                    q75 = "Q3", max = "Max", total = "Total")),
    "sample_sizes", "Distribution across tables of respondents, tasks, profiles, attributes and profile judgements.")
tex1(pretty(meta[, .N, by = outcome_mix][order(-N)], c(outcome_mix = "Outcomes recorded", N = "Tables")),
    "outcome_mix", "Outcome types recorded per table.")
tex1(pretty(design[variable %in% c("presentation", "attr_order", "survey_weight", "task_source", "profile_source"),
                  .(variable, level, n_tables)], c(variable = "Design feature", level = "Value", n_tables = "Tables")),
    "design_features", "Design features as recorded in the IRW design metadata.")
tex1(pretty(geo[variable == "country"][1:20, .(level, n_tables)], c(level = "Country", n_tables = "Tables")),
    "countries_top20", "The twenty most common sample countries (tables with pooled samples count once per country).")
tex1(pretty(geo[variable == "domain"][, .(level, n_tables)], c(level = "Domain", n_tables = "Tables")),
    "domains", "Substantive domain of each table (tables with two domains count in both).")
tex1(funnel[, .(Step = step, Removed = removed, Remaining = remaining)], "funnel",
     "Coverage of the response analyses. Exclusions are applied in order; each row gives the tables removed at that step and the tables remaining.")

write_provenance(OUT, n_tables = nrow(meta), fetch_date = FETCH_DATE, r = R.version.string)
# 7. Optionally mirror the .tex tables into the Overleaf Dropbox folder (Dropbox
#    does not follow symlinks, so Overleaf needs real copies). Opt-in, because
#    it overwrites whatever is in Overleaf's tables/ folder.
if (Sys.getenv("MIRROR_OVERLEAF", "0") == "1") {
  OVERLEAF_TABLES <- "~/Dropbox/Apps/Overleaf/conjoint_data/tables"
  dir.create(OVERLEAF_TABLES, showWarnings = FALSE, recursive = TRUE)
  file.copy(list.files(TEX_DIR, pattern = "\\.tex$", full.names = TRUE), OVERLEAF_TABLES, overwrite = TRUE)
  message("tables mirrored to ", OVERLEAF_TABLES)
}
message("done: ", OUT, " and ", FIG_DIR)
