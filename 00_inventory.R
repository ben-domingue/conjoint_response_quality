# Fetch and inventory the row-level tables the response analyses use.
#
# For every table eligible for 02 (forced choice, two profiles, recorded
# position; see funnel_stage() in R/common.R), read the rows from whichever
# pinned shard holds them (fetching into data/rows/ if not cached) and record
# facts measured from the data rather than taken from the design metadata, plus
# the metadata values next to them so disagreements can be counted.
#
# Run from the project root, after 01_descriptives.R:  Rscript 00_inventory.R
# (The number is historical: PLAN.md's Phase 0. It needs 01's table_level.csv.)
# Outputs: results/inventory/inventory.csv, availability problems in
# results/inventory/unavailable.csv, provenance.txt.

source("R/common.R")

OUT <- file.path(RES_DIR, "inventory"); dir.create(OUT, showWarnings = FALSE)
tl   <- fread(file.path(RES_DIR, "descriptives", "table_level.csv"))
elig <- elig_left_bias(tl)
message(nrow(elig), " eligible tables; ", sum(!is.na(vapply(elig$table, cached_shard, ""))), " already cached")

inv_one <- function(tab) {
  d <- read_conj(tab)
  choice_outcome <- attr(d, "choice_outcome")
  attrs <- grep("^attr_", names(d), value = TRUE)
  blank <- if (length(attrs)) mean(as.matrix(d[, ..attrs]) %in% c(NA, "")) else NA_real_
  lev <- vapply(attrs, function(a) uniqueN(d[[a]][!is.na(d[[a]]) & d[[a]] != ""]), integer(1))
  lev <- lev[lev > 1]
  per_task <- d[, .(np = .N, nprof = uniqueN(profile), s = sum(choice, na.rm = TRUE), nna = sum(is.na(choice))),
                by = .(id, task)]
  tpr <- per_task[, .N, by = id]$N
  usable <- per_task[np == 2 & nprof == 2 & s == 1 & nna == 0]
  first <- d[!is.na(choice) & profile == min(profile, na.rm = TRUE)]       # profile 1 rows
  first <- first[usable, on = .(id, task), nomatch = 0L]
  rep_col <- "trial_repeat_of" %in% names(d)
  sq <- sequence_stats(d)
  data.table(
    table = tab, shard = cached_shard(tab), choice_outcome = choice_outcome, n_rows = nrow(d),
    n_resp = uniqueN(d$id), n_tasks_total = nrow(per_task),
    tasks_per_resp_min = min(tpr), tasks_per_resp_median = median(tpr), tasks_per_resp_max = max(tpr),
    profiles_per_task_mode = as.integer(names(which.max(table(per_task$np)))),
    profiles_constant = uniqueN(per_task$np) == 1,
    n_attr = length(lev), levels_min = if (length(lev)) min(lev) else NA, levels_median = if (length(lev)) median(lev) else NA,
    levels_max = if (length(lev)) max(lev) else NA, n_levels_total = sum(lev),
    blank_attr_share = blank,
    n_optout_tasks = per_task[nna == 0 & s == 0, .N],                # no profile chosen
    n_multichosen_tasks = per_task[s > 1, .N],                        # more than one chosen
    n_missing_choice_tasks = per_task[nna > 0, .N],
    n_dup_rows = sum(duplicated(d[, .(id, task, profile)])),
    usable_tasks = nrow(usable), usable_share = nrow(usable) / nrow(per_task),
    first_profile_share = mean(first$choice),
    top_pair_share = sq$top_pair_share, same_pair_share = sq$same_pair_share,
    has_trial_repeat = rep_col,
    n_repeat_tasks = if (rep_col) sum(!is.na(d$trial_repeat_of)) / 2 else 0,   # two profile rows per task
    n_attrpos = length(grep("^attrpos_", names(d))),
    has_survey_weight = "cov_survey_weight" %in% names(d),
    note = "")
}

t0 <- Sys.time()
inv <- rbindlist(lapply(seq_along(elig$table), function(i) {
  tab <- elig$table[i]
  if (i %% 50 == 0) message("  ", i, "/", nrow(elig), "  ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")
  tryCatch(inv_one(tab), error = function(e) data.table(table = tab, note = conditionMessage(e)))
}), fill = TRUE)

# Metadata values alongside, and the disagreements worth counting.
inv <- merge(inv, elig[, .(table, meta_n_resp = n_respondents, meta_n_tasks = n_tasks, meta_n_profiles = n_profiles,
                           meta_n_attributes = n_attributes, meta_n_optout_tasks = n_optout_tasks, analysis_set)],
             by = "table", sort = FALSE)
inv[, `:=`(mismatch_n_resp     = n_resp != meta_n_resp,
           mismatch_n_tasks    = tasks_per_resp_median != meta_n_tasks,
           mismatch_n_profiles = profiles_per_task_mode != meta_n_profiles,
           mismatch_n_attr     = n_attr != meta_n_attributes,
           optout_in_forced    = n_optout_tasks > 0)]
fwrite(inv, file.path(OUT, "inventory.csv"))

bad <- inv[note != ""]
fwrite(bad[, .(table, note)], file.path(OUT, "unavailable.csv"))
write_provenance(OUT, minutes = round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), tables = inv$table)

ok <- inv[note == ""]
message(nrow(ok), " of ", nrow(inv), " tables inventoried; ", nrow(bad), " failed (see unavailable.csv)")
print(ok[, .(tables = .N,
             mismatch_n_resp = sum(mismatch_n_resp), mismatch_n_tasks = sum(mismatch_n_tasks),
             mismatch_n_profiles = sum(mismatch_n_profiles), mismatch_n_attr = sum(mismatch_n_attr),
             optout_in_forced = sum(optout_in_forced), multichosen = sum(n_multichosen_tasks > 0),
             dup_rows = sum(n_dup_rows > 0), usable_below_90pct = sum(usable_share < 0.9),
             first_share_outside_30_70 = sum(first_profile_share < 0.3 | first_profile_share > 0.7),
             trial_repeat = sum(has_trial_repeat), attrpos = sum(n_attrpos > 0),
             named_choice = sum(choice_outcome != "choice"))])
if (nrow(bad)) { print(bad[, .(table, note)]); quit(status = 1) }
