# Upload what's missing for the samples in 2022-2023_JPE_Additional_Samples_for_grunID.xlsx.
# See reconcile_additional_samples_2022-2023.R for what was missing and why.
#
# WRITES TO PRODUCTION in section 2. Run section 1 first and look at the counts.
# Only uploads what the database doesn't have, so it's safe to run again.

# Seven samples have a population but no Chr28 genotype in gtseq_results, which rejects them
# as CASE 1. The spreadsheet has no gtseq for them. TRUE blanks those gtseq values, so their
# sherlock result is used instead. Leave FALSE until Sean confirms.
clear_partial_gtseq <- FALSE

# 1. prepare (read only) --------------------------------------------------

# checks the database now. creates `reconciled` and closes its own read-only connection
source("data-raw/backfill/reconcile_additional_samples_2022-2023.R")

split_id <- function(d) {
  separate_wider_delim(d, sample_id, "_", names = c("site", "event", "bin", "number"), cols_remove = FALSE) |>
    mutate(number = as.numeric(number))
}

# sample IDs. add_sample() creates every number in a bin from 1 to n, so this also makes
# placeholder IDs for any gaps, like backfill.R does
bins_to_add <- reconciled |> filter(add_sample) |> split_id() |> distinct(site, event, bin)
samples_to_add <- bind_rows(select(reconciled, sample_id),
                            db_sample |> filter(str_detect(sample_id, "^[A-Z][A-Z0-9]{2}2[23]_[0-9]+_[A-EX]_[0-9]+$")) |>
                              select(sample_id)) |>
  distinct() |>
  split_id() |>
  semi_join(bins_to_add, by = c("site", "event", "bin")) |>
  group_by(site, event, bin) |>
  summarise(n = max(number), .groups = "drop") |>
  mutate(location_code = substr(site, 1, 3),
         first_sample_date = as.Date(paste0("20", substr(site, 4, 5), "-01-01")))
new_ids <- samples_to_add |>
  uncount(n, .id = "number") |>
  transmute(sample_id = paste(site, event, bin, number, sep = "_")) |>
  filter(!sample_id %in% db_sample$sample_id)

# collection times, which aren't in the spreadsheet. without one the time is midnight
times_2022 <- suppressWarnings(
  read_csv("data-raw/backfill/completed_field_sheets/2022_sample_data_v5_12-13-22.csv", show_col_types = FALSE)) |>
  transmute(sample_id = `Sample ID` |>
              str_replace("^FTH_", "F6122_") |>
              str_replace("^([A-Z]{3})_", "\\122_"),
            datetime = suppressWarnings(mdy_hm(paste(Date, Time))))
times <- bind_rows(times_2022, select(field_2023_rest, sample_id, datetime = rest_datetime)) |>
  filter(!is.na(datetime)) |>
  distinct(sample_id, .keep_all = TRUE)

field_upload <- reconciled |>
  filter(add_field) |>
  left_join(times, by = "sample_id") |>
  left_join(db_run_types, by = c("file_field_run" = "run_name")) |>
  # only use the time if it's from the same date as the spreadsheet
  mutate(datetime_collected = if_else(coalesce(as.Date(datetime) == file_date, FALSE),
                                      datetime, as_datetime(file_date)),
         field_comment = NA_character_) |>
  select(sample_id, datetime_collected, fork_length_mm = file_fl, field_run_type_id = run_type_id, field_comment)

shlk_upload <- reconciled |>
  filter(add_shlk) |>
  left_join(db_run_types |> mutate(run_name = standardize_shlk(run_name)) |> distinct(run_name, .keep_all = TRUE),
            by = c("file_shlk" = "run_name")) |>
  select(sample_id, file_shlk, run_type_id)

gtseq_upload <- read_excel(path.expand(additional_path), guess_max = 5000) |>
  rename(SampleID = SAMPLE_ID) |>
  filter(SampleID %in% reconciled$sample_id[reconciled$add_gtseq]) |>
  mutate(Tributary = na_if(Tributary, "0")) # "0" means no tributary in this file

partial_gtseq <- reconciled |>
  filter(fix_gtseq, is.na(file_chr28), is.na(file_pop), is.na(db_chr28)) |>
  select(sample_id, db_pop, file_shlk)

# every designation needs a match in run_type, or it would upload as blank
stopifnot(!anyNA(shlk_upload$run_type_id), !anyNA(field_upload$field_run_type_id),
          all(reconciled$sample_id %in% c(db_sample$sample_id, new_ids$sample_id)))

cat("\n--- to upload ---\n")
cat("sample IDs:", nrow(new_ids), "(", sum(new_ids$sample_id %in% reconciled$sample_id), "from the file, the rest are placeholders )\n")
cat("field rows:", nrow(field_upload), "(", sum(format(field_upload$datetime_collected, "%H:%M") == "00:00"), "with no collection time )\n")
cat("sherlock rows:", nrow(shlk_upload), "\n")
cat("gtseq rows:", nrow(gtseq_upload), "\n")
cat("partial gtseq rows:", nrow(partial_gtseq), if (clear_partial_gtseq) "(will be blanked)" else "(will be left alone)", "\n")
print(partial_gtseq)

# 2. upload (WRITES TO PRODUCTION) ----------------------------------------
# run by hand, not with source()
if (!interactive()) stop("run section 2 by hand")

con <- gr_db_connect()
stopifnot(DBI::dbGetQuery(con, "SELECT current_database() AS db;")$db == "runiddb-prod")

# all or nothing: any error undoes everything
DBI::dbWithTransaction(con, {
  # samples first, the other tables refer to them
  pwalk(samples_to_add, \(location_code, event, bin, n, first_sample_date, ...) {
    add_sample(con, location_code = location_code, sample_event_number = event,
               first_sample_date = first_sample_date, sample_bin_code = bin,
               min_fork_length = 1, max_fork_length = 200, expected_number_of_samples = n)
  })

  if (nrow(field_upload) > 0) {
    n_field <- update_field_sheet_samples(con, field_upload)
    stopifnot(sum(n_field) == nrow(field_upload))
  }

  if (nrow(shlk_upload) > 0) {
    walk(glue::glue_sql("INSERT INTO genetic_run_identification (sample_id, run_type_id)
                         VALUES ({shlk_upload$sample_id}, {shlk_upload$run_type_id});", .con = con),
         \(q) DBI::dbExecute(con, q))
  }

  if (nrow(gtseq_upload) > 0) {
    # also sets every sample_status row for these samples to status 11 (complete)
    not_inserted <- insert_gtseq_raw_results(con, gtseq_upload)
    stopifnot(length(not_inserted) == 0)

    # insert_gtseq_raw_results() hard-codes season 2027. these samples had no gtseq rows
    # before this upload, so this only touches the rows just added
    n_season <- DBI::dbExecute(con, glue::glue_sql(
      "UPDATE gtseq_results SET season = 2000 + CAST(SUBSTR(sample_id, 4, 2) AS INTEGER)
       WHERE sample_id IN ({gtseq_upload$SampleID*});", .con = con))
    stopifnot(n_season == nrow(gtseq_upload))
  }

  if (clear_partial_gtseq && nrow(partial_gtseq) > 0) {
    # keeps the row. the original values are still in the backfill summary.tsv files
    n_cleared <- DBI::dbExecute(con, glue::glue_sql(
      "UPDATE gtseq_results
       SET pop_structure_id = NULL, cv_fall = NULL, cv_late_fall = NULL, cv_spring = NULL, cv_winter = NULL,
           tributary = NULL, buttefall = NULL, frh_fall = NULL, frh_sp = NULL, mill_deer_fall = NULL,
           san_joaquin_fall = NULL, butte_sp = NULL, mill_deer_sp = NULL, coleman_f = NULL, sac_win = NULL
       WHERE gtseq_chr28_geno IS NULL AND sample_id IN ({partial_gtseq$sample_id*});", .con = con))
    stopifnot(n_cleared == nrow(partial_gtseq))
  }
})

DBI::dbDisconnect(con)

# 3. confirm --------------------------------------------------------------
# expect 208 in results and 7 in diagnostic, or all 215 in results if clear_partial_gtseq is TRUE
source("data-raw/backfill/reconcile_additional_samples_2022-2023.R")
