# Upload the 2024 data that never made it to production: GT-seq results (stage 4) and
# field data (stage 5). See check_backfill_2024.R for the stages.
#
# WRITES TO PRODUCTION in section 2. Run section 1 first and look at the counts.
#
# Stages 1-3 are not re-run. All sample IDs exist, and the sherlock designations are the
# original in-season ones, so inserting the spreadsheet versions would override them.

# 1. prepare (read only) --------------------------------------------------

# re-check the database now, so only samples that still need data are uploaded.
# this creates `checks` and closes its own read-only connection
source("data-raw/backfill/check_backfill_2024.R")

gtseq_upload <- read_tsv("data-raw/backfill/2024/JPE_2024_Reanalysis_10-2025_summary.tsv",
                         show_col_types = FALSE) |>
  mutate(SampleID = ifelse(SampleID == "Mil24_13_D_3", "MIL24_13_D_3", SampleID)) |>
  filter(SampleID %in% checks$sample_id[checks$needs_4 & checks$in_sample])

field_comments <- read_excel("data-raw/backfill/completed_field_sheets/2024_JPE_Sample_Data.xlsx") |>
  select(sample_id = `Sample ID`, field_comment = Comments)

# includes samples in the field sheet with no genetic results, as backfill.R does
field_upload <- checks |>
  filter(field_status == "missing in db") |>
  left_join(field_comments, by = "sample_id") |>
  left_join(db_run_types, by = c("raw_field_run" = "run_name")) |>
  select(sample_id, datetime_collected = raw_datetime, fork_length_mm = raw_fl,
         field_run_type_id = run_type_id, field_comment)

# the update overwrites all the field columns, so look at any that already have something
field_would_overwrite <- checks |>
  filter(field_status == "missing in db",
         !is.na(db_datetime) | !is.na(db_fl) | !is.na(db_field_run)) |>
  select(sample_id, raw_datetime, db_datetime, raw_fl, db_fl, raw_field_run, db_field_run)

stopifnot(!anyDuplicated(gtseq_upload$SampleID), !anyDuplicated(field_upload$sample_id))

cat("\n--- to upload ---\n")
cat("gtseq rows:", nrow(gtseq_upload), "\n")
cat("field rows:", nrow(field_upload), "\n")
cat("field rows that would overwrite existing values (should be 0):", nrow(field_would_overwrite), "\n")

# sherlock designations that differ from the spreadsheet. FALL vs FALL/LATEFALL is only naming
cat("\n--- sherlock designations that differ ---\n")
print(count(filter(checks, shlk_differs), raw_shlk, db_shlk))

# sherlock is still UNKNOWN in the db. generate_final_run_assignment() rejects these
# before it looks at gtseq, so uploading gtseq won't move them to $results
cat("\n--- sherlock UNKNOWN in db, with the gtseq result that would be ignored ---\n")
print(count(filter(checks, db_shlk == "UNKNOWN"), raw_shlk, raw_chr28, raw_pop), n = Inf)

# 2. upload (WRITES TO PRODUCTION) ----------------------------------------
# run by hand, not with source()
if (!interactive()) stop("run section 2 by hand")

con <- gr_db_connect()
stopifnot(DBI::dbGetQuery(con, "SELECT current_database() AS db;")$db == "runiddb-prod",
          nrow(field_would_overwrite) == 0)

# all or nothing: any error undoes both uploads
DBI::dbWithTransaction(con, {
  if (nrow(gtseq_upload) > 0) {
    # also sets every sample_status row for these samples to status 11 (complete)
    not_inserted <- insert_gtseq_raw_results(con, gtseq_upload)
    stopifnot(length(not_inserted) == 0)

    # insert_gtseq_raw_results() hard-codes season 2027. these samples had no rows
    # before this upload, so this only touches the rows just added
    n_season <- DBI::dbExecute(con, glue::glue_sql(
      "UPDATE gtseq_results SET season = 2024 WHERE sample_id IN ({gtseq_upload$SampleID*});",
      .con = con))
    stopifnot(n_season == nrow(gtseq_upload))
  }

  if (nrow(field_upload) > 0) {
    n_field <- update_field_sheet_samples(con, field_upload)
    stopifnot(sum(n_field) == nrow(field_upload))
  }
})

DBI::dbDisconnect(con)

# 3. confirm --------------------------------------------------------------
# stages 4 and 5 should now be complete, with nothing in neither
source("data-raw/backfill/check_backfill_2024.R")
