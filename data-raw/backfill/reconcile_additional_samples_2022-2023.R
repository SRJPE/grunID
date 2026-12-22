# Where are the 215 samples in 2022-2023_JPE_Additional_Samples_for_grunID.xlsx, why aren't
# they in generate_final_run_assignment(), and what needs to be uploaded to fix each one?
#
# READ ONLY. The session is set to read-only in section 3, so nothing here can write.
#
# A sample reaches $results only if it has:
#   1. a row in sample
#   2. a row in genetic_run_identification or gtseq_results (neither = in no final table)
#   3. a date or a fork length in sample (otherwise it's in $diagnostic)
#   4. a conclusive result, and a sherlock designation that isn't UNKNOWN

library(tidyverse)
library(readxl)

# use the repo version of generate_final_run_assignment(), not an older installed one
devtools::load_all()

additional_path <- "~/Downloads/2022-2023_JPE_Additional_Samples_for_grunID.xlsx"
backfill_dir <- "data-raw/backfill"

# 1. the samples to find --------------------------------------------------

additional <- read_excel(path.expand(additional_path), guess_max = 5000) |>
  transmute(sample_id = SAMPLE_ID,
            season = paste0("20", substr(SAMPLE_ID, 4, 5)),
            file_date = as.Date(Date),
            file_fl = suppressWarnings(as.numeric(`FL (mm)`)), # one is "n/r"
            file_field_run = toupper(str_remove(`Field Run ID`, " ")),
            file_shlk = `SHLCK Run Designation`,
            file_chr28 = Gtseq_Chr28_Geno,
            file_pop = Pop_Structure_ID)

stopifnot(!anyDuplicated(additional$sample_id))

# 2. what did backfill.R have for them? -----------------------------------
# these are the inputs and filters in backfill.R, to explain why something is missing

shlk_backfill <- read_excel(file.path(backfill_dir, "JPE_2022-2024_Genetic_Data_FC_05-2025_v2.xlsx")) |>
  select(sample_id = SampleID, backfill_shlk = `SHLCK Run Designation`)

gtseq_backfill_ids <- c(
  read_tsv(file.path(backfill_dir, "2022/JPE_2022_Reanalysis_10-2025_summary.tsv"), show_col_types = FALSE)$SampleID,
  read_tsv(file.path(backfill_dir, "2023/JPE_2023_Reanalysis_10-2025_summary.tsv"), show_col_types = FALSE)$SampleID)
# backfill.R adds the missing year to these 2022 IDs, and fixes these two typos
gtseq_backfill_ids <- gtseq_backfill_ids |>
  str_replace("^(BTC|BUT|CLR|TIS)_", "\\122_") |>
  str_replace("^TISS22_9_D_5$", "TIS22_9_D_5") |>
  str_replace("^BUTT22_9_C_10$", "BUT22_9_C_10")

field_2022_ids <- suppressWarnings(
  read_csv(file.path(backfill_dir, "completed_field_sheets/2022_sample_data_v5_12-13-22.csv"),
           show_col_types = FALSE))$`Sample ID`

field_2023 <- read_excel(file.path(backfill_dir, "completed_field_sheets/2023_JPE_Sample_Data2_04-10-2023.xlsx")) |>
  transmute(sample_id = `Sample ID`,
            date = as.Date(suppressWarnings(as.numeric(Date)), origin = "1899-12-30"),
            time = format(as_datetime(suppressWarnings(as.numeric(Time)) * 86400), "%H:%M:%S"),
            datetime = suppressWarnings(as_datetime(paste(date, time))))
field_2023_cutoff <- max(field_2023$datetime, na.rm = TRUE)

field_2023_rest <- read_csv(file.path(backfill_dir, "completed_field_sheets/07252023_SHERLOCK_Results_For_Noble.csv"),
                            show_col_types = FALSE) |>
  transmute(sample_id = `Sample ID`, rest_time = Time,
            rest_datetime = suppressWarnings(mdy_hm(paste(Date, Time))))

# 3. pull from the database (read only) -----------------------------------

con <- gr_db_connect()
DBI::dbExecute(con, "SET SESSION CHARACTERISTICS AS TRANSACTION READ ONLY;")

db_name <- DBI::dbGetQuery(con, "SELECT current_database() AS db;")$db
if (db_name != "runiddb-prod") {
  stop("connected to ", db_name, ", not production. check config.yml")
}

db_run_types <- tbl(con, "run_type") |>
  select(id, run_name) |>
  collect() |>
  transmute(run_type_id = as.numeric(id), run_name = toupper(run_name))

db_sample <- tbl(con, "sample") |>
  select(sample_id = id, datetime_collected, fork_length_mm, field_run_type_id) |>
  collect()

db_run_id <- tbl(con, "genetic_run_identification") |>
  select(sample_id, run_type_id, created_at) |>
  collect()

db_gtseq <- tbl(con, "gtseq_results") |>
  select(sample_id, gtseq_chr28_geno, pop_structure_id, created_at) |>
  collect()

final <- generate_final_run_assignment(con)

DBI::dbDisconnect(con)

# 4. compare each sample to the database ----------------------------------

ids <- additional$sample_id

sample_db <- db_sample |>
  filter(sample_id %in% ids) |>
  mutate(field_run_type_id = as.numeric(field_run_type_id)) |>
  left_join(db_run_types, by = c("field_run_type_id" = "run_type_id")) |>
  transmute(sample_id, in_sample = TRUE, db_date = as.Date(datetime_collected),
            db_fl = as.numeric(fork_length_mm), db_field_run = run_name)

# the final query uses the newest sherlock row per sample
run_id_db <- db_run_id |>
  filter(sample_id %in% ids) |>
  mutate(run_type_id = as.numeric(run_type_id)) |>
  left_join(db_run_types, by = "run_type_id") |>
  arrange(desc(created_at)) |>
  group_by(sample_id) |>
  summarise(n_shlk_rows = n(), db_shlk = first(run_name))

# the final query uses every gtseq row, so more than one duplicates the sample
gtseq_db <- db_gtseq |>
  filter(sample_id %in% ids) |>
  arrange(desc(created_at)) |>
  group_by(sample_id) |>
  summarise(n_gtseq_rows = n(), db_chr28 = first(gtseq_chr28_geno), db_pop = first(pop_structure_id))

diagnostic_db <- final$diagnostic |>
  filter(sample_id %in% ids) |>
  group_by(sample_id) |>
  summarise(remove_case = paste(unique(remove_case), collapse = "; "))

# different names for the same sherlock result
standardize_shlk <- function(x) {
  case_when(x == "FALL" ~ "FALL/LATEFALL",
            x == "SPRING/WINTER HETEROZYGOUS" ~ "SPRING/WINTER",
            TRUE ~ x)
}
differs <- function(x, y) !map2_lgl(x, y, identical)

reconciled <- additional |>
  left_join(sample_db, by = "sample_id") |>
  left_join(run_id_db, by = "sample_id") |>
  left_join(gtseq_db, by = "sample_id") |>
  left_join(diagnostic_db, by = "sample_id") |>
  left_join(shlk_backfill, by = "sample_id") |>
  left_join(field_2023_rest, by = "sample_id") |>
  mutate(
    in_sample = coalesce(in_sample, FALSE),
    across(c(n_shlk_rows, n_gtseq_rows), ~ coalesce(.x, 0L)),
    db_shlk = standardize_shlk(db_shlk),
    file_has_gtseq = !is.na(file_chr28) | !is.na(file_pop),

    final_status = case_when(
      sample_id %in% final$results$sample_id ~ "results",
      sample_id %in% final$diagnostic$sample_id ~ "diagnostic",
      TRUE ~ "neither"),

    # what needs to be uploaded
    add_sample = !in_sample,
    add_shlk = !is.na(file_shlk) & (is.na(db_shlk) | db_shlk == "UNKNOWN"),
    add_gtseq = file_has_gtseq & n_gtseq_rows == 0,
    # a row exists but doesn't match the file. it has to be updated, not inserted, or the
    # sample is duplicated. includes db rows with a result where the file is blank
    fix_gtseq = n_gtseq_rows > 0 & (differs(file_chr28, db_chr28) | differs(file_pop, db_pop)),
    add_field = (!is.na(file_date) & is.na(db_date)) | (!is.na(file_fl) & is.na(db_fl)),

    # already there, but doesn't match the file. needs a decision
    shlk_differs = !is.na(file_shlk) & !is.na(db_shlk) & db_shlk != "UNKNOWN" & file_shlk != db_shlk,
    field_differs = coalesce(abs(as.numeric(file_date - db_date)) > 1, FALSE) |
      coalesce(abs(file_fl - db_fl) > 0.5, FALSE),
    # UNKNOWN sherlock is rejected even with a good gtseq result, and the file has no
    # sherlock result to replace it with
    shlk_unknown_no_fix = coalesce(db_shlk == "UNKNOWN", FALSE) & is.na(file_shlk),

    # what happened: why backfill.R didn't upload it
    why_no_shlk = case_when(
      !add_shlk ~ NA,
      !sample_id %in% shlk_backfill$sample_id ~ "not in sherlock backfill file",
      is.na(backfill_shlk) ~ "run designation is blank in sherlock backfill file",
      TRUE ~ "in backfill file, should have uploaded"),
    why_no_gtseq = case_when(
      !add_gtseq ~ NA,
      !sample_id %in% gtseq_backfill_ids ~ "not in gtseq backfill file under this ID",
      TRUE ~ "in backfill file, should have uploaded"),
    why_no_field = case_when(
      !add_field ~ NA,
      season == "2022" & !sample_id %in% field_2022_ids ~ "not in 2022 field sheet under this ID (no year in ID, or FTH instead of F61)",
      season == "2022" ~ "in 2022 field sheet, should have uploaded",
      sample_id %in% field_2023$sample_id[!is.na(field_2023$datetime)] ~ "in 2023 field sheet, should have uploaded",
      is.na(rest_datetime) & !is.na(rest_time) ~ "no collection time, so backfill.R dropped it",
      year(rest_datetime) != 2023 ~ "collected before Jan 2023, so backfill.R dropped it",
      rest_datetime <= field_2023_cutoff ~ "before the 2023 field sheet cutoff, but its date isn't in that sheet",
      !is.na(rest_datetime) ~ "in 2023 field file, should have uploaded",
      TRUE ~ "not in any 2023 field file")
  ) |>
  # one readable column with everything that needs doing
  mutate(
    what_to_do = pmap_chr(
      list(add_sample, add_shlk, add_gtseq, fix_gtseq, add_field),
      \(...) paste(c("add sample ID", "add sherlock", "add gtseq", "UPDATE gtseq row", "add field data")[c(...)],
                   collapse = " + ")),
    what_to_do = case_when(
      what_to_do != "" ~ what_to_do,
      final_status == "results" ~ "nothing",
      TRUE ~ "nothing to upload, see remove_case"))

# 5. summary --------------------------------------------------------------

cat("\n--- where are they? ---\n")
reconciled |>
  group_by(season) |>
  summarise(samples = n(), in_sample = sum(in_sample),
            has_shlk = sum(n_shlk_rows > 0), has_gtseq = sum(n_gtseq_rows > 0),
            has_date_or_fl = sum(!is.na(db_date) | !is.na(db_fl)),
            in_results = sum(final_status == "results"),
            in_diagnostic = sum(final_status == "diagnostic"),
            in_neither = sum(final_status == "neither")) |>
  print(width = Inf)

cat("\n--- in diagnostic, by reason ---\n")
reconciled |> filter(final_status == "diagnostic") |> count(season, remove_case) |> print(n = Inf)

cat("\n--- what happened? ---\n")
reconciled |>
  pivot_longer(c(why_no_shlk, why_no_gtseq, why_no_field), names_to = "missing", values_to = "why",
               values_drop_na = TRUE) |>
  mutate(missing = str_remove(missing, "why_no_")) |>
  count(season, missing, why) |>
  as.data.frame() |>
  print(right = FALSE)

cat("\n--- what needs to be done? ---\n")
reconciled |> count(season, final_status, what_to_do) |> as.data.frame() |> print(right = FALSE)

cat("\n--- needs a decision before uploading ---\n")
cat("\nsherlock in db doesn't match the file:\n")
reconciled |> filter(shlk_differs) |> count(season, db_shlk, file_shlk, file_has_gtseq) |> print(n = Inf)
cat("\ngtseq in db doesn't match the file:\n")
reconciled |> filter(fix_gtseq) |>
  select(sample_id, db_chr28, file_chr28, db_pop, file_pop) |> print(n = Inf)
cat("\nfield data in db doesn't match the file:\n")
reconciled |> filter(field_differs) |>
  select(sample_id, db_date, file_date, db_fl, file_fl) |> print(n = Inf)
cat("\nsherlock is UNKNOWN in db and blank in the file:\n")
print(reconciled$sample_id[reconciled$shlk_unknown_no_fix])
cat("\nmore than one gtseq row:\n")
print(reconciled$sample_id[reconciled$n_gtseq_rows > 1])

# the same fish may already be in the db under its old lab ID. if so, adding the gtseq
# result under the new ID would count it twice
old_id_pattern <- "^(DER23_3|MIL23_3|MIL23_4)_XTRA_|^(TIS22_7_C_7|F6123_2_A_1|F6123_5_A_27|F6123_6_A_102)_?[a-c]$"
old_ids <- tibble(sample_id = unique(c(db_sample$sample_id, db_gtseq$sample_id))) |>
  filter(str_detect(sample_id, old_id_pattern)) |>
  mutate(has_gtseq = sample_id %in% db_gtseq$sample_id,
         in_results = sample_id %in% final$results$sample_id)
cat("\npossible old IDs for these samples in the db:\n")
print(old_ids, n = Inf)

# 6. save -----------------------------------------------------------------

# one row per sample; what_to_do and the why_no_ columns are the ones to read
reconciled |>
  relocate(sample_id, season, final_status, remove_case, what_to_do, starts_with("why_no_")) |>
  write_csv(file.path(backfill_dir, "results",
                      paste0("reconcile_additional_samples_2022-2023_", Sys.Date(), ".csv")), na = "")
