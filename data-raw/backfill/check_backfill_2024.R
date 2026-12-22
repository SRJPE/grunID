# Check which 2024 samples were correctly backfilled to production by backfill.R
#
# READ ONLY. The session is set to read-only in section 2, so nothing here can write.
# Don't source backfill.R to get the inputs: it writes to the database as it runs.
# The 2024 input processing is copied into section 1 instead, so if you change it in
# backfill.R, change it here too.
#
# Stages, in the order backfill.R runs them (line numbers as of commit 6dc7ba3):
#   1  sample IDs from the sherlock file     -> sample                      (L451-471)
#   2  sherlock run designations             -> genetic_run_identification  (L441-449, L473-481)
#   3  sample IDs that are only in gtseq     -> sample                      (L507-566)
#   4  gtseq results                         -> gtseq_results               (L572)
#   5  field data (date, fork length, run)   -> updates sample              (L648-671)
#
# final_run_assignment is built from genetic_run_identification FULL JOIN gtseq_results,
# so a sample is absent from BOTH $results and $diagnostic only if stages 2 and 4 both
# have nothing for it. Missing field data (stage 5) instead moves it to $diagnostic.

library(tidyverse)
library(readxl)

# use the repo version of generate_final_run_assignment(); an older installed version
# silently drops some rows from both $results and $diagnostic
devtools::load_all()

out_dir <- "data-raw/backfill/results"

# 1. raw inputs -----------------------------------------------------------

standard_id <- "^[A-Z][A-Z0-9]{2}24_[0-9]+_[A-EX]_[0-9]+$"

shlk_raw <- read_excel("data-raw/backfill/JPE_2022-2024_Genetic_Data_FC_05-2025_v2.xlsx") |>
  filter(Year == 2024) |>
  transmute(sample_id = SampleID,
            raw_shlk = case_when(
              `SHLCK Run Designation` == "E-L HETEROZYGOTE" ~ "EARLY/LATE HETEROZYGOUS",
              `SHLCK Run Designation` %in% c("S-W HETEROZYGOTE", "SPRING OR WINTER") ~ "SPRING/WINTER HETEROZYGOUS",
              `SHLCK Run Designation` == "FALL OR LATE FALL" ~ "FALL/LATEFALL",
              TRUE ~ `SHLCK Run Designation`))

gtseq_raw <- read_tsv("data-raw/backfill/2024/JPE_2024_Reanalysis_10-2025_summary.tsv",
                      show_col_types = FALSE) |>
  transmute(sample_id = ifelse(SampleID == "Mil24_13_D_3", "MIL24_13_D_3", SampleID),
            raw_chr28 = Gtseq_Chr28_Geno,
            raw_pop = Pop_Structure_ID)

# "n/r" values become NA here, which is expected
field_raw <- read_excel("data-raw/backfill/completed_field_sheets/2024_JPE_Sample_Data.xlsx") |>
  mutate(time = suppressWarnings(as.numeric(Time)),
         date = as.Date(suppressWarnings(as.numeric(Date)), origin = "1899-12-30"),
         clean_time = format(as_datetime(time * 86400, origin = "1970-01-01"), "%H:%M:%S"),
         raw_datetime = suppressWarnings(as_datetime(paste(date, clean_time))),
         # january 2024 TIS samples were entered as 2023
         raw_datetime = if_else(str_detect(`Sample ID`, "TIS24") &
                                  month(raw_datetime) == 1 & year(raw_datetime) == 2023,
                                raw_datetime %m+% years(1), raw_datetime),
         raw_fl = suppressWarnings(as.numeric(`FL (mm)`)),
         raw_field_run = case_when(`Field Run ID` %in% c("n/r", "?", "NA") ~ "UNKNOWN",
                                   `Field Run ID` == "Late Fall" ~ "LATEFALL",
                                   TRUE ~ toupper(`Field Run ID`))) |>
  select(sample_id = `Sample ID`, raw_datetime, raw_fl, raw_field_run)

# blanks (EBK), SWP and _dupe rows aren't meant to be in the database
gtseq_nonstandard <- gtseq_raw |> filter(!str_detect(sample_id, standard_id))
gtseq_raw <- gtseq_raw |> filter(str_detect(sample_id, standard_id))

# every sample ID we would expect to find, one row each
raw <- tibble(sample_id = unique(c(shlk_raw$sample_id, gtseq_raw$sample_id, field_raw$sample_id))) |>
  mutate(in_shlk_raw = sample_id %in% shlk_raw$sample_id,
         in_gtseq_raw = sample_id %in% gtseq_raw$sample_id,
         in_field_raw = sample_id %in% field_raw$sample_id) |>
  left_join(shlk_raw, by = "sample_id") |>
  left_join(gtseq_raw, by = "sample_id") |>
  left_join(field_raw, by = "sample_id")

# 2. pull from the database (read only) -----------------------------------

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
  select(sample_id = id, season, datetime_collected, fork_length_mm, field_run_type_id) |>
  collect()

db_run_id <- tbl(con, "genetic_run_identification") |>
  select(sample_id, run_type_id, created_at) |>
  collect()

db_gtseq <- tbl(con, "gtseq_results") |>
  select(id, sample_id, gtseq_chr28_geno, pop_structure_id, season, created_at) |>
  collect()

final <- generate_final_run_assignment(con)

DBI::dbDisconnect(con)

# 3. compare each sample to the database ----------------------------------

sample_24 <- db_sample |>
  filter(sample_id %in% raw$sample_id) |>
  mutate(field_run_type_id = as.numeric(field_run_type_id)) |>
  left_join(db_run_types, by = c("field_run_type_id" = "run_type_id")) |>
  transmute(sample_id, in_sample = TRUE, db_season = as.numeric(season),
            db_datetime = datetime_collected, db_fl = as.numeric(fork_length_mm),
            db_field_run = run_name)

# the view uses the latest row per sample
run_id_24 <- db_run_id |>
  filter(sample_id %in% raw$sample_id) |>
  mutate(run_type_id = as.numeric(run_type_id)) |>
  left_join(db_run_types, by = "run_type_id") |>
  arrange(desc(created_at)) |>
  group_by(sample_id) |>
  summarise(n_run_id_rows = n(), db_shlk = first(run_name), run_id_created = first(created_at))

# the view uses every row, so more than one means duplicated samples in the output
gtseq_24 <- db_gtseq |>
  filter(sample_id %in% raw$sample_id) |>
  arrange(desc(created_at)) |>
  group_by(sample_id) |>
  summarise(n_gtseq_rows = n(), db_chr28 = first(gtseq_chr28_geno), db_pop = first(pop_structure_id),
            db_gtseq_season = first(as.numeric(season)), gtseq_created = first(created_at))

diagnostic_24 <- final$diagnostic |>
  filter(sample_id %in% raw$sample_id) |>
  group_by(sample_id) |>
  summarise(remove_case = paste(unique(remove_case), collapse = "; "))

# NA-safe "these two values are different"
differs <- function(x, y) !map2_lgl(x, y, identical)

checks <- raw |>
  left_join(sample_24, by = "sample_id") |>
  left_join(run_id_24, by = "sample_id") |>
  left_join(gtseq_24, by = "sample_id") |>
  left_join(diagnostic_24, by = "sample_id") |>
  mutate(
    in_sample = coalesce(in_sample, FALSE),
    across(c(n_run_id_rows, n_gtseq_rows), ~ coalesce(.x, 0L)),
    has_genetics_raw = in_shlk_raw | in_gtseq_raw,

    # has the raw file got something to upload that isn't in the database?
    needs_1 = in_shlk_raw & !in_sample,
    needs_2 = !is.na(raw_shlk) & n_run_id_rows == 0,
    needs_3 = in_gtseq_raw & !in_shlk_raw & !in_sample,
    needs_4 = in_gtseq_raw & n_gtseq_rows == 0,
    # field-only samples have no genetics, so they are left out of the stage 5 check
    field_status = case_when(
      !in_field_raw ~ "no row in raw field sheet",
      is.na(raw_datetime) & is.na(raw_fl) ~ "raw field sheet is blank",
      !in_sample ~ "sample ID not in db",
      (!is.na(raw_datetime) & is.na(db_datetime)) |
        (!is.na(raw_fl) & is.na(db_fl)) |
        (!is.na(raw_field_run) & is.na(db_field_run)) ~ "missing in db",
      # 12 hours allows for timezone shifts
      coalesce(abs(as.numeric(difftime(raw_datetime, db_datetime, units = "hours"))) > 12, FALSE) |
        coalesce(abs(raw_fl - db_fl) > 0.5, FALSE) |
        coalesce(raw_field_run != db_field_run, FALSE) ~ "different in db",
      TRUE ~ "ok"),
    needs_5 = has_genetics_raw & field_status %in% c("sample ID not in db", "missing in db"),

    # uploaded, but the value isn't what the raw file says. look at these before
    # re-running anything, they may have been corrected on purpose
    shlk_differs = !is.na(raw_shlk) & n_run_id_rows > 0 & differs(raw_shlk, db_shlk),
    gtseq_differs = in_gtseq_raw & n_gtseq_rows > 0 &
      (differs(raw_chr28, db_chr28) | differs(raw_pop, db_pop)),
    field_differs = field_status == "different in db",

    final_status = case_when(
      sample_id %in% final$results$sample_id ~ "results",
      sample_id %in% final$diagnostic$sample_id ~ "diagnostic",
      TRUE ~ "neither")) |>
  mutate(stages_to_run = pmap_chr(list(needs_1, needs_2, needs_3, needs_4, needs_5),
                                  \(...) paste(which(c(...)), collapse = ", ")),
         stages_to_run = na_if(stages_to_run, ""))

# samples with genetic results are the ones that should reach the final query
genetics <- checks |> filter(has_genetics_raw)

# 4. was each stage uploaded? ---------------------------------------------

stage_summary <- tribble(
  ~stage, ~what, ~expected, ~missing, ~different,
  1, "sample IDs from sherlock file", sum(genetics$in_shlk_raw), sum(genetics$needs_1), NA,
  2, "sherlock run designations", sum(!is.na(genetics$raw_shlk)), sum(genetics$needs_2), sum(genetics$shlk_differs),
  3, "sample IDs only in gtseq", sum(genetics$in_gtseq_raw & !genetics$in_shlk_raw), sum(genetics$needs_3), NA,
  4, "gtseq results", sum(genetics$in_gtseq_raw), sum(genetics$needs_4), sum(genetics$gtseq_differs),
  5, "field data", sum(!genetics$field_status %in% c("no row in raw field sheet", "raw field sheet is blank")),
  sum(genetics$needs_5), sum(genetics$field_differs)
) |>
  mutate(status = case_when(missing == 0 ~ "complete",
                            missing == expected ~ "NOT RUN",
                            TRUE ~ "PARTIAL"))

cat("\n--- stage summary ---\n")
print(stage_summary, width = Inf)

# when were the uploads run? helps tell the backfill from in-season uploads
cat("\n--- upload dates ---\n")
bind_rows(
  genetics |> filter(n_run_id_rows > 0) |> count(table = "genetic_run_identification", date = as.Date(run_id_created)),
  genetics |> filter(n_gtseq_rows > 0) |> count(table = "gtseq_results", date = as.Date(gtseq_created))
) |> print(n = Inf)

# designations with no match in run_type are silently dropped by stage 2
unmatched_run_types <- setdiff(na.omit(c(raw$raw_shlk, raw$raw_field_run)), db_run_types$run_name)
if (length(unmatched_run_types) > 0) {
  cat("\nNot in run_type, so these can never upload:", paste(unmatched_run_types, collapse = ", "), "\n")
}

cat("\n--- other problems ---\n")
cat("samples with more than one gtseq row (duplicated in final query):", sum(genetics$n_gtseq_rows > 1), "\n")
cat("samples where sample.season isn't 24 (hidden by app season filter):",
    sum(genetics$in_sample & !coalesce(genetics$db_season == 24, FALSE)), "\n")
cat("gtseq_results.season values for 2024 samples:\n")
print(count(filter(genetics, n_gtseq_rows > 0), db_gtseq_season))

# 5. what didn't make it into the final query? ----------------------------

cat("\n--- where samples with genetic results ended up ---\n")
print(count(genetics, final_status))

cat("\n--- in diagnostic, by reason ---\n")
genetics |> filter(final_status == "diagnostic") |> count(remove_case, field_status, stages_to_run) |> print(n = Inf)

missing_from_final <- genetics |> filter(final_status == "neither")
cat("\n--- in NEITHER results nor diagnostic, by stages needed ---\n")
missing_from_final |> count(in_shlk_raw, in_gtseq_raw, in_sample, stages_to_run) |> print(n = Inf)

# 6. what to run ----------------------------------------------------------

cat("\n--- ACTION: stages to run, in numeric order, for these samples ---\n")
genetics |> filter(!is.na(stages_to_run)) |> count(stages_to_run, final_status) |> print(n = Inf)

# no stage can fix these: the raw field data isn't there
no_raw_field_data <- genetics |>
  filter(field_status %in% c("no row in raw field sheet", "raw field sheet is blank")) |>
  select(sample_id, field_status, final_status)
cat("\n--- no raw field data, ask Sean ---\n")
print(no_raw_field_data, n = Inf)

# in the field sheet only, no genetic results. not expected in the final query
field_only <- checks |> filter(!has_genetics_raw)
cat("\nfield sheet only, no genetic results:", nrow(field_only),
    "(", sum(field_only$in_sample), "are in the sample table )\n")

# possible mislabels: samples with genetics but no field row, where the same location, bin
# and number is in the field sheet without genetics under the event before or after
split_id <- function(ids) {
  tibble(sample_id = ids) |>
    separate_wider_delim(sample_id, "_", names = c("site", "event", "bin", "number"), cols_remove = FALSE) |>
    mutate(event = as.numeric(event))
}
possible_mislabels <- split_id(genetics$sample_id[!genetics$in_field_raw]) |>
  inner_join(split_id(field_only$sample_id), by = c("site", "bin", "number"),
             suffix = c("_genetics", "_field"), relationship = "many-to-many") |>
  filter(abs(event_genetics - event_field) == 1) |>
  select(sample_id_genetics, sample_id_field)
cat("\n--- possible event number mislabels, confirm with Sean ---\n")
print(possible_mislabels, n = Inf)

# 7. save -----------------------------------------------------------------

# one row per sample; filter on stages_to_run to get the IDs for a stage
write_csv(checks, file.path(out_dir, paste0("backfill_check_2024_", Sys.Date(), ".csv")), na = "")

# Before re-running a stage in backfill.R, filter its input to the samples that need it.
# As written, the stages aren't safe to repeat:
#   1, 3  add_sample() errors on the first bin whose IDs all exist already, which stops the
#         loop before later bins. Stage 3 also has gtseq_only_2024 commented out (L517).
#   2     adds a second row per sample, and the newest row wins in the final query.
#   4     adds a second row per sample, which duplicates samples in the final query. It also
#         hard-codes season 2027 (R/gtseq.R), which needs to be 2024 for these.
#   5     safe to repeat, but overwrites any field data corrected since the backfill.
# e.g. gt_seq_data_2024 |> filter(SampleID %in% checks$sample_id[checks$needs_4])
