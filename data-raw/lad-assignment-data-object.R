library(tidyverse)
library(here)

# read in the LAD relationships from Sean and create a data object for use in
# auto-assigning run type

# implemented 12-14-2026

lad_criteria <- read.csv(here(
  "data-raw",
  "RIVERMODEL_LENGTHRUN_CRITERIA.txt"
)) |>
  janitor::clean_names() |>
  mutate(
    river_lengthrun = case_when(
      river_lengthrun == "F" ~ "FALL",
      river_lengthrun == "S" ~ "SPRING",
      river_lengthrun == "W" ~ "WINTER",
      river_lengthrun == "L" ~ "LATEFALL",
      TRUE ~ NA
    )
  )

usethis::use_data(lad_criteria, overwrite = TRUE)
