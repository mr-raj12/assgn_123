## ---------------------------------------------------------------
## ED 421 Developmental Economics — End-Sem Assignment
## Step 1-4 :: Load, merge and prepare the data
## Software :: R 4.3.3
## ---------------------------------------------------------------

.libPaths('/home/ankitsinghsisodya/R/library')
suppressPackageStartupMessages({
  library(haven);   library(dplyr);   library(tidyr)
  library(lubridate); library(stringr)
})

data_dir <- "/home/ankitsinghsisodya/Desktop/joy/assgn/data"
out_dir  <- "/home/ankitsinghsisodya/Desktop/joy/assgn/output"

## -- Step 3  :: open covid_infected_deaths.dta ----------------
cid <- read_dta(file.path(data_dir, "covid_infected_deaths.dta")) |>
  mutate(across(c(lgd_state_id, lgd_district_id), as.character),
         lgd_district_name = str_to_lower(lgd_district_name),
         lgd_state_name    = str_to_lower(lgd_state_name))

## -- Open the district capacity file --------------------------
dc <- read_dta(file.path(data_dir, "lgd_pc11_district_capacity.dta")) |>
  mutate(across(c(lgd_state_id, lgd_district_id), as.character),
         lgd_district_name = str_to_lower(lgd_district_name),
         lgd_state_name    = str_to_lower(lgd_state_name))

## -- Step 4  :: MERGE on the unique lgd district identifier ---
## The unique district identifier is the combination (state_id, district_id)
merged <- cid |>
  left_join(dc, by = c("lgd_state_id", "lgd_district_id"),
            suffix = c("", ".cap")) |>
  mutate(lgd_district_name = coalesce(lgd_district_name,
                                       lgd_district_name.cap)) |>
  select(-any_of("lgd_district_name.cap"), -any_of("lgd_state_name.cap"))

cat("COVID rows :", nrow(cid), "\n")
cat("Capacity rows :", nrow(dc), "\n")
cat("Merged rows :", nrow(merged), "\n")
cat("Rows without capacity match :",
    sum(is.na(merged$pc11_pca_tot_p)), "\n")

## -- Compute daily first differences of the (cumulative) series
merged <- merged |>
  arrange(lgd_state_id, lgd_district_id, date) |>
  group_by(lgd_state_id, lgd_district_id) |>
  mutate(daily_cases  = pmax(total_cases  - lag(total_cases),  0, na.rm = TRUE),
         daily_deaths = pmax(total_deaths - lag(total_deaths), 0, na.rm = TRUE)) |>
  ungroup()

## Fill first observation with the level itself (assumed accumulated up to that day)
merged <- merged |>
  group_by(lgd_state_id, lgd_district_id) |>
  mutate(daily_cases  = if_else(row_number()==1, pmax(total_cases, 0, na.rm=TRUE),  daily_cases),
         daily_deaths = if_else(row_number()==1, pmax(total_deaths, 0, na.rm=TRUE), daily_deaths)) |>
  ungroup()

saveRDS(merged, file.path(out_dir, "merged_covid.rds"))
cat("Saved merged data set to ", file.path(out_dir, "merged_covid.rds"), "\n")
