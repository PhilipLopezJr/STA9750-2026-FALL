library(tidyverse)
library(rvest)
library(readxl)
library(fs)
library(tidycensus)
tidycensus::census_api_key("472b4d1aec8d7aa5d44583451cef5979dab166f3", install=TRUE)
readRenviron("~/.Renviron")

# 1. Create the mp03 data directory and define cache path
DATA_DIR <- fs::path("data", "mp03")
fs::dir_create(DATA_DIR, recurse = TRUE)
CBSA_CACHE_FILE <- fs::path(DATA_DIR, "cbsa_puerto_rican_wide_2024.rds")

# 2. Download wide format with geometry if cache doesn't exist
if (!fs::file_exists(CBSA_CACHE_FILE)) {
  cbsa_pop <- get_acs(
    geography = "cbsa",
    variables = c(
      total_pop = "B01003_001",
      puerto_rican = "B03001_005"
    ),
    year = 2024,
    survey = "acs5", #Since Puerto Rican communities can be quite small, ASC5 is more
                     #appropriate for comprehensive records
    output = "wide",
    geometry = TRUE,
    cb = TRUE
  ) |>
    # Optional: drop margin-of-error columns (ending in 'M') and clean estimate names
    select(-ends_with("M")) |>
    rename_with(~ str_remove(.x, "E$"), ends_with("E"))
  
  write_rds(cbsa_pop, CBSA_CACHE_FILE)
}

# 3. Load cached sf object
cbsa_pop <- read_rds(CBSA_CACHE_FILE); cbsa_pop

#Create table
library(gt)
library(sf)
library(tidyverse)

cbsa_pop |>
  st_drop_geometry() |>
  mutate(
    location = NAM,
    pop_pct = puerto_rican / total_pop
  ) |>
  select(location, puerto_rican, total_pop, pop_pct) |>
  arrange(desc(puerto_rican)) |>
  slice_head(n = 10) |>
  gt() |>
  tab_header(
    title = "Top 10 CBSAs by Puerto Rican Population",
    subtitle = "2020–2024 5-Year ACS Estimates"
  ) |>
  cols_label(
    location = "Location",
    puerto_rican = "Puerto Rican Population",
    total_pop = "Total Population",
    pop_pct = "Population Percentage"
  ) |>
  fmt_number(
    columns = c(puerto_rican, total_pop),
    decimals = 0
  ) |>
  fmt_percent(
    columns = pop_pct,
    decimals = 2
  ) |>
data_color(
  columns = puerto_rican,
  palette = c("#eff3ff", "#2171b5")
)


  