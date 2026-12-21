library(tidyverse)
library(dplyr)

#Zillow Home Value Index by County****************************

# 1. Read the CSV while preserving exact M/D/YYYY column names
zhvi <- read_csv("C:/Desktop/University/Grad/Fall 2026/Software Tools for Data Analysis/Final Project/Data/Zillow_ZHVI (County) .csv", show_col_types = FALSE)

# 2. Pivot YYYY-MM-DD columns longer into separate year and month columns
zhvi_long <- zhvi |>
  pivot_longer(
    cols = matches("^\\d{4}-\\d{2}-\\d{2}$"),
    names_to = "date",
    values_to = "zhvi"
  ) |>
  mutate(
    date = ymd(date),
    year = year(date),
    month = month(date) # Use month(date, label = TRUE) if you prefer "Jan", "Feb", etc.
  )

# Inspect the result
head(zhvi_long)
glimpse(zhvi_long)

#Median Price Cut by Percentage****************************

# 1. Read the Zillow Median Price Cut CSV
price_cut <- read_csv("C:/Users/18135/OneDrive - The City University of New York/Documents/STA9750-2026-FALL/data/finalproject/Zillow_Median Price Cut (pct).csv", show_col_types = FALSE)

# 2. Pivot YYYY-MM-DD columns longer and extract year and month
price_cut_long <- price_cut |>
  pivot_longer(
    cols = matches("^\\d{4}-\\d{2}-\\d{2}$"),
    names_to = "date",
    values_to = "med_pct_cut"
  ) |>
  mutate(
    date = ymd(date),
    year = year(date),
    month = month(date) # Use month(date, label = TRUE) for "Jan", "Feb", etc.
  )

# Inspect the result
head(price_cut_long)
glimpse(price_cut_long)


#New Monthly Listings****************************

# 1. Read the New Monthly Listings CSV
listings <- read_csv("C:/Users/18135/OneDrive - The City University of New York/Documents/STA9750-2026-FALL/data/finalproject/Zillow_SFR Monthly Listings.csv", show_col_types = FALSE)

# 2. Pivot YYYY-MM-DD columns longer and extract year and month
listings_long <- listings |>
  pivot_longer(
    cols = matches("^\\d{4}-\\d{2}-\\d{2}$"),
    names_to = "date",
    values_to = "n_listings"
  ) |>
  mutate(
    date = ymd(date),
    year = year(date),
    month = month(date) # Use month(date, label = TRUE) for "Jan", "Feb", etc.
  )

# Inspect the results so far
glimpse(zhvi_long)
glimpse(price_cut_long)
glimpse(listings_long)

#Fully join all three Zillow data sets*****************************

# 1. Create a join key on zhvi_long by extracting the first city + state from `Metro`
#    Example: "Los Angeles-Long Beach-Anaheim, CA" -> "Los Angeles, CA"
zhvi_keyed <- zhvi_long |>
  mutate(
    metro_join = if_else(
      is.na(Metro),
      NA_character_,
      paste0(
        str_extract(Metro, "^[^-,]+"), ", ",
        str_extract(Metro, "[A-Z]{2}$")
      )
    )
  )

# 2. Prepare MSA tables (drop the "United States" country row and match on RegionName)
price_cut_msa <- price_cut_long |>
  filter(RegionType == "msa") |>
  select(RegionName, year, month, med_pct_cut)

listings_msa <- listings_long |>
  filter(RegionType == "msa") |>
  select(RegionName, year, month, n_listings) # Replace with your actual value column name

# 3. Left join onto zhvi_keyed using metro_join == RegionName + Year + Month

earliest_year <- zillow |>
  filter(!is.na(med_pct_cut), !is.na(n_listings)) |> # Replace with your exact column names
  summarise(min_year = min(year, na.rm = TRUE)) |>
  pull(min_year)

zillow <- zhvi_keyed |>
  left_join(price_cut_msa, by = c("metro_join" = "RegionName", "year", "month")) |>
  left_join(listings_msa, by = c("metro_join" = "RegionName", "year", "month"))|>
  filter(year >= earliest_year)

glimpse(zillow)

noaa_collier <- read_csv("C:/Users/18135/OneDrive - The City University of New York/Documents/STA9750-2026-FALL/data/finalproject/NOAA_Collier County.csv", show_col_types = FALSE)
noaa_bay <- read_csv("C:/Users/18135/OneDrive - The City University of New York/Documents/STA9750-2026-FALL/data/finalproject/NOAA_Bay County.csv", show_col_types = FALSE)
noaa_pinellas <- read_csv("C:/Users/18135/OneDrive - The City University of New York/Documents/STA9750-2026-FALL/data/finalproject/NOAA_Pinellas County.csv", show_col_types = FALSE)

glimpse(noaa_collier)
glimpse(noaa_bay)
glimpse(noaa_pinellas)

# Helper function to split "YYYY-MM" into integer year and month
split_noaa_date <- function(df) {
  df |>
    separate_wider_delim(
      cols = date,
      delim = "-",
      names = c("year", "month")
    ) |>
    mutate(
      year = as.integer(year),
      month = as.integer(month)
    )
}

noaa_collier  <- split_noaa_date(noaa_collier)
noaa_bay      <- split_noaa_date(noaa_bay)
noaa_pinellas <- split_noaa_date(noaa_pinellas)

#Add county and state as constants so they can join to 'Zillow'
noaa_collier <- noaa_collier |>
  mutate(county = "Collier County", state = "FL")

noaa_bay <- noaa_bay |>
  mutate(county = "Bay County", state = "FL")

noaa_pinellas <- noaa_pinellas |>
  mutate(county = "Pinellas County", state = "FL")

#Combine into one data frame
noaa_all <- bind_rows(noaa_collier, noaa_bay, noaa_pinellas)
glimpse(noaa_all)
glimpse(zillow_noaa)

#Join to 'Zillow' by county, state, year, and month
zillow <- zillow |> rename_with(tolower)
zillow_noaa <- zillow |>
  left_join(
    noaa_all,
    by = c("regionname" = "county", "state", "year", "month")
    ) |>
  filter(regionname %in% c("Collier County", "Bay County", "Pinellas County"), state == "FL")

zillow_noaa |>
  group_by(regionname) |>
  summarise(
    total_rows = n(),
    matched_noaa_rows = sum(!is.na(total_precip)),
    date_range = paste(min(date), "to", max(date)),
    n_stations = n_distinct(station_id, na.rm = TRUE)
  )

glimpse(zillow_noaa)

#New Construction per month***************

# 1. Setup cache directory, timeout, User-Agent, and target counties (Florida FIPS = 12)
cache_dir <- "data/bps_cache"
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

options(timeout = 15, HTTPUserAgent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) R-research-script")

target_counties <- c("005", "021", "103") # Bay, Collier, Pinellas

bps_county_cols <- c(
  "survey_date", "state_fips", "county_fips", "region_code", "division_code", "county_name",
  "u1_bldgs", "u1_units", "u1_value",
  "u2_bldgs", "u2_units", "u2_value",
  "u34_bldgs", "u34_units", "u34_value",
  "u5p_bldgs", "u5p_units", "u5p_value",
  "u1_rep_bldgs", "u1_rep_units", "u1_rep_value",
  "u2_rep_bldgs", "u2_rep_units", "u2_rep_value",
  "u34_rep_bldgs", "u34_rep_units", "u34_rep_value",
  "u5p_rep_bldgs", "u5p_rep_units", "u5p_rep_value"
)

# 2. Fetch and parse a single monthly BPS County file (1-unit single-family only)
fetch_bps_sf_monthly <- function(filename) {
  base_url <- "https://census.gov"
  local_path <- file.path(cache_dir, filename)
  
  if (!file.exists(local_path)) {
    res <- tryCatch(
      download.file(paste0(base_url, filename), destfile = local_path, mode = "wb", quiet = TRUE),
      error = function(e) 1L
    )
    if (res != 0L || !file.exists(local_path) || file.size(local_path) < 1000) {
      unlink(local_path)
      return(NULL)
    }
    Sys.sleep(0.15)
  }
  
  first_line <- readLines(local_path, n = 1, warn = FALSE)
  if (length(first_line) == 0 || !str_starts(first_line, "Survey")) {
    unlink(local_path)
    return(NULL)
  }
  
  read_csv(
    local_path,
    skip = 2,
    col_names = bps_county_cols,
    col_types = cols(
      survey_date = col_character(),
      state_fips  = col_character(),
      county_fips = col_character(),
      county_name = col_character(),
      .default    = col_double()
    ),
    show_col_types = FALSE
  ) |>
    mutate(
      state_fips  = str_pad(str_trim(state_fips), 2, pad = "0"),
      county_fips = str_pad(str_trim(county_fips), 3, pad = "0")
    ) |>
    filter(state_fips == "12", county_fips %in% target_counties) |>
    transmute(
      date           = ym(str_trim(survey_date)),
      year           = as.integer(str_sub(str_trim(survey_date), 1, 4)),
      month          = as.integer(str_sub(str_trim(survey_date), 5, 6)),
      fips           = paste0(state_fips, county_fips),
      county_name    = str_trim(county_name),
      sf_units       = u1_units,      # Total single-family units (imputed + reported)
      sf_value       = u1_value,      # Total valuation in dollars (imputed + reported)
      avg_unit_value = if_else(u1_units > 0, u1_value / u1_units, NA_real_),
      sf_rep_units   = u1_rep_units,  # Reported-only single-family units
      sf_rep_value   = u1_rep_value   # Reported-only valuation in dollars
    )
}

# 3. Pull Jan 2022 – Oct 2026 monthly files (uses existing cache if already downloaded)
monthly_grid <- expand_grid(yr = 22:26, mo = 1:12) |>
  filter(!(yr == 26 & mo > 10)) |>
  mutate(filename = sprintf("co%02d%02dc.txt", yr, mo))

bps_sf_monthly <- map_dfr(monthly_grid$filename, fetch_bps_sf_monthly) |>
  arrange(county_name, date)

write_csv(bps_sf_monthly, "data/bps_sf_monthly_bay_collier_pinellas_2022_2026.csv")

print(bps_sf_monthly, n = 24)


#make all columns lowercase and remove duplicate
zillow_noaa <- zillow_noaa |>
  mutate(mean_precip = total_precip)|>
  select(-regiontype, -sizerank, -statename, -date, -state,)
zillow_noaa <- zillow_noaa %>%
  rename_with(tolower)
glimpse(zillow_noaa)

# 1. Collapse zillow_noaa to 1 row per county-month so the join is strictly 1-to-1
zillow_noaa_monthly <- zillow_noaa |>
  mutate(fips = paste0(statecodefips, municipalcodefips)) |>
  group_by(fips, year, month) |>
  summarise(
    regionid         = first(regionid),
    metro            = first(metro),
    zhvi             = first(zhvi),
    med_pct_cut      = first(med_pct_cut),
    n_listings       = first(n_listings),
    mean_total_precip = mean(total_precip, na.rm = TRUE),
    max_single_precip = max(max_precip, na.rm = TRUE),
    n_weather_stations = sum(!is.na(station_id)),
    .groups = "drop"
  )

# 2. Left join onto bps_sf_monthly (keeps exact 174 rows, zero repeated permit counts)
bps_noaa <- bps_sf_monthly |>
  left_join(
    zillow_noaa_monthly,
    by = c("fips", "year", "month")
  )

