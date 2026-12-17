DATA_DIR <- fs::path("data", "mp03")
fs::dir_create(DATA_DIR, recurse = TRUE)
NYC_TRACT_CACHE <- fs::path(DATA_DIR, "nyc_tract_puerto_rican_2024.rds")

nyc_counties <- c("New York", "Kings", "Queens", "Bronx", "Richmond")
# Alternatively, using FIPS codes: c("061", "047", "081", "005", "085")

if (!fs::file_exists(NYC_TRACT_CACHE)) {
  nyc_tracts <- get_acs(
    geography = "tract",
    variables = c(
      total_pop = "B01003_001",
      puerto_rican = "B03001_005"
    ),
    state = "NY",
    county = nyc_counties,
    year = 2024,
    survey = "acs5",
    output = "wide",
    geometry = TRUE,
    cb = TRUE
  ) |>
    select(-ends_with("M")) |>
    rename_with(~ str_remove(.x, "E$"), ends_with("E"))
  
  write_rds(nyc_tracts, NYC_TRACT_CACHE)
}

nyc_tracts <- read_rds(NYC_TRACT_CACHE); nyc_tracts


#Create table
library(gt)
library(sf)
library(tidyverse)

nyc_tracts |>
  # Remove spatial geometry to speed up grouping and summarizing
  st_drop_geometry() |>
  # Map the 5-digit state+county FIPS prefix of GEOID to NYC borough names
  mutate(
    borough = case_match(
      str_sub(GEOID, 1, 5),
      "36005" ~ "The Bronx",
      "36047" ~ "Brooklyn",
      "36061" ~ "Manhattan",
      "36081" ~ "Queens",
      "36085" ~ "Staten Island"
    )
  ) |>
  # Aggregate tract-level counts to the borough level
  group_by(borough) |>
  summarize(
    puerto_rican = sum(puerto_rican, na.rm = TRUE),
    total_pop = sum(total_pop, na.rm = TRUE),
    .groups = "drop"
  ) |>
  # Calculate borough-wide Puerto Rican population share after summing counts
  mutate(pop_pct = puerto_rican / total_pop) |>
  # Sort rows from highest to lowest Puerto Rican population
  arrange(desc(puerto_rican)) |>
  # Build and format the gt summary table
  gt() |>
  tab_header(
    title = "NYC Puerto Rican Population by Borough",
    subtitle = "2020–2024 5-Year ACS Estimates"
  ) |>
  # Rename columns for cleaner display headers
  cols_label(
    borough = "Borough",
    puerto_rican = "Puerto Rican Population",
    total_pop = "Total Population",
    pop_pct = "Population Percentage"
  ) |>
  # Format population counts with comma separators and no decimals
  fmt_number(
    columns = c(puerto_rican, total_pop),
    decimals = 0
  ) |>
  # Format population share as a percentage with two decimal places
  fmt_percent(
    columns = pop_pct,
    decimals = 2
  ) |>
  # Apply a descending blue gradient to the Puerto Rican population column
  data_color(
    columns = puerto_rican,
    palette = c("#eff3ff", "#2171b5")
  ) |>
  # Add the All Boroughs grand total row at the bottom
  grand_summary_rows(
    columns = c(puerto_rican, total_pop),
    fns = list(`All Boroughs` = ~ sum(., na.rm = TRUE)),
    fmt = ~ fmt_number(., decimals = 0)
  ) |>
  grand_summary_rows(
    columns = pop_pct,
    fns = list(`All Boroughs` = ~ sum(puerto_rican, na.rm = TRUE) / sum(total_pop, na.rm = TRUE)),
    fmt = ~ fmt_percent(., decimals = 2)
  ) |>
  # Color the entire All Boroughs summary row light red
  tab_style(
    style = list(
      cell_fill(color = "#EC7063"),
      cell_text(weight = "bold")
    ),
    locations = list(
      cells_grand_summary(),
      cells_stub_grand_summary()
    )
  )


