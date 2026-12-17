#Q1
library(gt)
library(tidyverse)
library(sf)

# 1. Aggregate total office floor area by 2020 Census Tract (bct2020)
q1_office_tracts <- pluto_df |>
  filter(!is.na(bct2020)) |>
  mutate(
    officearea = replace_na(as.numeric(officearea), 0),
    # Convert NYC 7-digit bct2020 (e.g., "1009600") to 11-digit Census GEOID ("36061009600")
    county_fips = case_match(
      substr(bct2020, 1, 1),
      "1" ~ "061", # Manhattan
      "2" ~ "005", # Bronx
      "3" ~ "047", # Brooklyn
      "4" ~ "081", # Queens
      "5" ~ "085"  # Staten Island
    ),
    GEOID = paste0("36", county_fips, substr(bct2020, 2, 7))
  ) |>
  group_by(bct2020, GEOID, borough) |>
  summarize(
    total_office_sqft = sum(officearea, na.rm = TRUE),
    n_lots = n(),
    .groups = "drop"
  ) |>
  arrange(desc(total_office_sqft))

# 2. Join with your nyc_tracts table (without geometry) to get the Census Tract NAME
q1_top_tracts <- q1_office_tracts |>
  left_join(
    nyc_tracts |> st_drop_geometry() |> select(GEOID, NAM),
    by = "GEOID"
  )

#Create table
q1_top_tracts |>
  slice_head(n = 5) |>
  mutate(
    Rank = row_number(),
    borough = case_match(
      borough,
      "MN" ~ "Manhattan",
      "BK" ~ "Brooklyn",
      "QN" ~ "Queens",
      "BX" ~ "Bronx",
      "SI" ~ "Staten Island"
    ),
    office_millions = total_office_sqft / 1e6
  ) |>
  select(Rank, bct2020, NAM, borough, n_lots, total_office_sqft) |>
  gt() |>
  tab_header(
    title = md("**Top 5 NYC Census Tracts by Office Floor Area**"),
    subtitle = "Aggregated from NYC Department of City Planning PLUTO Data"
  ) |>
  cols_label(
    Rank = "Rank",
    bct2020 = "NYC Tract ID",
    NAM = "Census Tract",
    borough = "Borough",
    n_lots = "Tax Lots",
    total_office_sqft = "Office Floor Area (sq. ft.)"
  ) |>
  fmt_number(columns = c(n_lots, total_office_sqft), decimals = 0) |>
  tab_style(
    style = list(cell_fill(color = "lightgreen"), cell_text(weight = "bold")),
    locations = cells_body(rows = 1)
  ) |>
  tab_source_note("Source: NYC OpenData PLUTO (64uk-42ks)")

library(tidyverse)
library(sf)
library(gt)

# 1. Build a clean Tract-to-NTA lookup table using largest overlapping area
tract_to_nta <- nyc_tracts |>
  st_transform(st_crs(nyc_nta)) |>
  st_join(nyc_nta |> select(NTA2020, NTAName), join = st_intersects, largest = TRUE) |>
  st_drop_geometry() |>
  select(GEOID, NAM, NTAName)

# 2. Join neighborhood names onto your Q1 office area results
q1_top_tracts <- q1_office_tracts |>
  left_join(tract_to_nta, by = "GEOID") |>
  arrange(desc(total_office_sqft))

q1_top_tracts |>
  slice_head(n = 5) |>
  mutate(
    Rank = row_number(),
    borough = case_match(
      borough,
      "MN" ~ "Manhattan",
      "BK" ~ "Brooklyn",
      "QN" ~ "Queens",
      "BX" ~ "Bronx",
      "SI" ~ "Staten Island"
    ),
    # Clean up the verbose tidycensus NAME (e.g., "Census Tract 96; New York County; New York" -> "Census Tract 96")
    tract_label = str_extract(NAM, "^[^;,]+")
  ) |>
  select(Rank, tract_label, NTAName, borough, total_office_sqft) |>
  gt() |>
  tab_header(
    title = md("**Top 5 NYC Census Tracts by Office Floor Area**"),
    subtitle = "Matched to 2020 Neighborhood Tabulation Areas (NTAs)"
  ) |>
  cols_label(
    Rank = "Rank",
    tract_label = "Census Tract",
    NTAName = "Neighborhood (NTA)",
    borough = "Borough",
    total_office_sqft = "Office Floor Area (sq. ft.)"
  ) |>
  fmt_number(columns = total_office_sqft, decimals = 0) |>
  tab_style(
    style = list(cell_fill(color = "lightgreen"), cell_text(weight = "bold")),
    locations = cells_body(rows = 1)
  ) |>
  tab_source_note("Source: NYC OpenData PLUTO & NYC Department of City Planning 2020 NTAs")

#Q2*******************************************************************************
library(tidyverse)
library(sf)

# Auto-detect NTA name, code, and borough columns so it works regardless of casing/year
nta_name_col <- grep("ntaname", names(nyc_nta), ignore.case = TRUE, value = TRUE)[1]
nta_code_col <- grep("nta2020|ntacode", names(nyc_nta), ignore.case = TRUE, value = TRUE)[1]
boro_col     <- grep("boroname", names(nyc_nta), ignore.case = TRUE, value = TRUE)[1]

# 1. Convert PLUTO lots with valid coordinates to sf points (WGS84 / EPSG:4326)
pluto_sf <- pluto_df |>
  mutate(
    unitsres  = replace_na(as.numeric(unitsres), 0),
    latitude  = as.numeric(latitude),
    longitude = as.numeric(longitude)
  ) |>
  filter(!is.na(latitude), !is.na(longitude)) |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) |>
  st_transform(st_crs(nyc_nta))

# 2. Spatially join each tax lot point to its containing NTA and sum residential units
q2_nta_units <- pluto_sf |>
  select(bbl, unitsres) |>
  st_join(
    nyc_nta |> select(all_of(c(nta_code_col, nta_name_col, boro_col))),
    join = st_intersects,
    left = FALSE
  ) |>
  st_drop_geometry() |>
  rename(
    nta_code = all_of(nta_code_col),
    nta_name = all_of(nta_name_col),
    borough  = all_of(boro_col)
  ) |>
  group_by(nta_code, nta_name, borough) |>
  summarize(
    total_res_units = sum(unitsres, na.rm = TRUE),
    n_lots = n(),
    .groups = "drop"
  ) |>
  arrange(desc(total_res_units))

# Store top neighborhood for inline citation
q2_winner <- q2_nta_units |> slice(1)

#Create table
library(gt)

q2_nta_units |>
  slice_head(n = 5) |>
  mutate(Rank = row_number()) |>
  select(Rank, nta_name, borough, n_lots, total_res_units) |>
  gt() |>
  tab_header(
    title = md("**Top 5 NYC Neighborhoods (NTAs) by Residential Units**"),
    subtitle = "Total residential units aggregated from NYC PLUTO tax lots"
  ) |>
  cols_label(
    Rank = "Rank",
    nta_name = "Neighborhood (NTA)",
    borough = "Borough",
    n_lots = "Tax Lots",
    total_res_units = "Residential Units"
  ) |>
  fmt_number(columns = c(n_lots, total_res_units), decimals = 0) |>
  tab_style(
    style = list(cell_fill(color = "lightgreen"), cell_text(weight = "bold")),
    locations = cells_body(rows = 1)
  ) |>
  tab_source_note("Source: NYC OpenData PLUTO (64uk-42ks) & NYC DCP Neighborhood Tabulation Areas")

#Q3******************************************************************************

library(tidyverse)
library(sf)

# 1. Aggregate PLUTO residential floor area and residential units by 2020 Census Tract
q3_pluto_tracts <- pluto_df |>
  filter(!is.na(bct2020)) |>
  mutate(
    resarea  = replace_na(as.numeric(resarea), 0),
    unitsres = replace_na(as.numeric(unitsres), 0),
    county_fips = case_match(
      substr(bct2020, 1, 1),
      "1" ~ "061", # Manhattan
      "2" ~ "005", # Bronx
      "3" ~ "047", # Brooklyn
      "4" ~ "081", # Queens
      "5" ~ "085"  # Staten Island
    ),
    GEOID = paste0("36", county_fips, substr(bct2020, 2, 7))
  ) |>
  group_by(bct2020, GEOID) |>
  summarize(
    total_res_sqft  = sum(resarea, na.rm = TRUE),
    total_res_units = sum(unitsres, na.rm = TRUE),
    .groups = "drop"
  )

# 2. Join with ACS tract population and tract_to_nta neighborhood labels
q3_density <- nyc_tracts |>
  st_drop_geometry() |>
  select(GEOID, NAM, total_pop) |>
  inner_join(q3_pluto_tracts, by = "GEOID") |>
  left_join(tract_to_nta |> select(GEOID, NTAName), by = "GEOID") |>
  # Exclude non-residential / institutional group-quarters tracts with negligible housing stock
  filter(total_pop > 100, total_res_units >= 50, total_res_sqft >= 10000) |>
  mutate(
    pop_per_sqft = total_pop / total_res_sqft,
    pop_per_unit = total_pop / total_res_units,
    tract_short  = str_extract(NAM, "^[^;,]+") |> str_replace("Census Tract ", "Tract "),
    tract_label  = paste0(tract_short, "\n(", NTAName, ")")
  )

# 3. Top 3 under each definition
top3_sqft <- q3_density |>
  slice_max(order_by = pop_per_sqft, n = 3, with_ties = FALSE) |>
  mutate(metric = "Population per Sq. Ft. of Residential Space", value = pop_per_sqft)

top3_unit <- q3_density |>
  slice_max(order_by = pop_per_unit, n = 3, with_ties = FALSE) |>
  mutate(metric = "Population per Residential Unit", value = pop_per_unit)

# Combine for unified color mapping & side-by-side plotting
q3_plot_df <- bind_rows(top3_sqft, top3_unit)

# Store #1 winners for inline Quarto text
q3_winner_sqft <- top3_sqft |> slice(1)
q3_winner_unit <- top3_unit |> slice(1)

#Create side-by-side bubble chart
library(scales)
library(tidytext) # For reorder_within() + scale_y_reordered()

ggplot(
  q3_plot_df,
  aes(
    x = value,
    y = reorder_within(tract_label, value, metric),
    size = total_pop,
    color = tract_label
  )
) +
  geom_point(alpha = 0.85) +
  geom_text(
    aes(label = ifelse(
      metric == "Population per Residential Unit",
      number(value, accuracy = 0.01),
      number(value, accuracy = 0.001)
    )),
    size = 3.2,
    fontface = "bold",
    color = "grey15",
    hjust = -0.35,
    show.legend = FALSE
  ) +
  facet_wrap(~ metric, scales = "free") +
  scale_y_reordered() +
  scale_x_continuous(expand = expansion(mult = c(0.1, 0.28))) +
  scale_size_continuous(range = c(5, 13), labels = label_comma(), name = "Total Tract\nPopulation") +
  scale_color_brewer(palette = "Dark2", guide = "none") + # Unique color per tract contender
  labs(
    title = "Top 3 Most Densely Populated NYC Census Tracts by Housing Metric",
    subtitle = "Comparing residents per sq. ft. of residential area vs. residents per residential unit (bubble size = total population)",
    x = "Density Value",
    y = NULL,
    caption = "Source: U.S. Census Bureau ACS 5-Year Estimates & NYC OpenData PLUTO (tracts with >= 50 residential units)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 9.5, color = "grey30", margin = margin(b = 10)),
    strip.text = element_text(face = "bold", size = 10.5),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

