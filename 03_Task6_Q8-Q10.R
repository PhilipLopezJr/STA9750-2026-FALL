#Q8***************************************************************************
library(tidyverse)
library(sf)

# Auto-detect NTA columns from nyc_nta
nta_name_col <- grep("ntaname", names(nyc_nta), ignore.case = TRUE, value = TRUE)
nta_code_col <- grep("nta2020|ntacode", names(nyc_nta), ignore.case = TRUE, value = TRUE)
boro_col     <- grep("boroname", names(nyc_nta), ignore.case = TRUE, value = TRUE)

# 1. Convert PLUTO lots with valid coordinates & positive floor counts to sf points
# (Reuse pluto_sf from Q2 if already in memory, or build cleanly here)
q8_lots_sf <- pluto_df |>
  mutate(
    numfloors = as.numeric(numfloors),
    latitude  = as.numeric(latitude),
    longitude = as.numeric(longitude)
  ) |>
  filter(!is.na(numfloors), numfloors > 0, !is.na(latitude), !is.na(longitude)) |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
  st_transform(st_crs(nyc_nta))

# 2. Spatially join to NTAs and summarize height metrics per neighborhood
q8_nta_heights <- q8_lots_sf |>
  select(bbl, numfloors) |>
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
    n_buildings    = n(),
    max_floors     = max(numfloors, na.rm = TRUE),
    mean_floors    = mean(numfloors, na.rm = TRUE),
    n_highrises    = sum(numfloors >= 20, na.rm = TRUE),
    .groups = "drop"
  ) |>
  # Require at least 25 buildings to avoid single-building park/infrastructure NTAs
  filter(n_buildings >= 25) |>
  arrange(desc(mean_floors), desc(max_floors))

# Top 10 by average building height & Top 10 by tallest single building
q8_top_avg <- q8_nta_heights |> slice_max(order_by = mean_floors, n = 10, with_ties = FALSE)
q8_top_max <- q8_nta_heights |> slice_max(order_by = max_floors, n = 5, with_ties = FALSE)

q8_winner_avg <- q8_top_avg |> slice(1)
q8_winner_max <- q8_top_max |> slice(1)

#Create 3d map
library(tidyverse)
library(sf)
library(mapdeck)

# 1. Prepare WGS84 (EPSG:4326) sf object with height elevation & blue palette
nta_code_col <- grep("nta2020|ntacode", names(nyc_nta), ignore.case = TRUE, value = TRUE)

q8_3d_sf <- nyc_nta |>
  rename(nta_code = all_of(nta_code_col)) |>
  left_join(q8_nta_heights, by = "nta_code") |>
  st_transform(4326) |>
  # Cast MULTIPOLYGON to POLYGON so mapdeck extrudes every island/sub-polygon cleanly
  st_cast("POLYGON") |>
  mutate(
    mean_floors = replace_na(mean_floors, 0),
    max_floors  = replace_na(max_floors, 0),
    # Scale floor count to meters so 3D extrusion is visually dramatic across NYC
    elevation_m = mean_floors * 350,
    tooltip = paste0(
      "<b>", nta_name, "</b> (", borough, ")<br>",
      "Avg. Building Height: ", round(mean_floors, 1), " floors<br>",
      "Tallest Building: ", max_floors, " floors<br>",
      "High-Rises (20+ floors): ", replace_na(n_highrises, 0)
    )
  )

# 2. Render interactive 3D extruded map (no Mapbox token required when using Carto basemap)
mapdeck(
  style = "https://cartocdn.com",
  location = c(-73.97, 40.73),
  zoom = 10.2,
  pitch = 52,   # Tilts camera into 3D perspective
  bearing = -20 # Rotates slightly so Manhattan's skyline spine is clearly visible
) |>
  add_polygon(
    data = q8_3d_sf,
    fill_colour = "mean_floors",
    elevation = "elevation_m",
    palette = "blues",
    tooltip = "tooltip",
    update_view = FALSE
  )

#Q9**********************************************************************
library(tidyverse)
library(sf)
library(scales)

# Auto-detect total population, NTA name, and borough columns in nyc_nta_pop
tot_pop_col  <- grep("^total_pop", names(nyc_nta_pop), value = TRUE)
nta_name_col <- grep("ntaname|nta_name", names(nyc_nta_pop), ignore.case = TRUE, value = TRUE)
boro_col     <- grep("boroname|borough", names(nyc_nta_pop), ignore.case = TRUE, value = TRUE)

# 1. Project to NY State Plane (EPSG:2263) for exact area in square miles & compute density
q9_nta_density <- nyc_nta_pop |>
  st_transform(2263) |>
  rename(
    tot_pop  = all_of(tot_pop_col),
    nta_name = all_of(nta_name_col),
    borough  = all_of(boro_col)
  ) |>
  mutate(
    area_sq_mi  = as.numeric(st_area(geometry)) / 27878400, # 1 sq mi = 27,878,400 sq ft
    pop_density = ifelse(tot_pop > 0, tot_pop / area_sq_mi, NA_real_)
  )

# 2. Compute borough-level overall & median neighborhood density for summary prose
q9_boro_summary <- q9_nta_density |>
  st_drop_geometry() |>
  filter(!is.na(pop_density)) |>
  group_by(borough) |>
  summarize(
    total_pop       = sum(tot_pop, na.rm = TRUE),
    total_sq_mi     = sum(area_sq_mi, na.rm = TRUE),
    overall_density = total_pop / total_sq_mi,
    median_nta_dens = median(pop_density, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(desc(overall_density))

q9_top_nta <- q9_nta_density |>
  st_drop_geometry() |>
  filter(!is.na(pop_density)) |>
  slice_max(order_by = pop_density, n = 1, with_ties = FALSE)

#Create 2D density map
library(tidyverse)
library(sf)
library(scales)

ggplot(q9_nta_density) +
  geom_sf(aes(fill = pop_density), color = "grey75", linewidth = 0.15) +
  scale_fill_distiller(
    palette = "Reds",
    direction = 1,
    trans = "sqrt", # Square-root scale highlights neighborhood variation across dense & sparse areas
    labels = label_comma(),
    na.value = "grey90",
    name = "Residents /\nsq. mi."
  ) +
  labs(
    title = "Population Density Across New York City Neighborhoods",
    subtitle = "Total residents per square mile by 2020 Neighborhood Tabulation Area (parks & airports in grey)",
    caption = "Source: U.S. Census Bureau ACS 5-Year Estimates & NYC Department of City Planning"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(face = "bold", size = 14, margin = margin(b = 4)),
    plot.subtitle = element_text(size = 10, color = "grey30", margin = margin(b = 10)),
    plot.caption = element_text(hjust = 0, size = 8.5, color = "grey45", margin = margin(t = 10)),
    plot.caption.position = "plot",
    legend.position = "right",
    legend.title = element_text(face = "bold", size = 9),
    legend.text = element_text(size = 8),
    plot.margin = margin(12, 12, 12, 12)
  )

#Q10***********************************************************************
library(tidyverse)
library(sf)
library(scales)

# 1. Aggregate commercial & total building floor area by 2020 Census Tract
q10_pluto_tracts <- pluto_df |>
  filter(!is.na(bct2020)) |>
  mutate(
    comarea  = replace_na(as.numeric(comarea), 0),
    bldgarea = replace_na(as.numeric(bldgarea), 0),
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
  group_by(GEOID) |>
  summarize(
    total_com_sqft  = sum(comarea, na.rm = TRUE),
    total_bldg_sqft = sum(bldgarea, na.rm = TRUE),
    .groups = "drop"
  )

# 2. Join back to nyc_tracts geometry and classify tracts at the >= 75% threshold
q10_map_sf <- nyc_tracts |>
  left_join(q10_pluto_tracts, by = "GEOID") |>
  mutate(
    com_share = ifelse(
      !is.na(total_bldg_sqft) & total_bldg_sqft > 0,
      total_com_sqft / total_bldg_sqft,
      0
    ),
    area_type = ifelse(
      com_share >= 0.75,
      "Primarily Commercial (≥ 75%)",
      "Not Primarily Commercial (< 75%)"
    ) |>
      factor(levels = c("Primarily Commercial (≥ 75%)", "Not Primarily Commercial (< 75%)"))
  )

# 3. Compute citywide headline totals for inline Quarto text
q10_summary <- q10_map_sf |>
  st_drop_geometry() |>
  summarize(
    com_tracts    = sum(area_type == "Primarily Commercial (≥ 75%)", na.rm = TRUE),
    com_residents = sum(total_pop[area_type == "Primarily Commercial (≥ 75%)"], na.rm = TRUE),
    nyc_residents = sum(total_pop, na.rm = TRUE),
    pct_of_nyc    = com_residents / nyc_residents
  )

#Create 2D binary map
ggplot(q10_map_sf) +
  geom_sf(aes(fill = area_type), color = "grey75", linewidth = 0.08) +
  scale_fill_manual(
    values = c(
      "Primarily Commercial (≥ 75%)"     = "#1F618D",
      "Not Primarily Commercial (< 75%)" = "#E5E8E8"
    ),
    name = "Tract Classification"
  ) +
  labs(
    title = "Primarily Commercial Areas Across New York City",
    subtitle = "Census tracts where commercial floor area accounts for at least 75% of total building area",
    caption = "Source: U.S. Census Bureau ACS 5-Year Estimates & NYC OpenData PLUTO (comarea / bldgarea)"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(face = "bold", size = 14, margin = margin(b = 4)),
    plot.subtitle = element_text(size = 10, color = "grey30", margin = margin(b = 10)),
    plot.caption = element_text(hjust = 0, size = 8.5, color = "grey45", margin = margin(t = 10)),
    plot.caption.position = "plot",
    legend.position = "right",
    legend.title = element_text(face = "bold", size = 9),
    legend.text = element_text(size = 8.5),
    plot.margin = margin(12, 12, 12, 12)
  )

#Calculate totals for each area
library(tidyverse)
library(sf)
library(scales)
library(gt)

# 1. Summarize tract count, resident count, and population share for both categories
q10_category_totals <- q10_map_sf |>
  st_drop_geometry() |>
  group_by(area_type) |>
  summarize(
    n_tracts  = n(),
    residents = sum(total_pop, na.rm = TRUE),
    .groups   = "drop"
  ) |>
  mutate(
    pct_of_nyc = residents / sum(residents)
  )

# Store individual category rows for easy inline Quarto referencing
q10_com     <- q10_category_totals |> filter(area_type == "Primarily Commercial (≥ 75%)")
q10_non_com <- q10_category_totals |> filter(area_type == "Not Primarily Commercial (< 75%)")

#Create table
q10_category_totals |>
  gt() |>
  tab_header(
    title = md("**NYC Population by Commercial Area Classification**"),
    subtitle = "Census tracts where commercial floor area is >= 75% vs. < 75% of total building area"
  ) |>
  cols_label(
    area_type  = "Area Classification",
    n_tracts   = "Census Tracts",
    residents  = "Total Residents",
    pct_of_nyc = "Share of NYC Population"
  ) |>
  fmt_number(columns = c(n_tracts, residents), decimals = 0) |>
  fmt_percent(columns = pct_of_nyc, decimals = 2) |>
  tab_style(
    style = list(cell_fill(color = "#D6EAF8"), cell_text(weight = "bold")),
    locations = cells_body(rows = 1)
  ) |>
  tab_source_note("Source: U.S. Census Bureau ACS 5-Year Estimates & NYC OpenData PLUTO")
