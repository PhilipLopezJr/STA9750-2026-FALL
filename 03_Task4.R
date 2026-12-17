library(tidyverse)
library(sf)

# Ensure both sf objects share the exact same CRS
nyc_tracts_aligned <- st_transform(nyc_tracts, st_crs(nyc_nta))

nta_population <- nyc_tracts_aligned |>
  # 1. Assign each tract to the NTA with the largest overlapping area
  st_join(nyc_nta, join = st_intersects, largest = TRUE) |>
  
  # 2. Drop tract geometry so standard dplyr grouping/summarizing runs cleanly
  st_drop_geometry() |>
  
  # 3. Group by NTA identifier(s) and sum your population estimates
  # (Adjust column names below to match your exact NTA & tidycensus column names)
  group_by(NTA2020, NTAName, BoroName) |>
  summarize(
    total_pop = sum(total_pop, na.rm = TRUE),
    puerto_rican = sum(puerto_rican, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    pop_pct = puerto_rican / total_pop
  )

# 4. Reconnect the aggregated counts back to the NTA polygons
# Keep nyc_nta on the left so the output remains an sf object with NTA geometry
nyc_nta_pop <- nyc_nta |>
  left_join(nta_population, by = c("NTA2020", "NTAName", "BoroName"))

#Create population density map
library(tidyverse)
library(sf)
library(scales)

# 1. Calculate NTA land area and Puerto Rican population density
nyc_nta_density <- nyc_nta_pop |>
  st_transform(2263) |>
  mutate(
    # Calculate area in square miles (1 sq mile = 27,878,400 sq feet)
    area_sq_mi = as.numeric(st_area(geometry)) / 27878400,
    # Calculate Puerto Rican population per square mile
    puerto_rican_density = puerto_rican / area_sq_mi
  )

# 2. Plot the choropleth map with a blue gradient
ggplot(nyc_nta_density) +
  geom_sf(aes(fill = puerto_rican_density), color = "grey75", linewidth = 0.15) +
  scale_fill_distiller(
    palette = "Blues",
    direction = 1, # 1 = light blue (low) to dark navy blue (high)
    trans = "sqrt",
    labels = label_comma(),
    na.value = "grey90",
    name = "Puerto Rican\nResidents / sq. mi."
  ) +
  labs(
    title = "Puerto Rican Population Density Across NYC Neighborhoods",
    subtitle = "Estimated Puerto Rican residents per square mile by 2020 Neighborhood Tabulation Area (NTA)",
    caption = "Source: U.S. Census Bureau ACS 5-Year Estimates & NYC Department of City Planning"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(face = "bold", size = 14, margin = margin(b = 4)),
    plot.subtitle = element_text(size = 10, color = "grey30", margin = margin(b = 10)),
    plot.caption = element_text(size = 8, color = "grey50", margin = margin(t = 10)),
    legend.position = "right",
    legend.title = element_text(face = "bold", size = 9),
    legend.text = element_text(size = 8),
    plot.margin = margin(12, 12, 12, 12)
  )

