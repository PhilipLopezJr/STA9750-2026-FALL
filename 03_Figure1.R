library(tidyverse)
library(tidycensus)
library(sf)
library(scales)

options(tigris_use_cache = TRUE)

# 1. Pull state-level Puerto Rican population for the contiguous U.S. (48 states + DC)
us_pr_conus <- get_acs(
  geography = "state",
  variables = c(pr_pop = "B03001_005"),
  year = 2023,
  survey = "acs5",
  geometry = TRUE,
  output = "wide"
) |>
  filter(
    as.numeric(GEOID) <= 56,      # Excludes Puerto Rico ("72") and all U.S. territories
    !GEOID %in% c("02", "15")     # Excludes Alaska ("02") and Hawaii ("15")
  ) |>
  # Project to NAD83 / Conus Albers (meters) for accurate contiguous U.S. area & clean map projection
  st_transform(5070) |>
  mutate(
    area_sq_mi = as.numeric(st_area(geometry)) / 2589988.11, # Convert sq meters to sq miles
    pr_density = pr_popE / area_sq_mi
  )

# 2. Plot the choropleth map (Blue Gradient)
ggplot(us_pr_conus) +
  geom_sf(aes(fill = pr_density), color = "grey75", linewidth = 0.25) +
  scale_fill_distiller(
    palette = "Blues",
    direction = 1,
    trans = "sqrt", # Square-root scale highlights variation across high- and low-density states
    labels = label_comma(accuracy = 0.1),
    name = "Puerto Rican\nResidents / sq. mi."
  ) +
  labs(
    title = "Puerto Rican Population Density Across the Contiguous United States",
    subtitle = "Estimated Puerto Rican residents per square mile by state (48 contiguous states & D.C.)",
    caption = "Source: U.S. Census Bureau ACS 5-Year Estimates (Table B03001_005)"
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
