#Q4************************************************
library(tidyverse)
library(sf)
library(scales)

# Replace `cbsa_pop` with the exact object name from Task 1 if different
q4_top5_cbsa <- cbsa_pop |>
  st_drop_geometry() |>
  # Exclude New York-Newark-Jersey City (GEOID 35620)
  filter(GEOID != "35620") |>
  # Exclude Puerto Rico CBSAs so results reflect U.S. mainland metro areas
  # (Remove the line below if your assignment includes Puerto Rico CBSAs)
  filter(!str_detect(NAM, ", PR")) |>
  filter(total_pop > 0) |>
  mutate(
    pr_share = puerto_rican / total_pop,
    # Clean CBSA name for readable x-axis labels (e.g., "Springfield, MA Metro Area" -> "Springfield, MA")
    metro_short = str_remove(NAM, " Metro Area$| Micro Area$") |>
      str_replace("-.*", paste0(", ", str_extract(NAM, "[A-Z]{2}(-[A-Z]{2})*")))
  ) |>
  slice_max(order_by = pr_share, n = 5, with_ties = FALSE) |>
  arrange(desc(pr_share))

# Store #1 non-NYC metro area for inline prose
q4_winner <- q4_top5_cbsa |> slice(1)

#Create bar graph
ggplot(
  q4_top5_cbsa,
  aes(x = fct_reorder(metro_short, pr_share, .desc = TRUE), y = pr_share, fill = pr_share)
) +
  geom_col(width = 0.62, color = "grey30", linewidth = 0.3) +
  geom_text(
    aes(label = percent(pr_share, accuracy = 0.1)),
    vjust = -0.5,
    fontface = "bold",
    size = 3.8,
    color = "grey15"
  ) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.14))
  ) +
  scale_fill_distiller(
    palette = "Blues",
    direction = 1,
    labels = percent_format(accuracy = 0.1),
    name = "Puerto Rican\nShare (%)"
  ) +
  labs(
    title = "Top 5 Non-NYC Metro Areas by Puerto Rican Population Share",
    subtitle = "Percentage of total metropolitan population identifying as Puerto Rican (U.S. Mainland CBSAs)",
    x = "Metropolitan Statistical Area (CBSA)",
    y = "Share of Total Population",
    caption = "Source: U.S. Census Bureau ACS 5-Year Estimates"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 9.5, color = "grey30", margin = margin(b = 10)),
    axis.text.x = element_text(face = "bold", size = 9.5),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )

#Q5**********************************************
library(tidyverse)
library(tidycensus)
library(scales)

# Pull high-level demographic/origin distribution for the City of Orlando, FL
# (Use geography = "cbsa", GEOID = "36740" if you prefer the entire Orlando metro area)
q5_orlando_raw <- get_acs(
  geography = "place",
  state = "FL",
  variables = c(
    total_pop   = "DP05_0001",
    hispanic    = "DP05_0076", # Hispanic or Latino (of any race)
    white_nh    = "DP05_0082", # Non-Hispanic White alone
    black_nh    = "DP05_0083", # Non-Hispanic Black or African American alone
    asian_nh    = "DP05_0085", # Non-Hispanic Asian alone
    two_plus_nh = "DP05_0088"  # Non-Hispanic Two or More Races
  ),
  year = 2023,
  survey = "acs5",
  output = "wide"
) |>
  filter(str_detect(NAME, "^Orlando city, Florida"))

# Reshape into a tidy, not-too-granular summary table
q5_orlando_dist <- tibble(
  group = c(
    "Hispanic or Latino (incl. Puerto Rican)",
    "White (Non-Hispanic)",
    "Black or African American (Non-Hispanic)",
    "Asian (Non-Hispanic)",
    "Two or More Races / Other (Non-Hispanic)"
  ),
  estimate = c(
    q5_orlando_raw$hispanicE,
    q5_orlando_raw$white_nhE,
    q5_orlando_raw$black_nhE,
    q5_orlando_raw$asian_nhE,
    q5_orlando_raw$total_popE - (
      q5_orlando_raw$hispanicE + q5_orlando_raw$white_nhE +
        q5_orlando_raw$black_nhE + q5_orlando_raw$asian_nhE
    )
  )
) |>
  mutate(
    share = estimate / q5_orlando_raw$total_popE
  ) |>
  arrange(desc(share))

# Also pull Puerto Rican share specifically within Orlando city for context
q5_orlando_pr <- get_acs(
  geography = "place",
  state = "FL",
  variables = c(total = "B03001_001", pr = "B03001_005"),
  year = 2023,
  survey = "acs5",
  output = "wide"
) |>
  filter(str_detect(NAME, "^Orlando city, Florida")) |>
  mutate(pr_share = prE / totalE)

#Create horizontal bar chart
ggplot(
  q5_orlando_dist,
  aes(x = share, y = fct_reorder(group, share), fill = share)
) +
  geom_col(width = 0.6, color = "grey30", linewidth = 0.3) +
  geom_text(
    aes(label = paste0(percent(share, accuracy = 0.1), " (", comma(estimate), ")")),
    hjust = -0.08,
    fontface = "bold",
    size = 3.5,
    color = "grey15"
  ) +
  scale_x_continuous(
    labels = percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.32))
  ) +
  scale_fill_distiller(palette = "Blues", direction = 1, guide = "none") +
  labs(
    title = "Demographics by Race in Orlando, FL",
    subtitle = "Share of citywide population by major racial and Hispanic/Latino origin group",
    x = "Share of Total Population",
    y = NULL,
    caption = "Source: U.S. Census Bureau ACS 5-Year Estimates"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 9.5, color = "grey30", margin = margin(b = 10)),
    axis.text.y = element_text(face = "bold", size = 9.5),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

#Q6***********************************************************************************

library(tidyverse)
library(tidycensus)
library(sf)
library(scales)

# Auto-detect the Puerto Rican & total population columns in cbsa_pop
cbsa_pr_col  <- grep("^pr_pop|^puerto_rican", names(cbsa_pop), value = TRUE)
cbsa_tot_col <- grep("^total_pop", names(cbsa_pop), value = TRUE)

# 1. Get the national denominator: total U.S. residents who are Puerto Rican
q6_us_pr <- get_acs(
  geography = "us",
  variables = c(us_pr_pop = "B03001_005"),
  year = 2023,
  survey = "acs5",
  output = "wide"
) |>
  pull(us_pr_popE)

# 2. NYC proper (5 boroughs) share of all U.S. Puerto Ricans (using nyc_tracts$puerto_rican)
q6_nyc_city_pr <- nyc_tracts |>
  st_drop_geometry() |>
  summarize(pr_pop = sum(puerto_rican, na.rm = TRUE)) |>
  mutate(
    area = "New York City (5 Boroughs)",
    pct_of_us_pr = pr_pop / q6_us_pr
  )

# 3. NYC Metro Area (CBSA 35620) & Top 5 Other Major U.S. Metro Areas
q6_metros <- cbsa_pop |>
  st_drop_geometry() |>
  rename(
    pr_pop    = all_of(cbsa_pr_col),
    total_pop = all_of(cbsa_tot_col)
  ) |>
  filter(!str_detect(NAM, ", PR")) |>
  mutate(
    is_nyc = (GEOID == "35620"),
    metro_label = case_when(
      GEOID == "35620" ~ "New York-Newark-Jersey City, NY-NJ-PA (NYC Metro)",
      TRUE ~ str_remove(NAM, " Metro Area$| Micro Area$")
    ),
    pct_of_us_pr = pr_pop / q6_us_pr
  )

q6_nyc_metro <- q6_metros |> filter(is_nyc)

q6_other_top5 <- q6_metros |>
  filter(!is_nyc) |>
  slice_max(order_by = pr_pop, n = 5, with_ties = FALSE)

# Combine NYC Metro + Top 5 Other Major Metros for the summary table
q6_table_df <- bind_rows(q6_nyc_metro, q6_other_top5) |>
  select(metro_label, total_pop, pr_pop, pct_of_us_pr)
q6_table_df

#Create table
library(gt)
library(scales)

q6_table_df |>
  mutate(Rank = row_number()) |>
  select(Rank, metro_label, pr_pop, pct_of_us_pr) |>
  gt() |>
  tab_header(
    title = md("**Distribution of U.S. Puerto Rican Residents Across Major Metro Areas**"),
    subtitle = paste0("Share of all ", comma(q6_us_pr), " Puerto Rican residents living in the U.S.")
  ) |>
  cols_label(
    Rank = "Rank",
    metro_label = "Metropolitan Area (CBSA)",
    pr_pop = "Puerto Rican Residents",
    pct_of_us_pr = "Share of All U.S. Puerto Ricans"
  ) |>
  fmt_number(columns = pr_pop, decimals = 0) |>
  fmt_percent(columns = pct_of_us_pr, decimals = 2)|>
  # Rows 2–6: Red gradient scaled by pct_of_us_pr (darker red = higher share, lighter red = lower share)
  data_color(
    columns = pct_of_us_pr,
    rows = 2:6,
    target_columns = everything(),
    palette = c("#FDEDEC", "#F1948A")
  ) |>
  tab_style(
    style = list(cell_fill(color = "lightblue"), cell_text(weight = "bold")),
    locations = cells_body(rows = 1)
  ) |>
  tab_source_note("Source: U.S. Census Bureau ACS 5-Year Estimates (Table B03001_005)")

#Q7**********************************************************************
library(tidyverse)
library(sf)
library(scales)

# 1. Aggregate PLUTO residential units and residential area by 2020 Census Tract
q7_pluto_tracts <- pluto_df |>
  filter(!is.na(bct2020)) |>
  mutate(
    unitsres = replace_na(as.numeric(unitsres), 0),
    resarea  = replace_na(as.numeric(resarea), 0),
    county_fips = case_match(
      substr(bct2020, 1, 1),
      "1" ~ "061", # Manhattan
      "2" ~ "005", # Bronx
      "3" ~ "047", # Brooklyn
      "4" ~ "081", # Queens
      "5" ~ "085"  # Staten Island
    ),
    GEOID = paste0("36", county_fips, substr(bct2020, 2, 7)),
    Borough = case_match(
      borough,
      "MN" ~ "Manhattan",
      "BK" ~ "Brooklyn",
      "QN" ~ "Queens",
      "BX" ~ "Bronx",
      "SI" ~ "Staten Island"
    )
  ) |>
  group_by(GEOID, Borough) |>
  summarize(
    total_res_units = sum(unitsres, na.rm = TRUE),
    total_res_sqft  = sum(resarea, na.rm = TRUE),
    .groups = "drop"
  )

# 2. Join with nyc_tracts (using exact column name `total_pop`)
q7_df <- nyc_tracts |>
  st_drop_geometry() |>
  select(GEOID, NAM, total_pop) |>
  inner_join(q7_pluto_tracts, by = "GEOID") |>
  filter(total_pop > 0, total_res_units > 0, total_res_sqft > 0)

# 3. Compute Pearson correlation (r) and R-squared for linear vs. quadratic fits
r_units  <- cor(q7_df$total_res_units, q7_df$total_pop)
r_sqft   <- cor(q7_df$total_res_sqft, q7_df$total_pop)

r2_units_lin  <- summary(lm(total_pop ~ total_res_units, data = q7_df))$r.squared
r2_units_poly <- summary(lm(total_pop ~ poly(total_res_units, 2), data = q7_df))$r.squared

r2_sqft_lin   <- summary(lm(total_pop ~ total_res_sqft, data = q7_df))$r.squared
r2_sqft_poly  <- summary(lm(total_pop ~ poly(total_res_sqft, 2), data = q7_df))$r.squared

# Reshape to long format for side-by-side faceted plotting
q7_long <- q7_df |>
  pivot_longer(
    cols = c(total_res_units, total_res_sqft),
    names_to = "housing_metric",
    values_to = "housing_value"
  ) |>
  mutate(
    housing_metric = case_match(
      housing_metric,
      "total_res_units" ~ "Residential Units per Tract",
      "total_res_sqft"  ~ "Residential Floor Area (Sq. Ft.) per Tract"
    )
  )
#Scatter plot and trend comparison
ggplot(q7_long, aes(x = housing_value, y = total_pop)) +
  geom_point(aes(color = Borough), alpha = 0.35, size = 1.4) +
  geom_smooth(
    aes(linetype = "Linear Fit (OLS)"),
    method = "lm",
    se = FALSE,
    color = "grey20",
    linewidth = 0.9
  ) +
  geom_smooth(
    aes(linetype = "Flexible Trend (LOESS)"),
    method = "loess",
    se = TRUE,
    color = "#B22234",
    fill = "#FADBD8",
    linewidth = 1
  ) +
  facet_wrap(~ housing_metric, scales = "free_x") +
  scale_x_continuous(labels = label_number(scale_cut = cut_short_scale())) +
  scale_y_continuous(labels = label_comma()) +
  scale_color_brewer(palette = "Set1") +
  scale_linetype_manual(
    name = "Trend Line",
    values = c("Linear Fit (OLS)" = "dashed", "Flexible Trend (LOESS)" = "solid")
  ) +
  labs(
    title = "Tract Population vs. Housing Supply Across New York City",
    subtitle = "Comparing straight linear regression (OLS) against flexible local trends (LOESS) by residential units and floor area",
    x = "Housing Supply in Census Tract",
    y = "Total Tract Population",
    caption = "Source: U.S. Census Bureau ACS 5-Year Estimates & NYC OpenData PLUTO"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 9.5, color = "grey30", margin = margin(b = 10)),
    plot.caption = element_text(hjust = 0, size = 8.5, color = "grey45", margin = margin(t = 8)),
    plot.caption.position = "plot",
    strip.text = element_text(face = "bold", size = 10.5),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )
