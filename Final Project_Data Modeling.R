library(tidyverse)
library(scales)


# 1. County-specific hurricane events
hurricanes_by_county <- tribble(
  ~county_name,      ~date,                  ~event,
  "Collier County",  as.Date("2022-09-01"),  "Ian (Sep '22)",
  "Collier County",  as.Date("2024-10-01"),  "Milton (Oct '24)",
  "Pinellas County", as.Date("2023-08-01"),  "Idalia (Aug '23)",
  "Pinellas County", as.Date("2024-09-01"),  "Helene (Sep '24)",
  "Pinellas County", as.Date("2024-10-01"),  "Milton (Oct '24)",
  "Bay County",      as.Date("2024-09-01"),  "Helene (Sep '24)"
)

# 2. Updated plotting function with faint raw lines + bold smoothed LOESS trends
plot_hurricane_zscore_smooth <- function(df, target_col, target_label, plot_title, smooth_span = 0.35) {
  z_df <- df |>
    filter(
      is.finite(mean_total_precip),
      is.finite(max_single_precip),
      !is.na({{ target_col }})
    ) |>
    group_by(county_name) |>
    mutate(
      Target                = as.numeric(scale({{ target_col }})),
      `Mean Monthly Precip` = as.numeric(scale(mean_total_precip)),
      `Max 1-Day Precip`    = as.numeric(scale(max_single_precip))
    ) |>
    ungroup() |>
    select(county_name, date, Target, `Mean Monthly Precip`, `Max 1-Day Precip`) |>
    rename(!!target_label := Target) |>
    pivot_longer(-c(county_name, date), names_to = "series", values_to = "z_score")
  
  color_vals <- setNames(
    c("#111111", "#1f78b4", "#e31a1c"),
    c(target_label, "Mean Monthly Precip", "Max 1-Day Precip")
  )
  
  ggplot(z_df, aes(x = date, y = z_score, color = series)) +
    geom_hline(yintercept = 0, linetype = "dotted", color = "gray55") +
    geom_vline(
      data = hurricanes_by_county,
      aes(xintercept = date),
      linetype = "dashed",
      color = "gray30",
      linewidth = 0.65
    ) +
    geom_label(
      data = hurricanes_by_county,
      aes(x = date, y = Inf, label = event),
      inherit.aes = FALSE,
      angle = 90,
      vjust = -0.3,
      hjust = 1.05,
      size = 3,
      fill = "white",
      alpha = 0.85,
      label.size = 0,
      color = "gray20"
    ) +
    # Faint raw monthly lines so hurricane spikes remain visible
    geom_line(alpha = 0.25, linewidth = 0.6) +
    # Bold smoothed LOESS trend lines (adjust `span` between 0.25 and 0.5)
    geom_smooth(method = "loess", span = smooth_span, se = FALSE, linewidth = 1.2) +
    facet_wrap(~ county_name, ncol = 1) +
    scale_x_date(date_breaks = "6 months", date_labels = "%b '%y") +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.18))) +
    scale_color_manual(values = color_vals) +
    labs(
      title = plot_title,
      subtitle = "Bold = LOESS smoothed trend | Faint = Raw monthly Z-scores (0 = county 2022–2026 mean)",
      x = NULL,
      y = "Standard Deviations from County Mean",
      color = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
}

# Generate smoothed plots for ZHVI, Permits, Price Cuts, and New Listings
p_zhvi_smooth <- plot_hurricane_zscore_smooth(
  bps_noaa, zhvi, "ZHVI",
  "Smoothed ZHVI vs. Rainfall with Hurricane Landfalls (2022–2026)"
)

p_permits_smooth <- plot_hurricane_zscore_smooth(
  bps_noaa, sf_units, "SF Building Permits",
  "Smoothed Single-Family Permits vs. Rainfall with Hurricane Landfalls (2022–2026)"
)

p_cut_smooth <- plot_hurricane_zscore_smooth(
  bps_noaa, med_pct_cut, "Median Price Cut (%)",
  "Smoothed Median Price Cut (%) vs. Rainfall with Hurricane Landfalls (2022–2026)"
)

p_listings_smooth <- plot_hurricane_zscore_smooth(
  bps_noaa, n_listings, "New Monthly Listings",
  "Smoothed New Monthly Listings vs. Rainfall with Hurricane Landfalls (2022–2026)"
)

print(p_zhvi_smooth)
print(p_permits_smooth)
print(p_cut_smooth)
print(p_listings_smooth)

library(tidyverse)
library(tidyverse)

ggsave("01_zhvi_ppt.png",     p_zhvi_smooth,     width = 12, height = 6.75, dpi = 300, bg = "white")
ggsave("02_permits_ppt.png",  p_permits_smooth,  width = 12, height = 6.75, dpi = 300, bg = "white")
ggsave("03_pricecut_ppt.png", p_cut_smooth,      width = 12, height = 6.75, dpi = 300, bg = "white")
ggsave("04_listings_ppt.png", p_listings_smooth, width = 12, height = 6.75, dpi = 300, bg = "white")

library(dplyr)
library(fixest)

# 1. Create lagged rainfall variables grouped by county
model_df <- bps_noaa %>%
  arrange(county_name, year, month) %>%
  group_by(county_name) %>%
  mutate(
    rain_lag1 = lag(mean_total_precip, 1),
    rain_lag2 = lag(mean_total_precip, 2),
    log_zhvi  = log(zhvi) # Using log() lets you interpret coefficients as % changes
  ) %>%
  ungroup()
glimpse(bps_noaa)
# 2. Run a Two-Way Fixed Effects regression (County + Year-Month fixed effects)
# Replace 'n_listings' with permits or log_zhvi depending on your outcome
model_listings <- feols(
  n_listings ~ mean_total_precip + rain_lag1 + rain_lag2 | county_name + month, 
  data = model_df
)

# 3. Print clean coefficients, standard errors, and p-values
summary(model_listings)

