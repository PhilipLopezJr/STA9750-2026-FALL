#| label: tbl-listings-weather-models
#| tbl-cap: "Fixed-Effects Panel Regressions: Average Monthly vs. Single-Day Maximum Precipitation on New Listings (2022–2026)"
#| message: false
#| warning: false

library(dplyr)
library(tidyr)
library(purrr)
library(broom)
library(gt)

# 1. Prepare lagged precipitation variables by county
model_df <- bps_noaa |>
  arrange(county_name, year, month) |>
  group_by(county_name) |>
  mutate(
    rain_lag1 = lag(mean_total_precip, 1),
    rain_lag2 = lag(mean_total_precip, 2),
    max_lag1  = lag(max_single_precip, 1),
    max_lag2  = lag(max_single_precip, 2),
    log_zhvi  = log(zhvi)
  ) |>
  ungroup()

# 2. Fit the three fixed-effects specifications using base lm()
models <- list(
  "Model 1: Mean Rain" = lm(
    n_listings ~ mean_total_precip + rain_lag1 + rain_lag2 + factor(county_name) + factor(month),
    data = model_df
  ),
  "Model 2: Max 1-Day" = lm(
    n_listings ~ max_single_precip + max_lag1 + max_lag2 + factor(county_name) + factor(month),
    data = model_df
  ),
  "Model 3: Combined"  = lm(
    n_listings ~ mean_total_precip + rain_lag1 + rain_lag2 +
      max_single_precip + max_lag1 + max_lag2 + factor(county_name) + factor(month),
    data = model_df
  )
)

# 3. Clean term labels (excludes fixed-effect dummy rows from display)
term_labels <- c(
  "mean_total_precip" = "Mean Monthly Precip (in.)",
  "rain_lag1"         = "Mean Precip (1-Month Lag)",
  "rain_lag2"         = "Mean Precip (2-Month Lag)",
  "max_single_precip" = "Max 1-Day Precip (in.)",
  "max_lag1"          = "Max 1-Day Precip (1-Month Lag)",
  "max_lag2"          = "Max 1-Day Precip (2-Month Lag)"
)

# 4. Extract formatted estimates, standard errors, and p-values
coef_table <- imap_dfr(models, function(mod, mod_name) {
  tidy(mod) |>
    filter(term %in% names(term_labels)) |>
    mutate(
      model = mod_name,
      stars = case_when(
        p.value < 0.001 ~ "***",
        p.value < 0.01  ~ "**",
        p.value < 0.05  ~ "*",
        TRUE            ~ ""
      ),
      p_fmt = if_else(p.value < 0.001, "< 0.001", sprintf("%.3f", p.value)),
      cell  = sprintf("%.2f%s<br>(%.2f)<br>[p = %s]", estimate, stars, std.error, p_fmt)
    ) |>
    select(term, model, cell)
}) |>
  pivot_wider(names_from = model, values_from = cell, values_fill = "—") |>
  mutate(
    term = factor(term, levels = names(term_labels), labels = term_labels)
  ) |>
  arrange(term) |>
  mutate(term = as.character(term))

# 5. Extract model fit statistics (Observations, Adjusted R², RMSE)
gof_table <- imap_dfr(models, function(mod, mod_name) {
  g <- glance(mod)
  rmse_val <- sqrt(mean(residuals(mod)^2))
  tibble(
    model         = mod_name,
    `County FE`   = "Yes",
    `Month FE`    = "Yes",
    Observations  = as.character(g$nobs),
    `Adjusted R²` = sprintf("%.3f", g$adj.r.squared),
    RMSE          = sprintf("%.1f", rmse_val)
  )
}) |>
  pivot_longer(-model, names_to = "term", values_to = "val") |>
  pivot_wider(names_from = model, values_from = val)

# 6. Combine and render publication-ready gt table
bind_rows(coef_table, gof_table) |>
  gt() |>
  tab_header(
    title    = md("**Panel Regression: Average vs. Extreme Rainfall on New Listings**"),
    subtitle = "Bay, Collier, and Pinellas Counties (2022–2026)"
  ) |>
  cols_label(term = "Predictor") |>
  fmt_markdown(columns = -term) |>
  cols_align(align = "left", columns = term) |>
  cols_align(align = "center", columns = -term) |>
  tab_row_group(
    label = "Model Fit & Fixed Effects",
    rows  = term %in% c("County FE", "Month FE", "Observations", "Adjusted R²", "RMSE")
  ) |>
  tab_row_group(
    label = "Precipitation Predictors",
    rows  = !(term %in% c("County FE", "Month FE", "Observations", "Adjusted R²", "RMSE"))
  ) |>
  row_group_order(groups = c("Precipitation Predictors", "Model Fit & Fixed Effects")) |>
  tab_source_note(
    source_note = "Note: OLS estimates with county and calendar-month fixed effects. Standard errors in parentheses; p-values in brackets. * p < 0.05, ** p < 0.01, *** p < 0.001."
  ) |>
  opt_stylize(style = 1, color = "gray")



