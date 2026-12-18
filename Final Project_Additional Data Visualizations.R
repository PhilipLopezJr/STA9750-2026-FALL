library(broom)
library(dplyr)
library(gt)

tidy(model_listings, conf.int = TRUE) |>
  mutate(
    term = recode(
      term,
      "mean_total_precip" = "Monthly Precipitation (in.)",
      "rain_lag1"         = "Precipitation (1-Month Lag)",
      "rain_lag2"         = "Precipitation (2-Month Lag)"
    )
  ) |>
  select(term, estimate, std.error, statistic, p.value, conf.low, conf.high) |>
  gt() |>
  tab_header(
    title    = md("**Panel Regression: New Monthly Listings**"),
    subtitle = "County and Calendar-Month Fixed Effects (n = 168)"
  ) |>
  cols_label(
    term      = "Predictor",
    estimate  = "Estimate",
    std.error = "Std. Error",
    statistic = "t-Statistic",
    p.value   = "p-Value",
    conf.low  = "95% CI Lower",
    conf.high = "95% CI Upper"
  ) |>
  fmt_number(
    columns  = c(estimate, std.error, statistic, conf.low, conf.high),
    decimals = 2
  ) |>
  fmt_number(
    columns  = p.value,
    decimals = 3
  ) |>
  tab_source_note(
    source_note = sprintf(
      "Adj. R² = %.3f | Within R² = %.4f | RMSE = %.1f",
      r2(model_listings, "ar2"),
      r2(model_listings, "wr2"),
      fitstat(model_listings, "rmse")[[1]]
    )
  )

