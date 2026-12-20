library(rsconnect)
library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(broom)
library(gt)

# Load pre-processed Florida Gulf Coast dataset
df_all <- readRDS("dashboard/florida_housing_weather.rds")

# County-specific hurricane events
hurricanes_by_county <- tribble(
  ~county_name,      ~date,                  ~event,
  "Collier County",  as.Date("2022-09-01"),  "Ian (Sep '22)",
  "Collier County",  as.Date("2024-10-01"),  "Milton (Oct '24)",
  "Pinellas County", as.Date("2023-08-01"),  "Idalia (Aug '23)",
  "Pinellas County", as.Date("2024-09-01"),  "Helene (Sep '24)",
  "Pinellas County", as.Date("2024-10-01"),  "Milton (Oct '24)",
  "Bay County",      as.Date("2024-09-01"),  "Helene (Sep '24)"
)

# UI Layout (uses Solar theme to match your Quarto report)
ui <- page_sidebar(
  title = "Florida Gulf Coast Climate & Real Estate Explorer (2022–2026)",
  theme = bs_theme(bootswatch = "solar"),
  
  sidebar = sidebar(
    width = 300,
    selectInput(
      "outcome",
      "Housing Outcome Metric:",
      choices = c(
        "Zillow Home Value Index (ZHVI)" = "zhvi",
        "New Monthly Listings"           = "n_listings",
        "Single-Family Building Permits" = "sf_units",
        "Median Price Cut (%)"           = "med_pct_cut"
      ),
      selected = "zhvi"
    ),
    checkboxGroupInput(
      "counties",
      "Counties:",
      choices  = c("Bay County", "Collier County", "Pinellas County"),
      selected = c("Bay County", "Collier County", "Pinellas County")
    ),
    dateRangeInput(
      "date_range",
      "Date Range:",
      start = min(df_all$date, na.rm = TRUE),
      end   = max(df_all$date, na.rm = TRUE),
      min   = min(df_all$date, na.rm = TRUE),
      max   = max(df_all$date, na.rm = TRUE)
    ),
    checkboxGroupInput(
      "precip_vars",
      "Precipitation Series to Overlay:",
      choices  = c("Mean Monthly Precip", "Max 1-Day Precip"),
      selected = c("Mean Monthly Precip", "Max 1-Day Precip")
    ),
    sliderInput(
      "span",
      "LOESS Smoothing Span:",
      min   = 0.20,
      max   = 0.60,
      value = 0.35,
      step  = 0.05
    ),
    checkboxInput("show_hurricanes", "Show Hurricane Landfall Markers", value = TRUE),
    hr(),
    strong("Export Custom Output:"),
    br(), br(),
    downloadButton("download_plot", "Download Chart (.png)", class = "btn-primary w-100 mb-2"),
    downloadButton("download_data", "Download Filtered Data (.csv)", class = "btn-secondary w-100")
  ),
  
  navset_card_tab(
    nav_panel(
      "Z-Score Trend Overlay",
      plotOutput("zscore_plot", height = "620px")
    ),
    nav_panel(
      "Dynamic Fixed-Effects Regression",
      p("Model updates dynamically based on your selected housing outcome, counties, and date window."),
      gt_output("reg_table")
    ),
    nav_panel(
      "Filtered Data Explorer",
      tableOutput("preview_table")
    )
  )
)

# Server Logic
server <- function(input, output, session) {
  
  # Lookup label for selected outcome
  outcome_label <- reactive({
    switch(
      input$outcome,
      "zhvi"        = "ZHVI",
      "n_listings"  = "New Monthly Listings",
      "sf_units"    = "SF Building Permits",
      "med_pct_cut" = "Median Price Cut (%)"
    )
  })
  
  # Reactive filtered dataset
  filtered_df <- reactive({
    req(length(input$counties) > 0)
    df_all |>
      filter(
        county_name %in% input$counties,
        date >= input$date_range[1],
        date <= input$date_range[2]
      )
  })
  
  # Reactive ggplot object (shared by screen render and PNG download)
  build_zscore_plot <- reactive({
    target_sym <- rlang::sym(input$outcome)
    t_label    <- outcome_label()
    
    z_df <- filtered_df() |>
      filter(
        is.finite(mean_total_precip),
        is.finite(max_single_precip),
        !is.na(!!target_sym)
      ) |>
      group_by(county_name) |>
      mutate(
        Target                = as.numeric(scale(!!target_sym)),
        `Mean Monthly Precip` = as.numeric(scale(mean_total_precip)),
        `Max 1-Day Precip`    = as.numeric(scale(max_single_precip))
      ) |>
      ungroup() |>
      select(county_name, date, Target, all_of(input$precip_vars)) |>
      rename(!!t_label := Target) |>
      pivot_longer(-c(county_name, date), names_to = "series", values_to = "z_score")
    
    color_vals <- setNames(
      c("#111111", "#1f78b4", "#e31a1c"),
      c(t_label, "Mean Monthly Precip", "Max 1-Day Precip")
    )
    
    p <- ggplot(z_df, aes(x = date, y = z_score, color = series)) +
      geom_hline(yintercept = 0, linetype = "dotted", color = "gray55") +
      geom_line(alpha = 0.25, linewidth = 0.6) +
      geom_smooth(method = "loess", span = input$span, se = FALSE, linewidth = 1.2) +
      facet_wrap(~ county_name, ncol = 1) +
      scale_x_date(date_breaks = "6 months", date_labels = "%b '%y") +
      scale_y_continuous(expand = expansion(mult = c(0.05, 0.18))) +
      scale_color_manual(values = color_vals) +
      labs(
        title    = paste("Smoothed", t_label, "vs. Precipitation (Z-Scores)"),
        subtitle = paste0("Bold = LOESS trend (span = ", input$span, ") | Faint = Raw monthly Z-scores"),
        x        = NULL,
        y        = "Standard Deviations from County Mean",
        color    = NULL
      ) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")
    
    if (input$show_hurricanes) {
      h_sub <- hurricanes_by_county |>
        filter(
          county_name %in% input$counties,
          date >= input$date_range[1],
          date <= input$date_range[2]
        )
      
      p <- p +
        geom_vline(
          data      = h_sub,
          aes(xintercept = date),
          linetype  = "dashed",
          color     = "gray30",
          linewidth = 0.65
        ) +
        geom_label(
          data        = h_sub,
          aes(x = date, y = Inf, label = event),
          inherit.aes = FALSE,
          angle       = 90,
          vjust       = -0.3,
          hjust       = 1.05,
          size        = 3.2,
          fill        = "white",
          alpha       = 0.85,
          label.size  = 0,
          color       = "gray20"
        )
    }
    
    p
  })
  
  output$zscore_plot <- renderPlot({
    build_zscore_plot()
  })
  
  # Dynamic Fixed-Effects Regression Table
  output$reg_table <- render_gt({
    df_reg <- filtered_df()
    dep_var <- if (input$outcome == "zhvi") "log_zhvi" else input$outcome
    dep_title <- if (input$outcome == "zhvi") "Log(ZHVI)" else outcome_label()
    
    # Include county FE only if more than 1 county is selected
    fe_terms <- if (n_distinct(df_reg$county_name) > 1) {
      "factor(county_name) + factor(month)"
    } else {
      "factor(month)"
    }
    
    fml <- as.formula(
      paste(dep_var, "~ mean_total_precip + rain_lag1 + rain_lag2 + max_single_precip + max_lag1 + max_lag2 +", fe_terms)
    )
    
    mod <- lm(fml, data = df_reg)
    
    term_labels <- c(
      "mean_total_precip" = "Mean Monthly Precip (in.)",
      "rain_lag1"         = "Mean Precip (1-Month Lag)",
      "rain_lag2"         = "Mean Precip (2-Month Lag)",
      "max_single_precip" = "Max 1-Day Precip (in.)",
      "max_lag1"          = "Max 1-Day Precip (1-Month Lag)",
      "max_lag2"          = "Max 1-Day Precip (2-Month Lag)"
    )
    
    tidy(mod) |>
      filter(term %in% names(term_labels)) |>
      mutate(
        term = factor(term, levels = names(term_labels), labels = term_labels),
        p_fmt = if_else(p.value < 0.001, "< 0.001", sprintf("%.3f", p.value))
      ) |>
      arrange(term) |>
      select(term, estimate, std.error, statistic, p_fmt) |>
      gt() |>
      tab_header(
        title    = md(paste0("**Dynamic Panel Regression: ", dep_title, "**")),
        subtitle = paste0("n = ", glance(mod)$nobs, " | Adj. R² = ", sprintf("%.3f", glance(mod)$adj.r.squared))
      ) |>
      cols_label(
        term      = "Precipitation Predictor",
        estimate  = "Estimate",
        std.error = "Std. Error",
        statistic = "t-Statistic",
        p_fmt     = "p-Value"
      ) |>
      fmt_number(columns = c(estimate, std.error, statistic), decimals = 3)
  })
  
  # Preview table tab
  output$preview_table <- renderTable({
    filtered_df() |>
      select(
        County = county_name,
        Date = date,
        ZHVI = zhvi,
        `New Listings` = n_listings,
        `SF Permits` = sf_units,
        `Med Price Cut (%)` = med_pct_cut,
        `Mean Precip (in.)` = mean_total_precip,
        `Max 1-Day Precip (in.)` = max_single_precip
      ) |>
      mutate(Date = as.character(Date)) |>
      head(25)
  })
  
  # Download handlers
  output$download_plot <- downloadHandler(
    filename = function() {
      paste0("fl_gulf_coast_", input$outcome, "_", Sys.Date(), ".png")
    },
    content = function(file) {
      ggsave(file, plot = build_zscore_plot(), width = 10, height = 7, dpi = 300)
    }
  )
  
  output$download_data <- downloadHandler(
    filename = function() {
      paste0("fl_gulf_coast_filtered_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(filtered_df(), file, row.names = FALSE)
    }
  )
}

shinyApp(ui = ui, server = server)

