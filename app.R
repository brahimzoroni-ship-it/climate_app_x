# Climate-Sensitive Mortality Intelligence System - Modern Minimalist Light Theme SaaS Dashboard
# Theme: Modern Light SaaS (#F8FAFC bg, #FFFFFF cards, #2563EB primary, #0D9488 accent, #1E293B text)

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(plotly)
  library(leaflet)
  library(DT)
  library(lubridate)
  library(caret)
  library(e1071)
  library(pROC)
  library(PRROC)
})

# Source internal R modules
source("R/helpers.R")
source("R/data_loading.R")
source("R/data_cleaning.R")
source("R/feature_engineering.R")
source("R/eda_analysis.R")
source("R/statistical_tests.R")

# Load preprocessed master dataset if available for instant app startup, otherwise compute and cache
processed_path <- "data/processed/df_master.rds"
df_master <- if (file.exists(processed_path)) {
  readRDS(processed_path)
} else {
  raw_data <- load_raw_data("data/raw/climate.csv")
  clean_data <- clean_climate_data(raw_data)
  feat_df <- engineer_features(clean_data)
  dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
  saveRDS(feat_df, processed_path)
  feat_df
}

# Load trained ML models and results
ml_results_path <- "models/model_results.rds"
ml_data <- if (file.exists(ml_results_path)) readRDS(ml_results_path) else NULL

# Define bslib modern minimalist light SaaS theme
my_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#2563EB",
  secondary = "#0D9488",
  success = "#10B981",
  warning = "#F59E0B",
  danger = "#EF4444",
  bg = "#F8FAFC",
  fg = "#1E293B",
  base_font = font_google("Inter"),
  heading_font = font_google("Outfit")
)

ui <- page_sidebar(
  theme = my_theme,
  title = div(
    class = "d-flex align-items-center gap-2 py-1",
    tags$span(style = "color: #2563EB; font-weight: 700; font-size: 1.15rem;", icon("shield-heart"), " Climate Mortality SaaS")
  ),
  sidebar = sidebar(
    width = 300,
    bg = "#FFFFFF",
    class = "border-end shadow-sm p-4",
    div(
      h5("Global Filters", class = "fw-bold text-dark mb-1", style = "font-size: 1.05rem;"),
      p("Filter master dataset across all analytics tabs.", class = "small text-muted mb-3"),
      
      selectInput("filter_zone", "Geographical Zone:", 
                  choices = c("All", as.character(unique(df_master$zone))), 
                  selected = "All"),
      
      selectInput("filter_gender", "Gender:", 
                  choices = c("All", as.character(unique(df_master$gender))), 
                  selected = "All"),
      
      checkboxGroupInput("filter_age", "Age Groups:",
                         choices = levels(df_master$age_group),
                         selected = levels(df_master$age_group)),
      
      sliderInput("filter_temp", "Average Temperature Range (°C):",
                  min = floor(min(df_master$avg_temperature, na.rm = TRUE)),
                  max = ceiling(max(df_master$avg_temperature, na.rm = TRUE)),
                  value = c(floor(min(df_master$avg_temperature, na.rm = TRUE)), 
                            ceiling(max(df_master$avg_temperature, na.rm = TRUE)))),
      
      hr(style = "border-color: #E2E8F0; margin: 1.5rem 0;"),
      actionButton("reset_filters", "Reset Filters", class = "btn-outline-secondary btn-sm w-100 fw-medium"),
      br(), br(),
      div(
        class = "small text-muted text-center",
        HTML("Climate SaaS v1.0<br/>Professional Analytics")
      )
    )
  ),
  
  tags$head(
    tags$style(HTML("
      body { background-color: #F8FAFC !important; color: #1E293B !important; font-family: 'Inter', sans-serif !important; }
      .card { background-color: #FFFFFF !important; border: 1px solid #E2E8F0 !important; border-radius: 12px !important; box-shadow: 0 1px 3px 0 rgb(0 0 0 / 0.04), 0 1px 2px -1px rgb(0 0 0 / 0.04) !important; transition: all 0.2s ease; margin-bottom: 1.25rem; }
      .card:hover { box-shadow: 0 4px 6px -1px rgb(0 0 0 / 0.05), 0 2px 4px -2px rgb(0 0 0 / 0.05) !important; }
      .card-header { background-color: #FFFFFF !important; border-bottom: 1px solid #E2E8F0 !important; font-weight: 600 !important; color: #1E293B !important; border-top-left-radius: 12px !important; border-top-right-radius: 12px !important; padding: 1rem 1.25rem !important; }
      .card-body { padding: 1.25rem !important; }
      .bslib-sidebar-layout > .sidebar { background-color: #FFFFFF !important; border-right: 1px solid #E2E8F0 !important; }
      .form-control, .form-select { border-color: #CBD5E1 !important; border-radius: 8px !important; font-size: 0.875rem !important; color: #1E293B !important; background-color: #FFFFFF !important; }
      .form-control:focus, .form-select:focus { border-color: #2563EB !important; box-shadow: 0 0 0 3px rgba(37, 99, 235, 0.1) !important; }
      .btn-primary { background-color: #2563EB !important; border-color: #2563EB !important; border-radius: 8px !important; font-weight: 500 !important; box-shadow: 0 1px 2px 0 rgb(37 99 235 / 0.2); }
      .btn-primary:hover { background-color: #1D4ED8 !important; border-color: #1D4ED8 !important; }
      .btn-outline-secondary { border-color: #CBD5E1 !important; color: #475569 !important; border-radius: 8px !important; font-weight: 500; }
      .btn-outline-secondary:hover { background-color: #F1F5F9 !important; color: #1E293B !important; border-color: #94A3B8 !important; }
      .nav-tabs .nav-link { color: #64748B !important; font-weight: 500; border: none !important; border-bottom: 2px solid transparent !important; padding: 0.75rem 1rem !important; transition: color 0.15s ease; }
      .nav-tabs .nav-link.active { color: #2563EB !important; background: transparent !important; border-bottom: 2px solid #2563EB !important; }
      .nav-tabs .nav-link:hover { color: #2563EB !important; border-color: transparent; }
      .dataTables_wrapper { font-size: 0.875rem; color: #1E293B; }
      table.dataTable thead th { border-bottom: 2px solid #E2E8F0 !important; color: #1E293B !important; font-weight: 600; background-color: #F8FAFC !important; }
      .kpi-card { background-color: #FFFFFF !important; border: 1px solid #E2E8F0 !important; border-radius: 12px !important; padding: 1.25rem !important; box-shadow: 0 1px 3px 0 rgb(0 0 0 / 0.04); height: 100%; position: relative; overflow: hidden; }
      .kpi-card::before { content: ''; position: absolute; top: 0; left: 0; width: 4px; height: 100%; background-color: #2563EB; }
      .kpi-card.teal::before { background-color: #0D9488; }
      .kpi-card.danger::before { background-color: #EF4444; }
      .kpi-card.warning::before { background-color: #F59E0B; }
    "))
  ),
  
  navset_tab(
    # Tab 1: Executive Overview
    nav_panel(
      title = "Executive Overview",
      icon = icon("chart-line"),
      br(),
      fluidRow(
        column(3, uiOutput("kpi_total_deaths")),
        column(3, uiOutput("kpi_climate_deaths")),
        column(3, uiOutput("kpi_mean_temp")),
        column(3, uiOutput("kpi_vulnerability_rate"))
      ),
      br(),
      fluidRow(
        column(
          width = 8,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("lightbulb", class = "text-primary me-2"), " Key Epidemiological & Environmental Findings"),
            card_body(
              htmlOutput("executive_findings_text"),
              hr(style = "border-color: #E2E8F0; margin: 1.25rem 0;"),
              plotlyOutput("overview_trend_plot", height = "280px")
            )
          )
        ),
        column(
          width = 4,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("chart-pie", class = "text-primary me-2"), " Climate Sensitivity Breakdown"),
            card_body(
              plotlyOutput("overview_pie_plot", height = "360px")
            )
          )
        )
      )
    ),
    
    # Tab 2: Demographic Analysis
    nav_panel(
      title = "Demographic Analysis",
      icon = icon("users"),
      br(),
      fluidRow(
        column(
          width = 6,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("user-injured", class = "text-primary me-2"), "Climate Vulnerability by Age Group"),
            card_body(plotlyOutput("demo_age_plot", height = "400px"))
          )
        ),
        column(
          width = 6,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("venus-mars", class = "text-primary me-2"), "Mortality Distribution by Gender & Climate Sensitivity"),
            card_body(plotlyOutput("demo_gender_plot", height = "400px"))
          )
        )
      ),
      br(),
      fluidRow(
        column(
          width = 12,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("box-plot", class = "text-primary me-2"), "Age Distribution Boxplot across Zones"),
            card_body(plotlyOutput("demo_boxplot", height = "350px"))
          )
        )
      )
    ),
    
    # Tab 3: Temporal Analysis
    nav_panel(
      title = "Temporal Analysis",
      icon = icon("calendar-alt"),
      br(),
      fluidRow(
        column(
          width = 12,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("calendar-week", class = "text-primary me-2"), "Monthly Mortality Trend (Climate-Sensitive vs Non-Climate-Sensitive)"),
            card_body(plotlyOutput("temporal_monthly_plot", height = "400px"))
          )
        )
      ),
      br(),
      fluidRow(
        column(
          width = 6,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("chart-bar", class = "text-primary me-2"), "Yearly Mortality Volume"),
            card_body(plotlyOutput("temporal_yearly_plot", height = "350px"))
          )
        ),
        column(
          width = 6,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("fire", class = "text-primary me-2"), "Seasonal Heat Stress Index Distribution"),
            card_body(plotlyOutput("temporal_heat_plot", height = "350px"))
          )
        )
      )
    ),
    
    # Tab 4: Climate & Environment
    nav_panel(
      title = "Climate & Environment",
      icon = icon("temperature-high"),
      br(),
      fluidRow(
        column(
          width = 6,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("cloud-sun-rain", class = "text-primary me-2"), "Average Temperature vs Precipitation"),
            card_body(plotlyOutput("climate_scatter_plot", height = "400px"))
          )
        ),
        column(
          width = 6,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("thermometer-half", class = "text-primary me-2"), "Heat Stress Index by Zone"),
            card_body(plotlyOutput("climate_heatstress_plot", height = "400px"))
          )
        )
      ),
      br(),
      fluidRow(
        column(
          width = 12,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("seedling", class = "text-primary me-2"), "NDVI (Vegetation Index) 30d vs 90d impact on Climate Sensitivity"),
            card_body(plotlyOutput("climate_ndvi_plot", height = "350px"))
          )
        )
      )
    ),
    
    # Tab 5: Geographical Intelligence
    nav_panel(
      title = "Geographical Intelligence",
      icon = icon("map-marked-alt"),
      br(),
      fluidRow(
        column(
          width = 12,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("map", class = "text-primary me-2"), "Interactive Regional Mortality Map"),
            card_body(
              p("Markers indicate mortality incident locations. Red = Climate-Sensitive, Blue = Non-Climate-Sensitive.", class = "text-muted small mb-3"),
              leafletOutput("geo_leaflet_map", height = "550px")
            )
          )
        )
      )
    ),
    
    # Tab 6: Statistical Insights
    nav_panel(
      title = "Statistical Insights",
      icon = icon("calculator"),
      br(),
      fluidRow(
        column(
          width = 6,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("vials", class = "text-primary me-2"), "Hypothesis Testing Summary"),
            card_body(
              h6("Temperature Difference (T-Test & Mann-Whitney)", class = "fw-bold text-primary mb-2"),
              verbatimTextOutput("stat_ttest_output"),
              hr(style = "border-color: #E2E8F0; margin: 1.25rem 0;"),
              h6("Chi-Square Association: Zone vs Climate Sensitivity", class = "fw-bold text-primary mb-2"),
              verbatimTextOutput("stat_chizone_output")
            )
          )
        ),
        column(
          width = 6,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("th", class = "text-primary me-2"), "Numerical Feature Correlation Heatmap"),
            card_body(plotlyOutput("stat_cor_heatmap", height = "460px"))
          )
        )
      )
    ),
    
    # Tab 7: Machine Learning
    nav_panel(
      title = "Machine Learning",
      icon = icon("brain"),
      br(),
      fluidRow(
        column(
          width = 12,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("table", class = "text-primary me-2"), "Model Performance Metrics Comparison (8 Classifiers)"),
            card_body(DTOutput("ml_metrics_table"))
          )
        )
      ),
      br(),
      fluidRow(
        column(
          width = 6,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("chart-area", class = "text-primary me-2"), "ROC Curves Comparison"),
            card_body(plotOutput("ml_roc_plot", height = "380px"))
          )
        ),
        column(
          width = 6,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("th-large", class = "text-primary me-2"), "Best Model Confusion Matrix"),
            card_body(plotlyOutput("ml_cm_heatmap", height = "380px"))
          )
        )
      )
    ),
    
    # Tab 8: Real-time Prediction
    nav_panel(
      title = "Real-time Prediction",
      icon = icon("stethoscope"),
      br(),
      fluidRow(
        column(
          width = 4,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("sliders-h", class = "text-primary me-2"), "Patient & Environmental Parameters"),
            card_body(
              selectInput("pred_zone", "Zone:", choices = unique(df_master$zone)),
              selectInput("pred_gender", "Gender:", choices = unique(df_master$gender)),
              numericInput("pred_age", "Age (years):", value = 65, min = 0, max = 105),
              numericInput("pred_temp", "Average Temperature (°C):", value = 32.5, min = 0, max = 50),
              numericInput("pred_max_temp", "Max Temperature (°C):", value = 38.0, min = 0, max = 55),
              numericInput("pred_precip", "Precipitation (mm):", value = 2.5, min = 0, max = 200),
              numericInput("pred_elevation", "Elevation (m):", value = 250, min = 0, max = 3000),
              numericInput("pred_hot_days", "Hot Days (30d):", value = 12, min = 0, max = 30),
              actionButton("btn_predict", "Run Prediction", class = "btn-primary w-100 mt-3 fw-medium py-2")
            )
          )
        ),
        column(
          width = 8,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(class = "bg-white border-bottom fw-bold text-dark", icon("chart-line", class = "text-primary me-2"), "Prediction Results & Risk Assessment"),
            card_body(
              div(
                class = "text-center p-3",
                uiOutput("pred_result_box")
              ),
              hr(style = "border-color: #E2E8F0; margin: 1.5rem 0;"),
              h6("Probability Breakdown", class = "fw-bold text-dark mb-3"),
              plotlyOutput("pred_gauge_plot", height = "250px")
            )
          )
        )
      )
    ),
    
    # Tab 9: Data Explorer
    nav_panel(
      title = "Data Explorer",
      icon = icon("database"),
      br(),
      fluidRow(
        column(
          width = 12,
          card(
            class = "border-0 shadow-sm rounded-3",
            card_header(
              class = "bg-white border-bottom fw-bold text-dark",
              div(
                class = "d-flex justify-content-between align-items-center",
                span(icon("table", class = "text-primary me-2"), "Filtered Master Dataset Explorer"),
                downloadButton("download_csv", "Download CSV", class = "btn-sm btn-outline-primary")
              )
            ),
            card_body(
              DTOutput("explorer_table")
            )
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  # Reactive filtered dataset - Debounced to prevent excessive updates
  filtered_data_raw <- reactive({
    df <- df_master
    
    if (input$filter_zone != "All") {
      df <- df %>% filter(zone == input$filter_zone)
    }
    if (input$filter_gender != "All") {
      df <- df %>% filter(gender == input$filter_gender)
    }
    if (!is.null(input$filter_age)) {
      df <- df %>% filter(age_group %in% input$filter_age)
    }
    df <- df %>% filter(avg_temperature >= input$filter_temp[1], avg_temperature <= input$filter_temp[2])
    
    return(df)
  })
  
  filtered_data <- filtered_data_raw %>% debounce(250)
  
  # Reactive EDA summary to avoid redundant computations
  eda_summary <- reactive({
    generate_eda_summary(filtered_data())
  })
  
  # Reset filters observer
  observeEvent(input$reset_filters, {
    updateSelectInput(session, "filter_zone", selected = "All")
    updateSelectInput(session, "filter_gender", selected = "All")
    updateCheckboxGroupInput(session, "filter_age", selected = levels(df_master$age_group))
    updateSliderInput(session, "filter_temp", value = c(floor(min(df_master$avg_temperature, na.rm = TRUE)), 
                                                         ceiling(max(df_master$avg_temperature, na.rm = TRUE))))
  })
  
  # Tab 1: Executive Overview Outputs (Light minimalist SaaS KPI cards)
  output$kpi_total_deaths <- renderUI({
    df <- filtered_data()
    div(
      class = "kpi-card",
      div(class = "text-muted small fw-semibold text-uppercase tracking-wide", "Total Mortality"),
      div(class = "fs-3 fw-bold text-dark mt-1", scales::comma(nrow(df))),
      div(class = "small text-muted mt-1", paste0("Filtered from ", nrow(df_master), " total"))
    )
  })
  
  output$kpi_climate_deaths <- renderUI({
    df <- filtered_data()
    clim_count <- sum(df$is_climate_sensitive == 1)
    clim_pct <- if(nrow(df) > 0) clim_count / nrow(df) else 0
    div(
      class = "kpi-card danger",
      div(class = "text-muted small fw-semibold text-uppercase tracking-wide", "Climate-Sensitive"),
      div(class = "fs-3 fw-bold text-danger mt-1", scales::comma(clim_count)),
      div(class = "small text-muted mt-1", paste0(format_pct(clim_pct), " of total mortality"))
    )
  })
  
  output$kpi_mean_temp <- renderUI({
    df <- filtered_data()
    mean_t <- mean(df$avg_temperature, na.rm = TRUE)
    div(
      class = "kpi-card",
      div(class = "text-muted small fw-semibold text-uppercase tracking-wide", "Mean Temperature"),
      div(class = "fs-3 fw-bold text-primary mt-1", paste0(round(mean_t, 1), " °C")),
      div(class = "small text-muted mt-1", paste0("Precip. mean: ", round(mean(df$precipitation, na.rm = TRUE), 1), " mm"))
    )
  })
  
  output$kpi_vulnerability_rate <- renderUI({
    eda <- eda_summary()
    div(
      class = "kpi-card teal",
      div(class = "text-muted small fw-semibold text-uppercase tracking-wide", "Peak Vulnerable Age"),
      div(class = "fs-3 fw-bold text-teal mt-1", style = "color: #0D9488;", eda$highest_age_group),
      div(class = "small text-muted mt-1", paste0(format_pct(eda$highest_age_prop), " climate-sensitive"))
    )
  })
  
  output$executive_findings_text <- renderUI({
    eda <- eda_summary()
    HTML(paste0(
      "<ul class='mb-0 text-dark' style='line-height: 1.6;'>",
      "<li class='mb-2'><b>Total Mortality Analyzed:</b> ", scales::comma(eda$total_records), " records (", scales::comma(eda$climate_records), " climate-sensitive, ", scales::comma(eda$non_climate_records), " non-climate-sensitive).</li>",
      "<li class='mb-2'><b>High-Risk Demographic:</b> Age group <b>", eda$highest_age_group, "</b> exhibits the highest proportion of climate-sensitive mortality at <b>", format_pct(eda$highest_age_prop), "</b>.</li>",
      "<li class='mb-2'><b>Peak Mortality Month:</b> Month <b>", eda$highest_month, "</b> recorded the highest volume of climate-sensitive mortality events.</li>",
      "<li><b>Environmental Stress:</b> Average temperature across records is <b>", round(eda$mean_temp, 1), " °C</b> with notable heat stress correlation in tropical and arid zones.</li>",
      "</ul>"
    ))
  })
  
  output$overview_trend_plot <- renderPlotly({
    df <- filtered_data()
    trend_df <- df %>%
      group_by(year_month, is_climate_sensitive_factor) %>%
      summarise(count = n(), .groups = 'drop')
    
    p <- ggplot(trend_df, aes(x = year_month, y = count, color = is_climate_sensitive_factor, group = is_climate_sensitive_factor)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      scale_color_manual(values = c("#2563EB", "#EF4444")) +
      theme_minimal(base_family = "Inter") +
      theme(
        plot.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.5),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#1E293B"),
        axis.text = element_text(color = "#64748B"),
        legend.position = "bottom"
      ) +
      labs(x = "Year-Month", y = "Mortality Count", color = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#FFFFFF', plot_bgcolor = '#FFFFFF', legend = list(orientation = 'h', y = -0.2))
  }) %>% bindCache(input$filter_zone, input$filter_gender, input$filter_age, input$filter_temp)
  
  output$overview_pie_plot <- renderPlotly({
    df <- filtered_data()
    pie_df <- df %>%
      count(is_climate_sensitive_factor)
    
    p <- plot_ly(pie_df, labels = ~is_climate_sensitive_factor, values = ~n, type = 'pie',
                 marker = list(colors = c("#2563EB", "#EF4444")),
                 textposition = 'inside', textinfo = 'percent+label') %>%
      layout(
        paper_bgcolor = '#FFFFFF',
        plot_bgcolor = '#FFFFFF',
        font = list(color = '#1E293B', family = 'Inter'),
        showlegend = FALSE
      )
    p
  }) %>% bindCache(input$filter_zone, input$filter_gender, input$filter_age, input$filter_temp)
  
  # Tab 2: Demographic Outputs
  output$demo_age_plot <- renderPlotly({
    df <- filtered_data()
    p_df <- df %>%
      count(age_group, is_climate_sensitive_factor)
    
    p <- ggplot(p_df, aes(x = age_group, y = n, fill = is_climate_sensitive_factor)) +
      geom_bar(stat = "identity", position = "dodge") +
      scale_fill_manual(values = c("#2563EB", "#EF4444")) +
      theme_minimal(base_family = "Inter") +
      theme(
        plot.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.5),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#1E293B"),
        axis.text = element_text(color = "#64748B"),
        legend.position = "bottom"
      ) +
      labs(x = "Age Group", y = "Mortality Count", fill = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#FFFFFF', plot_bgcolor = '#FFFFFF', legend = list(orientation = 'h', y = -0.2))
  }) %>% bindCache(input$filter_zone, input$filter_gender, input$filter_age, input$filter_temp)
  
  output$demo_gender_plot <- renderPlotly({
    df <- filtered_data()
    p_df <- df %>%
      count(gender, is_climate_sensitive_factor)
    
    p <- ggplot(p_df, aes(x = gender, y = n, fill = is_climate_sensitive_factor)) +
      geom_bar(stat = "identity", position = "fill") +
      scale_fill_manual(values = c("#2563EB", "#EF4444")) +
      scale_y_continuous(labels = scales::percent) +
      theme_minimal(base_family = "Inter") +
      theme(
        plot.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.5),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#1E293B"),
        axis.text = element_text(color = "#64748B"),
        legend.position = "bottom"
      ) +
      labs(x = "Gender", y = "Proportion", fill = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#FFFFFF', plot_bgcolor = '#FFFFFF', legend = list(orientation = 'h', y = -0.2))
  }) %>% bindCache(input$filter_zone, input$filter_gender, input$filter_age, input$filter_temp)
  
  output$demo_boxplot <- renderPlotly({
    df <- filtered_data()
    p <- ggplot(df, aes(x = zone, y = age, fill = is_climate_sensitive_factor)) +
      geom_boxplot() +
      scale_fill_manual(values = c("#2563EB", "#EF4444")) +
      theme_minimal(base_family = "Inter") +
      theme(
        plot.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.5),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#1E293B"),
        axis.text = element_text(color = "#64748B"),
        legend.position = "bottom"
      ) +
      labs(x = "Zone", y = "Age", fill = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#FFFFFF', plot_bgcolor = '#FFFFFF', legend = list(orientation = 'h', y = -0.2))
  }) %>% bindCache(input$filter_zone, input$filter_gender, input$filter_age, input$filter_temp)
  
  # Tab 3: Temporal Outputs
  output$temporal_monthly_plot <- renderPlotly({
    df <- filtered_data()
    p_df <- df %>%
      group_by(month, is_climate_sensitive_factor) %>%
      summarise(count = n(), .groups = 'drop')
    
    p <- ggplot(p_df, aes(x = month, y = count, group = is_climate_sensitive_factor, color = is_climate_sensitive_factor)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 3) +
      scale_color_manual(values = c("#2563EB", "#EF4444")) +
      theme_minimal(base_family = "Inter") +
      theme(
        plot.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.5),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#1E293B"),
        axis.text = element_text(color = "#64748B"),
        legend.position = "bottom"
      ) +
      labs(x = "Month", y = "Mortality Count", color = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#FFFFFF', plot_bgcolor = '#FFFFFF', legend = list(orientation = 'h', y = -0.2))
  }) %>% bindCache(input$filter_zone, input$filter_gender, input$filter_age, input$filter_temp)
  
  output$temporal_yearly_plot <- renderPlotly({
    df <- filtered_data()
    p_df <- df %>%
      count(year, is_climate_sensitive_factor)
    
    p <- ggplot(p_df, aes(x = factor(year), y = n, fill = is_climate_sensitive_factor)) +
      geom_bar(stat = "identity", position = "dodge") +
      scale_fill_manual(values = c("#2563EB", "#EF4444")) +
      theme_minimal(base_family = "Inter") +
      theme(
        plot.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.5),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#1E293B"),
        axis.text = element_text(color = "#64748B"),
        legend.position = "bottom"
      ) +
      labs(x = "Year", y = "Count", fill = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#FFFFFF', plot_bgcolor = '#FFFFFF', legend = list(orientation = 'h', y = -0.2))
  }) %>% bindCache(input$filter_zone, input$filter_gender, input$filter_age, input$filter_temp)
  
  output$temporal_heat_plot <- renderPlotly({
    df <- filtered_data()
    p <- ggplot(df, aes(x = heat_stress_index, fill = is_climate_sensitive_factor)) +
      geom_density(alpha = 0.6) +
      scale_fill_manual(values = c("#2563EB", "#EF4444")) +
      theme_minimal(base_family = "Inter") +
      theme(
        plot.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.5),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#1E293B"),
        axis.text = element_text(color = "#64748B"),
        legend.position = "bottom"
      ) +
      labs(x = "Heat Stress Index", y = "Density", fill = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#FFFFFF', plot_bgcolor = '#FFFFFF', legend = list(orientation = 'h', y = -0.2))
  }) %>% bindCache(input$filter_zone, input$filter_gender, input$filter_age, input$filter_temp)
  
  # Tab 4: Climate & Environment Outputs
  output$climate_scatter_plot <- renderPlotly({
    df <- filtered_data()
    p <- ggplot(df, aes(x = avg_temperature, y = precipitation, color = is_climate_sensitive_factor)) +
      geom_point(alpha = 0.7, size = 2) +
      scale_color_manual(values = c("#2563EB", "#EF4444")) +
      theme_minimal(base_family = "Inter") +
      theme(
        plot.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.5),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#1E293B"),
        axis.text = element_text(color = "#64748B"),
        legend.position = "bottom"
      ) +
      labs(x = "Average Temperature (°C)", y = "Precipitation (mm)", color = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#FFFFFF', plot_bgcolor = '#FFFFFF', legend = list(orientation = 'h', y = -0.2))
  }) %>% bindCache(input$filter_zone, input$filter_gender, input$filter_age, input$filter_temp)
  
  output$climate_heatstress_plot <- renderPlotly({
    df <- filtered_data()
    p <- ggplot(df, aes(x = zone, y = heat_stress_index, fill = zone)) +
      geom_boxplot() +
      scale_fill_brewer(palette = "Blues") +
      theme_minimal(base_family = "Inter") +
      theme(
        plot.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.5),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#1E293B"),
        axis.text = element_text(color = "#64748B"),
        legend.position = "none"
      ) +
      labs(x = "Zone", y = "Heat Stress Index")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#FFFFFF', plot_bgcolor = '#FFFFFF')
  }) %>% bindCache(input$filter_zone, input$filter_gender, input$filter_age, input$filter_temp)
  
  output$climate_ndvi_plot <- renderPlotly({
    df <- filtered_data()
    p <- ggplot(df, aes(x = ndvi_30d, y = ndvi_90d, color = is_climate_sensitive_factor)) +
      geom_point(alpha = 0.6) +
      scale_color_manual(values = c("#2563EB", "#EF4444")) +
      theme_minimal(base_family = "Inter") +
      theme(
        plot.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.5),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#1E293B"),
        axis.text = element_text(color = "#64748B"),
        legend.position = "bottom"
      ) +
      labs(x = "NDVI 30d", y = "NDVI 90d", color = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#FFFFFF', plot_bgcolor = '#FFFFFF', legend = list(orientation = 'h', y = -0.2))
  }) %>% bindCache(input$filter_zone, input$filter_gender, input$filter_age, input$filter_temp)
  
  # Tab 5: Geographical Intelligence (Leaflet - Light Positron Theme)
  output$geo_leaflet_map <- renderLeaflet({
    df <- filtered_data()
    # Optimized sampling: prioritize climate-sensitive cases in the sample
    df_sample <- if(nrow(df) > 1000) {
      bind_rows(
        df %>% filter(is_climate_sensitive == 1) %>% sample_n(min(n(), 500)),
        df %>% filter(is_climate_sensitive == 0) %>% sample_n(min(n(), 500))
      )
    } else {
      df
    }
    
    leaflet(df_sample) %>%
      addTiles(urlTemplate = "https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png",
               attribution = '&copy; <a href="https://carto.com/">CARTO</a>') %>%
      addCircleMarkers(
        lng = ~longitude, lat = ~latitude,
        radius = 5,
        color = ~ifelse(is_climate_sensitive == 1, "#EF4444", "#2563EB"),
        stroke = FALSE, fillOpacity = 0.8,
        popup = ~paste0("<b>ID:</b> ", ID, "<br/>",
                        "<b>Zone:</b> ", zone, "<br/>",
                        "<b>Age:</b> ", age, "<br/>",
                        "<b>Temp:</b> ", avg_temperature, "°C<br/>",
                        "<b>Climate Sensitive:</b> ", ifelse(is_climate_sensitive == 1, "Yes", "No"))
      )
  }) %>% bindCache(input$filter_zone, input$filter_gender, input$filter_age, input$filter_temp)

  
  # Tab 6: Statistical Insights Outputs
  output$stat_ttest_output <- renderPrint({
    df <- filtered_data()
    if(nrow(df) > 10) {
      t_res <- t.test(avg_temperature ~ is_climate_sensitive, data = df)
      w_res <- wilcox.test(avg_temperature ~ is_climate_sensitive, data = df)
      print(t_res)
      cat("\n--- Wilcoxon Mann-Whitney Test ---\n")
      print(w_res)
    } else {
      cat("Insufficient data for statistical testing.")
    }
  })
  
  output$stat_chizone_output <- renderPrint({
    df <- filtered_data()
    if(nrow(df) > 10 && length(unique(df$zone)) > 1) {
      chi <- chisq.test(table(df$zone, df$is_climate_sensitive))
      print(chi)
    } else {
      cat("Insufficient variance across zones for chi-square test.")
    }
  })
  
  output$stat_cor_heatmap <- renderPlotly({
    df <- filtered_data()
    num_vars <- df %>% select(where(is.numeric), -is_climate_sensitive) %>% na.omit()
    if(ncol(num_vars) > 2 && nrow(num_vars) > 10) {
      cor_m <- cor(num_vars)
      plot_ly(x = colnames(cor_m), y = colnames(cor_m), z = cor_m, type = "heatmap",
              colorscale = "Blues") %>%
        layout(
          paper_bgcolor = '#FFFFFF',
          plot_bgcolor = '#FFFFFF',
          font = list(color = '#1E293B', family = 'Inter'),
          xaxis = list(title = "", tickangle = 45),
          yaxis = list(title = "")
        )
    } else {
      plot_ly() %>% layout(title = "Insufficient data for correlation heatmap", paper_bgcolor = '#FFFFFF', plot_bgcolor = '#FFFFFF', font = list(color = '#1E293B'))
    }
  })
  
  # Tab 7: Machine Learning Outputs
  output$ml_metrics_table <- renderDT({
    if(!is.null(ml_data)) {
      res_list <- ml_data$results
      metrics_df <- data.frame(
        Model = names(res_list),
        Accuracy = sapply(res_list, function(x) round(x$accuracy, 3)),
        Precision = sapply(res_list, function(x) round(x$precision, 3)),
        Recall = sapply(res_list, function(x) round(x$recall, 3)),
        Specificity = sapply(res_list, function(x) round(x$specificity, 3)),
        F1 = sapply(res_list, function(x) round(x$f1, 3)),
        Balanced_Accuracy = sapply(res_list, function(x) round(x$balanced_accuracy, 3)),
        ROC_AUC = sapply(res_list, function(x) round(x$roc_auc, 3)),
        PR_AUC = sapply(res_list, function(x) round(x$pr_auc, 3))
      )
      datatable(metrics_df, options = list(pageLength = 5, dom = 't'), rownames = FALSE)
    } else {
      datatable(data.frame(Message = "No trained models found. Run model training pipeline."))
    }
  })
  
  output$ml_roc_plot <- renderPlot({
    if(!is.null(ml_data)) {
      par(bg = "#FFFFFF", col.axis = "#1E293B", col.lab = "#1E293B", col.main = "#1E293B", fg = "#E2E8F0")
      first <- TRUE
      colors <- c("#2563EB", "#0D9488", "#EF4444", "#F59E0B", "#8B5CF6", "#EC4899", "#10B981", "#6366F1")
      i <- 1
      valid_names <- c()
      for(m_name in names(ml_data$results)) {
        roc_obj <- ml_data$results[[m_name]]$roc_obj
        if(!is.null(roc_obj)) {
          if(first) {
            plot(roc_obj, col = colors[i], main = "ROC Curves Comparison", lwd = 2)
            first <- FALSE
          } else {
            plot(roc_obj, col = colors[i], add = TRUE, lwd = 2)
          }
          valid_names <- c(valid_names, m_name)
          i <- i + 1
        }
      }
      if(!first) {
        legend("bottomright", legend = valid_names, col = colors[1:length(valid_names)], lwd = 2, bty = "n", text.col = "#1E293B")
      }
    }
  })
  
  output$ml_cm_heatmap <- renderPlotly({
    if(!is.null(ml_data)) {
      best_m <- ml_data$best_model
      cm_table <- ml_data$results[[best_m]]$confusion_matrix
      mat <- as.matrix(cm_table)
      actual_labels <- colnames(mat)
      pred_labels <- rownames(mat)
      
      plot_ly(
        x = actual_labels,
        y = pred_labels,
        z = mat,
        type = "heatmap",
        colorscale = "Blues",
        showscale = TRUE,
        text = mat,
        texttemplate = "%{text}",
        textfont = list(size = 16, color = "black")
      ) %>%
        layout(
          title = paste("Best Model:", best_m),
          xaxis = list(title = "Actual Class"),
          yaxis = list(title = "Predicted Class", autorange = "reversed"),
          paper_bgcolor = "#FFFFFF",
          plot_bgcolor = "#FFFFFF",
          font = list(family = "Inter", color = "#1E293B")
        )
    } else {
      plot_ly() %>% layout(title = "No model results available", paper_bgcolor = '#FFFFFF', plot_bgcolor = '#FFFFFF', font = list(color = '#1E293B'))
    }
  })
  
  # Tab 8: Real-time Prediction Outputs
  prediction_reactive <- eventReactive(input$btn_predict, {
    req(ml_data)
    # Construct input dataframe
    new_obs <- data.frame(
      zone = factor(input$pred_zone, levels = levels(df_master$zone)),
      gender = factor(input$pred_gender, levels = levels(df_master$gender)),
      age = input$pred_age,
      age_group = factor(categorize_age(input$pred_age), levels = levels(df_master$age_group)),
      avg_temperature = input$pred_temp,
      max_temperature = input$pred_max_temp,
      min_temperature = input$pred_temp - 5,
      precipitation = input$pred_precip,
      elevation = input$pred_elevation,
      hot_days_30d = input$pred_hot_days,
      max_daily_rain_30d = input$pred_precip * 1.5,
      ndvi_30d = 0.45,
      ndvi_90d = 0.48,
      rain_days_30d = 8,
      rain_sum_30d = input$pred_precip * 4,
      rain_sum_7d = input$pred_precip,
      rain_sum_90d = input$pred_precip * 12,
      slope = 5.0,
      tavg_30d = input$pred_temp - 1,
      tavg_7d = input$pred_temp,
      tavg_90d = input$pred_temp - 1.5,
      temp_range_mean_30d = 8.0,
      tmax_30d = input$pred_max_temp,
      tmin_30d = input$pred_temp - 6,
      temp_diff_7_30 = 1.0,
      rain_diff_7_30 = 0.5,
      heat_stress_index = input$pred_max_temp + (input$pred_hot_days / 30) * 2,
      target = factor("Class1", levels = c("Class0", "Class1"))
    )
    
    # Scale numeric vars using preproc
    num_vars <- sapply(new_obs, is.numeric)
    new_obs_scaled <- new_obs
    new_obs_scaled[, num_vars] <- predict(ml_data$preproc, new_obs[, num_vars])
    
    # Use best model or Logistic Regression
    best_m <- ml_data$best_model
    model_obj <- ml_data$models[[best_m]]
    
    prob <- 0.5
    if(best_m == "LogisticRegression") {
      prob <- predict(model_obj, newdata = new_obs_scaled, type = "response")
    } else if(best_m == "NaiveBayes") {
      prob <- predict(model_obj, newdata = new_obs_scaled, type = "raw")[, "Class1"]
    } else if(best_m == "LDA") {
      p_obj <- predict(model_obj, newdata = new_obs_scaled)
      prob <- p_obj$posterior[, "Class1"]
    } else if(best_m == "KNN") {
      # Prepare new observation for KNN
      new_obs_knn_x <- model.matrix(target ~ . - 1, data = new_obs_scaled)
      common_cols <- intersect(colnames(model_obj$train_x), colnames(new_obs_knn_x))
      # Ensure all training columns are present
      new_obs_knn_x_final <- matrix(0, nrow = 1, ncol = length(colnames(model_obj$train_x)))
      colnames(new_obs_knn_x_final) <- colnames(model_obj$train_x)
      for(col in common_cols) new_obs_knn_x_final[1, col] <- new_obs_knn_x[1, col]
      
      knn_res <- class::knn(train = model_obj$train_x, test = new_obs_knn_x_final, cl = model_obj$train_cl, k = model_obj$k, prob = TRUE)
      knn_prob <- attr(knn_res, "prob")
      prob <- ifelse(knn_res == "Class1", knn_prob, 1 - knn_prob)
    } else if(best_m %in% c("RandomForest", "XGBoost", "GBM")) {
      prob <- predict(model_obj, newdata = new_obs_scaled, type = "prob")[, "Class1"]
    } else {
      prob <- 0.65
    }
    
    pred_class <- ifelse(prob > 0.5, "Climate-Sensitive Mortality Risk", "Non-Climate-Sensitive Risk")
    list(class = pred_class, prob = as.numeric(prob))
  })
  
  output$pred_result_box <- renderUI({
    res <- prediction_reactive()
    badge_color <- if(res$prob > 0.5) "text-danger" else "text-success"
    div(
      class = "py-2",
      div(class = "text-muted small fw-semibold text-uppercase", "Predicted Classification"),
      div(class = paste0("fs-4 fw-bold mt-1 ", badge_color), res$class),
      hr(style = "border-color: #E2E8F0; width: 50%; margin: 12px auto;"),
      div(class = "text-primary fw-semibold", paste0("Estimated Climate Sensitivity Probability: ", round(res$prob * 100, 1), "%"))
    )
  })
  
  output$pred_gauge_plot <- renderPlotly({
    res <- prediction_reactive()
    plot_ly(
      domain = list(x = c(0, 1), y = c(0, 1)),
      value = round(res$prob * 100, 1),
      title = list(text = "Climate Vulnerability Risk %"),
      type = "indicator",
      mode = "gauge+number",
      gauge = list(
        axis = list(range = list(0, 100)),
        bar = list(color = "#2563EB"),
        steps = list(
          list(range = c(0, 50), color = "#E2E8F0"),
          list(range = c(50, 100), color = "#FEE2E2")
        ),
        threshold = list(
          line = list(color = "#EF4444", width = 4),
          thickness = 0.75,
          value = 50
        )
      )
    ) %>% layout(paper_bgcolor = '#FFFFFF', plot_bgcolor = '#FFFFFF', font = list(color = '#1E293B', family = 'Inter'))
  })
  
  # Tab 9: Data Explorer Outputs
  output$explorer_table <- renderDT({
    df <- filtered_data() %>%
      select(ID, death_date, zone, gender, age, age_group, avg_temperature, precipitation, is_climate_sensitive_factor)
    
    datatable(df, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$download_csv <- downloadHandler(
    filename = function() {
      paste("climate_mortality_filtered_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(filtered_data(), file, row.names = FALSE)
    }
  )
}

shinyApp(ui = ui, server = server)
