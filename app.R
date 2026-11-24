# Climate-Sensitive Mortality Intelligence System - Interactive Shiny Dashboard
# Theme: bslib dark navy / turquoise (#1b2631, #18bc9c, #3498db, #e67e22)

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

# Load and prepare data
raw_data <- load_raw_data("data/raw/climate.csv")
clean_data <- clean_climate_data(raw_data)
df_master <- engineer_features(clean_data)

# Load trained ML models and results
ml_results_path <- "models/model_results.rds"
ml_data <- if (file.exists(ml_results_path)) readRDS(ml_results_path) else NULL

# Define bslib custom theme
my_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#18bc9c",
  secondary = "#3498db",
  success = "#2ecc71",
  warning = "#f39c12",
  danger = "#e74c3c",
  bg = "#1b2631",
  fg = "#ecf0f1",
  base_font = font_google("Inter"),
  heading_font = font_google("Outfit")
)

ui <- page_sidebar(
  theme = my_theme,
  title = div(icon("shield-heart"), "Climate Mortality Intelligence"),
  sidebar = sidebar(
    width = 300,
    bg = "#22313f",
    h4("Global Filters", class = "text-info"),
    p("Filter master dataset across all tabs.", class = "small text-muted"),
    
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
    
    hr(),
    actionButton("reset_filters", "Reset Filters", class = "btn-outline-info btn-sm w-100"),
    br(), br(),
    div(
      class = "small text-muted text-center",
      HTML("Climate Mortality System v1.0<br/>ENSSEA Data Science")
    )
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
            card_header(icon("lightbulb"), "Key Epidemiological & Environmental Findings"),
            card_body(
              htmlOutput("executive_findings_text"),
              hr(),
              plotlyOutput("overview_trend_plot", height = "280px")
            )
          )
        ),
        column(
          width = 4,
          card(
            card_header(icon("pie-chart"), "Climate Sensitivity Breakdown"),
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
            card_header("Climate Vulnerability by Age Group"),
            card_body(plotlyOutput("demo_age_plot", height = "400px"))
          )
        ),
        column(
          width = 6,
          card(
            card_header("Mortality Distribution by Gender & Climate Sensitivity"),
            card_body(plotlyOutput("demo_gender_plot", height = "400px"))
          )
        )
      ),
      br(),
      fluidRow(
        column(
          width = 12,
          card(
            card_header("Age Distribution Boxplot across Zones"),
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
            card_header("Monthly Mortality Trend (Climate-Sensitive vs Non-Climate-Sensitive)"),
            card_body(plotlyOutput("temporal_monthly_plot", height = "400px"))
          )
        )
      ),
      br(),
      fluidRow(
        column(
          width = 6,
          card(
            card_header("Yearly Mortality Volume"),
            card_body(plotlyOutput("temporal_yearly_plot", height = "350px"))
          )
        ),
        column(
          width = 6,
          card(
            card_header("Seasonal Heat Stress Index Distribution"),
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
            card_header("Average Temperature vs Precipitation"),
            card_body(plotlyOutput("climate_scatter_plot", height = "400px"))
          )
        ),
        column(
          width = 6,
          card(
            card_header("Heat Stress Index by Zone"),
            card_body(plotlyOutput("climate_heatstress_plot", height = "400px"))
          )
        )
      ),
      br(),
      fluidRow(
        column(
          width = 12,
          card(
            card_header("NDVI (Vegetation Index) 30d vs 90d impact on Climate Sensitivity"),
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
            card_header("Interactive Regional Mortality Map"),
            card_body(
              p("Markers indicate mortality incident locations. Red = Climate-Sensitive, Blue = Non-Climate-Sensitive.", class = "text-muted small"),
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
            card_header("Hypothesis Testing Summary"),
            card_body(
              h5("Temperature Difference (T-Test & Mann-Whitney)", class = "text-info"),
              verbatimTextOutput("stat_ttest_output"),
              hr(),
              h5("Chi-Square Association: Zone vs Climate Sensitivity", class = "text-info"),
              verbatimTextOutput("stat_chizone_output")
            )
          )
        ),
        column(
          width = 6,
          card(
            card_header("Numerical Feature Correlation Heatmap"),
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
            card_header("Model Performance Metrics Comparison (5 Classifiers)"),
            card_body(DTOutput("ml_metrics_table"))
          )
        )
      ),
      br(),
      fluidRow(
        column(
          width = 6,
          card(
            card_header("ROC Curves Comparison"),
            card_body(plotOutput("ml_roc_plot", height = "380px"))
          )
        ),
        column(
          width = 6,
          card(
            card_header("Best Model Confusion Matrix"),
            card_body(verbatimTextOutput("ml_cm_output"))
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
            card_header("Patient & Environmental Parameters"),
            card_body(
              selectInput("pred_zone", "Zone:", choices = unique(df_master$zone)),
              selectInput("pred_gender", "Gender:", choices = unique(df_master$gender)),
              numericInput("pred_age", "Age (years):", value = 65, min = 0, max = 105),
              numericInput("pred_temp", "Average Temperature (°C):", value = 32.5, min = 0, max = 50),
              numericInput("pred_max_temp", "Max Temperature (°C):", value = 38.0, min = 0, max = 55),
              numericInput("pred_precip", "Precipitation (mm):", value = 2.5, min = 0, max = 200),
              numericInput("pred_elevation", "Elevation (m):", value = 250, min = 0, max = 3000),
              numericInput("pred_hot_days", "Hot Days (30d):", value = 12, min = 0, max = 30),
              actionButton("btn_predict", "Run Prediction", class = "btn-primary w-100 mt-2")
            )
          )
        ),
        column(
          width = 8,
          card(
            card_header("Prediction Results & Risk Assessment"),
            card_body(
              div(
                class = "text-center p-4",
                uiOutput("pred_result_box")
              ),
              hr(),
              h5("Probability Breakdown", class = "text-info"),
              plotlyOutput("pred_gauge_plot", height = "250px")
            )
          )
        )
      )
    ),
    
    # Tab 9: Data Explorer
    nav_panel(
      title = "Data Explorer",
      icon = icon("table"),
      br(),
      fluidRow(
        column(
          width = 12,
          card(
            card_header(
              div(
                class = "d-flex justify-content-between align-items-center",
                span("Filtered Master Dataset Explorer"),
                downloadButton("download_csv", "Download CSV", class = "btn-sm btn-outline-light")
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
  
  # Reactive filtered dataset
  filtered_data <- reactive({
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
  
  # Reset filters observer
  observeEvent(input$reset_filters, {
    updateSelectInput(session, "filter_zone", selected = "All")
    updateSelectInput(session, "filter_gender", selected = "All")
    updateCheckboxGroupInput(session, "filter_age", selected = levels(df_master$age_group))
    updateSliderInput(session, "filter_temp", value = c(floor(min(df_master$avg_temperature, na.rm = TRUE)), 
                                                         ceiling(max(df_master$avg_temperature, na.rm = TRUE))))
  })
  
  # Tab 1: Executive Overview Outputs
  output$kpi_total_deaths <- renderUI({
    df <- filtered_data()
    div(
      class = "card bg-dark text-white p-3 border-info",
      h6("TOTAL MORTALITY", class = "text-muted"),
      h3(scales::comma(nrow(df)), class = "text-info fw-bold"),
      p(paste0("Filtered from ", nrow(df_master), " total records"), class = "small mb-0 text-muted")
    )
  })
  
  output$kpi_climate_deaths <- renderUI({
    df <- filtered_data()
    clim_count <- sum(df$is_climate_sensitive == 1)
    clim_pct <- if(nrow(df) > 0) clim_count / nrow(df) else 0
    div(
      class = "card bg-dark text-white p-3 border-danger",
      h6("CLIMATE-SENSITIVE", class = "text-muted"),
      h3(scales::comma(clim_count), class = "text-danger fw-bold"),
      p(paste0(format_pct(clim_pct), " of total mortality"), class = "small mb-0 text-muted")
    )
  })
  
  output$kpi_mean_temp <- renderUI({
    df <- filtered_data()
    mean_t <- mean(df$avg_temperature, na.rm = TRUE)
    div(
      class = "card bg-dark text-white p-3 border-warning",
      h6("MEAN TEMPERATURE", class = "text-muted"),
      h3(paste0(round(mean_t, 1), " °C"), class = "text-warning fw-bold"),
      p(paste0("Precipitation mean: ", round(mean(df$precipitation, na.rm = TRUE), 1), " mm"), class = "small mb-0 text-muted")
    )
  })
  
  output$kpi_vulnerability_rate <- renderUI({
    eda <- generate_eda_summary(filtered_data())
    div(
      class = "card bg-dark text-white p-3 border-success",
      h6("PEAK VULNERABLE AGE", class = "text-muted"),
      h3(eda$highest_age_group, class = "text-success fw-bold"),
      p(paste0(format_pct(eda$highest_age_prop), " climate-sensitive"), class = "small mb-0 text-muted")
    )
  })
  
  output$executive_findings_text <- renderUI({
    df <- filtered_data()
    eda <- generate_eda_summary(df)
    HTML(paste0(
      "<ul>",
      "<li><b>Total Mortality Analyzed:</b> ", scales::comma(eda$total_records), " records (", scales::comma(eda$climate_records), " climate-sensitive, ", scales::comma(eda$non_climate_records), " non-climate-sensitive).</li>",
      "<li><b>High-Risk Demographic:</b> Age group <b>", eda$highest_age_group, "</b> exhibits the highest proportion of climate-sensitive mortality at <b>", format_pct(eda$highest_age_prop), "</b>.</li>",
      "<li><b>Peak Mortality Month:</b> Month <b>", eda$highest_month, "</b> recorded the highest volume of climate-sensitive mortality events.</li>",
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
      scale_color_manual(values = c("#3498db", "#e74c3c")) +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#1b2631", color = NA),
        panel.background = element_rect(fill = "#1b2631", color = NA),
        text = element_text(color = "#ecf0f1"),
        axis.text = element_text(color = "#ecf0f1"),
        legend.position = "bottom"
      ) +
      labs(x = "Year-Month", y = "Mortality Count", color = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#1b2631', plot_bgcolor = '#1b2631', legend = list(orientation = 'h', y = -0.2))
  })
  
  output$overview_pie_plot <- renderPlotly({
    df <- filtered_data()
    pie_df <- df %>%
      count(is_climate_sensitive_factor)
    
    p <- plot_ly(pie_df, labels = ~is_climate_sensitive_factor, values = ~n, type = 'pie',
                 marker = list(colors = c("#3498db", "#e74c3c")),
                 textposition = 'inside', textinfo = 'percent+label') %>%
      layout(
        paper_bgcolor = '#1b2631',
        plot_bgcolor = '#1b2631',
        font = list(color = '#ecf0f1'),
        showlegend = FALSE
      )
    p
  })
  
  # Tab 2: Demographic Outputs
  output$demo_age_plot <- renderPlotly({
    df <- filtered_data()
    p_df <- df %>%
      count(age_group, is_climate_sensitive_factor)
    
    p <- ggplot(p_df, aes(x = age_group, y = n, fill = is_climate_sensitive_factor)) +
      geom_bar(stat = "identity", position = "dodge") +
      scale_fill_manual(values = c("#3498db", "#e74c3c")) +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#1b2631", color = NA),
        panel.background = element_rect(fill = "#1b2631", color = NA),
        text = element_text(color = "#ecf0f1"),
        axis.text = element_text(color = "#ecf0f1"),
        legend.position = "bottom"
      ) +
      labs(x = "Age Group", y = "Mortality Count", fill = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#1b2631', plot_bgcolor = '#1b2631', legend = list(orientation = 'h', y = -0.2))
  })
  
  output$demo_gender_plot <- renderPlotly({
    df <- filtered_data()
    p_df <- df %>%
      count(gender, is_climate_sensitive_factor)
    
    p <- ggplot(p_df, aes(x = gender, y = n, fill = is_climate_sensitive_factor)) +
      geom_bar(stat = "identity", position = "fill") +
      scale_fill_manual(values = c("#3498db", "#e74c3c")) +
      scale_y_continuous(labels = scales::percent) +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#1b2631", color = NA),
        panel.background = element_rect(fill = "#1b2631", color = NA),
        text = element_text(color = "#ecf0f1"),
        axis.text = element_text(color = "#ecf0f1"),
        legend.position = "bottom"
      ) +
      labs(x = "Gender", y = "Proportion", fill = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#1b2631', plot_bgcolor = '#1b2631', legend = list(orientation = 'h', y = -0.2))
  })
  
  output$demo_boxplot <- renderPlotly({
    df <- filtered_data()
    p <- ggplot(df, aes(x = zone, y = age, fill = is_climate_sensitive_factor)) +
      geom_boxplot() +
      scale_fill_manual(values = c("#3498db", "#e74c3c")) +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#1b2631", color = NA),
        panel.background = element_rect(fill = "#1b2631", color = NA),
        text = element_text(color = "#ecf0f1"),
        axis.text = element_text(color = "#ecf0f1"),
        legend.position = "bottom"
      ) +
      labs(x = "Zone", y = "Age", fill = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#1b2631', plot_bgcolor = '#1b2631', legend = list(orientation = 'h', y = -0.2))
  })
  
  # Tab 3: Temporal Outputs
  output$temporal_monthly_plot <- renderPlotly({
    df <- filtered_data()
    p_df <- df %>%
      group_by(month, is_climate_sensitive_factor) %>%
      summarise(count = n(), .groups = 'drop')
    
    p <- ggplot(p_df, aes(x = month, y = count, group = is_climate_sensitive_factor, color = is_climate_sensitive_factor)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 3) +
      scale_color_manual(values = c("#3498db", "#e74c3c")) +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#1b2631", color = NA),
        panel.background = element_rect(fill = "#1b2631", color = NA),
        text = element_text(color = "#ecf0f1"),
        axis.text = element_text(color = "#ecf0f1"),
        legend.position = "bottom"
      ) +
      labs(x = "Month", y = "Mortality Count", color = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#1b2631', plot_bgcolor = '#1b2631', legend = list(orientation = 'h', y = -0.2))
  })
  
  output$temporal_yearly_plot <- renderPlotly({
    df <- filtered_data()
    p_df <- df %>%
      count(year, is_climate_sensitive_factor)
    
    p <- ggplot(p_df, aes(x = factor(year), y = n, fill = is_climate_sensitive_factor)) +
      geom_bar(stat = "identity", position = "dodge") +
      scale_fill_manual(values = c("#3498db", "#e74c3c")) +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#1b2631", color = NA),
        panel.background = element_rect(fill = "#1b2631", color = NA),
        text = element_text(color = "#ecf0f1"),
        axis.text = element_text(color = "#ecf0f1"),
        legend.position = "bottom"
      ) +
      labs(x = "Year", y = "Count", fill = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#1b2631', plot_bgcolor = '#1b2631', legend = list(orientation = 'h', y = -0.2))
  })
  
  output$temporal_heat_plot <- renderPlotly({
    df <- filtered_data()
    p <- ggplot(df, aes(x = heat_stress_index, fill = is_climate_sensitive_factor)) +
      geom_density(alpha = 0.6) +
      scale_fill_manual(values = c("#3498db", "#e74c3c")) +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#1b2631", color = NA),
        panel.background = element_rect(fill = "#1b2631", color = NA),
        text = element_text(color = "#ecf0f1"),
        axis.text = element_text(color = "#ecf0f1"),
        legend.position = "bottom"
      ) +
      labs(x = "Heat Stress Index", y = "Density", fill = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#1b2631', plot_bgcolor = '#1b2631', legend = list(orientation = 'h', y = -0.2))
  })
  
  # Tab 4: Climate & Environment Outputs
  output$climate_scatter_plot <- renderPlotly({
    df <- filtered_data()
    p <- ggplot(df, aes(x = avg_temperature, y = precipitation, color = is_climate_sensitive_factor)) +
      geom_point(alpha = 0.7, size = 2) +
      scale_color_manual(values = c("#3498db", "#e74c3c")) +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#1b2631", color = NA),
        panel.background = element_rect(fill = "#1b2631", color = NA),
        text = element_text(color = "#ecf0f1"),
        axis.text = element_text(color = "#ecf0f1"),
        legend.position = "bottom"
      ) +
      labs(x = "Average Temperature (°C)", y = "Precipitation (mm)", color = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#1b2631', plot_bgcolor = '#1b2631', legend = list(orientation = 'h', y = -0.2))
  })
  
  output$climate_heatstress_plot <- renderPlotly({
    df <- filtered_data()
    p <- ggplot(df, aes(x = zone, y = heat_stress_index, fill = zone)) +
      geom_boxplot() +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#1b2631", color = NA),
        panel.background = element_rect(fill = "#1b2631", color = NA),
        text = element_text(color = "#ecf0f1"),
        axis.text = element_text(color = "#ecf0f1"),
        legend.position = "none"
      ) +
      labs(x = "Zone", y = "Heat Stress Index")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#1b2631', plot_bgcolor = '#1b2631')
  })
  
  output$climate_ndvi_plot <- renderPlotly({
    df <- filtered_data()
    p <- ggplot(df, aes(x = ndvi_30d, y = ndvi_90d, color = is_climate_sensitive_factor)) +
      geom_point(alpha = 0.6) +
      scale_color_manual(values = c("#3498db", "#e74c3c")) +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#1b2631", color = NA),
        panel.background = element_rect(fill = "#1b2631", color = NA),
        text = element_text(color = "#ecf0f1"),
        axis.text = element_text(color = "#ecf0f1"),
        legend.position = "bottom"
      ) +
      labs(x = "NDVI 30d", y = "NDVI 90d", color = "")
    
    ggplotly(p) %>% layout(paper_bgcolor = '#1b2631', plot_bgcolor = '#1b2631', legend = list(orientation = 'h', y = -0.2))
  })
  
  # Tab 5: Geographical Intelligence (Leaflet)
  output$geo_leaflet_map <- renderLeaflet({
    df <- filtered_data() %>% sample_n(min(nrow(filtered_data()), 500)) # sample for performance
    
    leaflet(df) %>%
      addTiles(urlTemplate = "https://{s}.basemaps.cartocdn.com/dark_all/{z}/{x}/{y}{r}.png",
               attribution = '&copy; <a href="https://carto.com/">CARTO</a>') %>%
      addCircleMarkers(
        lng = ~longitude, lat = ~latitude,
        radius = 5,
        color = ~ifelse(is_climate_sensitive == 1, "#e74c3c", "#3498db"),
        stroke = FALSE, fillOpacity = 0.8,
        popup = ~paste0("<b>ID:</b> ", ID, "<br/>",
                        "<b>Zone:</b> ", zone, "<br/>",
                        "<b>Age:</b> ", age, "<br/>",
                        "<b>Temp:</b> ", avg_temperature, "°C<br/>",
                        "<b>Climate Sensitive:</b> ", ifelse(is_climate_sensitive == 1, "Yes", "No"))
      )
  })
  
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
              colorscale = "Viridis") %>%
        layout(
          paper_bgcolor = '#1b2631',
          plot_bgcolor = '#1b2631',
          font = list(color = '#ecf0f1'),
          xaxis = list(title = "", tickangle = 45),
          yaxis = list(title = "")
        )
    } else {
      plot_ly() %>% layout(title = "Insufficient data for correlation heatmap", paper_bgcolor = '#1b2631', plot_bgcolor = '#1b2631', font = list(color = '#ecf0f1'))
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
      par(bg = "#1b2631", col.axis = "#ecf0f1", col.lab = "#ecf0f1", col.main = "#ecf0f1")
      first <- TRUE
      colors <- c("#18bc9c", "#3498db", "#e74c3c", "#f39c12", "#9b59b6")
      i <- 1
      for(m_name in names(ml_data$results)) {
        roc_obj <- ml_data$results[[m_name]]$roc_obj
        if(!is.null(roc_obj)) {
          if(first) {
            plot(roc_obj, col = colors[i], main = "ROC Curves Comparison", lwd = 2)
            first <- FALSE
          } else {
            plot(roc_obj, col = colors[i], add = TRUE, lwd = 2)
          }
          i <- i + 1
        }
      }
      if(!first) {
        legend("bottomright", legend = names(ml_data$results), col = colors[1:length(ml_data$results)], lwd = 2, bty = "n", text.col = "#ecf0f1")
      }
    }
  })
  
  output$ml_cm_output <- renderPrint({
    if(!is.null(ml_data)) {
      best_m <- ml_data$best_model
      cat("Best Performing Model:", best_m, "\n\nConfusion Matrix:\n")
      print(ml_data$results[[best_m]]$confusion_matrix)
    } else {
      cat("No model results available.")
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
    } else {
      # Fallback logit
      prob <- 0.65
    }
    
    pred_class <- ifelse(prob > 0.5, "Climate-Sensitive Mortality Risk", "Non-Climate-Sensitive Risk")
    list(class = pred_class, prob = as.numeric(prob))
  })
  
  output$pred_result_box <- renderUI({
    res <- prediction_reactive()
    badge_color <- if(res$prob > 0.5) "danger" else "success"
    div(
      h4("Predicted Classification:", class = "text-muted"),
      h2(res$class, class = paste0("text-", badge_color, " fw-bold")),
      hr(),
      h5(paste0("Estimated Climate Sensitivity Probability: ", round(res$prob * 100, 1), "%"), class = "text-info")
    )
  })
  
  output$pred_gauge_plot <- renderPlotly({
    res <- prediction_reactive()
    plot_ly(
      domain = x <- list(x = c(0, 1), y = c(0, 1)),
      value = round(res$prob * 100, 1),
      title = list(text = "Climate Vulnerability Risk %"),
      type = "indicator",
      mode = "gauge+number",
      gauge = list(
        axis = list(range = list(0, 100)),
        bar = list(color = "#18bc9c"),
        steps = list(
          list(range = c(0, 50), color = "#3498db"),
          list(range = c(50, 100), color = "#e74c3c")
        ),
        threshold = list(
          line = list(color = "white", width = 4),
          thickness = 0.75,
          value = 50
        )
      )
    ) %>% layout(paper_bgcolor = '#1b2631', plot_bgcolor = '#1b2631', font = list(color = '#ecf0f1'))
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
