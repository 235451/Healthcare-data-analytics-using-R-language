# ADVANCED HEALTHCARE ANALYTICS DASHBOARD WITH STOCK MARKET VISUALIZATIONS
# =========================================================================

# Install required packages if needed
required_packages <- c("shiny", "shinydashboard", "plotly", "tidyverse", 
                       "DT", "lubridate", "viridis", "RColorBrewer", 
                       "quantmod", "TTR", "PerformanceAnalytics")
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages)

# Load libraries
library(shiny)
library(shinydashboard)
library(plotly)
library(tidyverse)
library(DT)
library(lubridate)
library(viridis)
library(RColorBrewer)
library(quantmod)
library(TTR)
library(PerformanceAnalytics)

# Load and preprocess data
df <- read.csv("healthcare_dataset.csv", stringsAsFactors = FALSE)

# Data cleaning and transformation
df_clean <- df %>%
  rename_with(~tolower(gsub("[ .]", "_", .))) %>%
  mutate(
    # Clean and format dates
    date_of_admission = as.Date(date_of_admission),
    discharge_date = as.Date(discharge_date),
    
    # Clean text fields
    name = str_to_title(str_trim(name)),
    gender = str_to_title(str_trim(gender)),
    medical_condition = str_to_title(str_trim(medical_condition)),
    doctor = str_to_title(str_trim(doctor)),
    hospital = str_to_title(str_trim(hospital)),
    insurance_provider = str_to_title(str_trim(insurance_provider)),
    admission_type = str_to_title(str_trim(admission_type)),
    medication = str_to_title(str_trim(medication)),
    test_results = str_to_title(str_trim(test_results)),
    
    # Calculate derived metrics
    length_of_stay = as.numeric(discharge_date - date_of_admission),
    
    # Extract month number
    admission_month_num = month(date_of_admission),
    admission_year = year(date_of_admission),
    admission_year_month = format(date_of_admission, "%Y-%m"),
    
    # Create age groups
    age_group = cut(age,
                    breaks = c(0, 18, 30, 45, 60, 75, 100),
                    labels = c("0-18", "19-30", "31-45", "46-60", "61-75", "75+"),
                    include.lowest = TRUE),
    
    # Create volume metric (number of patients per time unit)
    admission_date = as.Date(date_of_admission)
  ) %>%
  arrange(date_of_admission)

# Convert month numbers to names for display
month_names <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", 
                 "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")

df_clean <- df_clean %>%
  mutate(admission_month_name = month_names[admission_month_num])

# Create time series data for stock-like visualizations
create_healthcare_time_series <- function(df, time_unit = "day") {
  
  if(time_unit == "day") {
    ts_data <- df %>%
      group_by(admission_date) %>%
      summarise(
        open = first(billing_amount),
        high = max(billing_amount),
        low = min(billing_amount),
        close = last(billing_amount),
        volume = n(),  # Number of admissions
        avg_age = mean(age, na.rm = TRUE),
        avg_stay = mean(length_of_stay, na.rm = TRUE),
        total_billing = sum(billing_amount, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(admission_date) %>%
      mutate(
        date = admission_date
      )
    
    # Calculate technical indicators if we have enough data
    if(nrow(ts_data) > 30) {
      ts_data$sma_7 <- SMA(ts_data$close, n = 7)
      ts_data$sma_30 <- SMA(ts_data$close, n = 30)
      ts_data$rsi <- RSI(ts_data$close, n = 14)
      
      # MACD calculation (handle differently)
      if(nrow(ts_data) > 35) {
        macd_values <- MACD(ts_data$close, nFast = 12, nSlow = 26, nSig = 9)
        if(is.xts(macd_values)) {
          ts_data$macd_line <- as.numeric(macd_values$macd)
          ts_data$signal_line <- as.numeric(macd_values$signal)
        } else {
          ts_data$macd_line <- NA
          ts_data$signal_line <- NA
        }
      } else {
        ts_data$macd_line <- NA
        ts_data$signal_line <- NA
      }
    } else {
      ts_data$sma_7 <- NA
      ts_data$sma_30 <- NA
      ts_data$rsi <- NA
      ts_data$macd_line <- NA
      ts_data$signal_line <- NA
    }
  }
  
  return(ts_data)
}

# Generate time series data
ts_data <- create_healthcare_time_series(df_clean)

# UI Definition
ui <- dashboardPage(
  skin = "black",
  
  dashboardHeader(
    title = tags$div(
      tags$span("🏥 ", style = "color: #FFD700;"),
      tags$span("HEALTHCARE ANALYTICS TRADING DESK", 
                style = "color: #FFD700; font-family: Arial, sans-serif; font-size: 20px;"),
      tags$span(" 📊", style = "color: #FFD700;")
    ),
    titleWidth = 450
  ),
  
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      id = "sidebar",
      style = "background-color: #111111;",
      
      menuItem("📈 TRADING DESK", tabName = "trading", icon = icon("chart-line")),
      menuItem("🔥 HEAT MAP", tabName = "heatmap", icon = icon("fire")),
      menuItem("📊 CANDLESTICK", tabName = "candlestick", icon = icon("chart-bar")),
      menuItem("💰 REVENUE", tabName = "revenue", icon = icon("money-bill-wave")),
      menuItem("📋 RAW DATA", tabName = "data", icon = icon("database")),
      
      hr(style = "border-color: #333333;"),
      
      # Filters
      h4("🔧 FILTERS", style = "color: #FFD700; padding-left: 15px; margin-top: 20px;"),
      
      dateRangeInput(
        "date_range",
        "📅 Date Range:",
        start = min(df_clean$date_of_admission),
        end = max(df_clean$date_of_admission),
        min = min(df_clean$date_of_admission),
        max = max(df_clean$date_of_admission)
      ),
      
      selectInput(
        "hospital_filter",
        "🏥 Hospital:",
        choices = c("ALL", unique(df_clean$hospital)),
        selected = "ALL",
        multiple = TRUE
      ),
      
      selectInput(
        "condition_filter",
        "⚕️ Medical Condition:",
        choices = c("ALL", unique(df_clean$medical_condition)),
        selected = "ALL",
        multiple = TRUE
      ),
      
      sliderInput(
        "age_range",
        "👥 Age Range:",
        min = min(df_clean$age, na.rm = TRUE),
        max = max(df_clean$age, na.rm = TRUE),
        value = c(min(df_clean$age, na.rm = TRUE), max(df_clean$age, na.rm = TRUE))
      ),
      
      actionButton(
        "reset_filters",
        "🔄 Reset Filters",
        icon = icon("sync"),
        style = "background-color: #FFD700; color: #000000; font-weight: bold; border: none; margin-top: 20px; width: 90%;"
      )
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/5.15.3/css/all.min.css"),
      tags$style(HTML("
        /* Dark theme body */
        body {
          background-color: #000000 !important;
          color: #FFFFFF !important;
          font-family: Arial, sans-serif;
        }
        
        .content-wrapper, .right-side {
          background-color: #000000;
        }
        
        /* Box styling with golden borders */
        .box {
          background-color: #111111 !important;
          border-radius: 10px;
          border: 2px solid #333333 !important;
          margin-bottom: 20px;
          box-shadow: 0 0 15px rgba(255, 215, 0, 0.1);
          transition: all 0.3s ease;
        }
        
        .box:hover {
          border-color: #FFD700 !important;
          box-shadow: 0 0 25px rgba(255, 215, 0, 0.3);
        }
        
        .box-header {
          background-color: #1a1a1a !important;
          border-bottom: 3px solid #FFD700 !important;
          color: #FFD700 !important;
          font-size: 18px;
          padding: 15px;
          border-radius: 10px 10px 0 0;
          font-weight: bold;
        }
        
        /* Value boxes with stock market style */
        .small-box {
          border-radius: 10px;
          border: 2px solid #333333;
          background: linear-gradient(135deg, #1a1a1a 0%, #000000 100%) !important;
          color: #FFFFFF !important;
          margin-bottom: 15px;
          transition: all 0.3s ease;
          box-shadow: 0 4px 15px rgba(0,0,0,0.5);
        }
        
        .small-box:hover {
          transform: translateY(-5px);
          border-color: #FFD700;
          box-shadow: 0 8px 25px rgba(255, 215, 0, 0.4);
        }
        
        .small-box .icon {
          color: #FFD700 !important;
          opacity: 0.8;
        }
        
        .small-box h3 {
          color: #FFD700 !important;
          font-weight: bold;
        }
        
        /* Custom buttons */
        .btn-primary {
          background-color: #FFD700 !important;
          color: #000000 !important;
          border: none;
          font-weight: bold;
          border-radius: 5px;
        }
        
        .btn-primary:hover {
          background-color: #B8860B !important;
          transform: scale(1.05);
        }
        
        /* Table styling */
        .dataTables_wrapper {
          color: #FFFFFF;
        }
        
        table.dataTable {
          background-color: #111111 !important;
          color: #FFFFFF !important;
          border: 1px solid #333333;
        }
        
        table.dataTable thead th {
          background-color: #1a1a1a !important;
          color: #FFD700 !important;
          border-bottom: 2px solid #FFD700 !important;
          font-weight: bold;
        }
        
        table.dataTable tbody tr {
          background-color: #111111 !important;
          color: #FFFFFF !important;
          border-bottom: 1px solid #333333;
        }
        
        table.dataTable tbody tr:hover {
          background-color: #222222 !important;
          color: #FFD700 !important;
        }
        
        /* Plotly customization */
        .plotly-graph-div {
          background-color: #000000 !important;
        }
        
        /* Golden glow on hover */
        .golden-glow {
          transition: all 0.3s ease;
        }
        
        .golden-glow:hover {
          filter: drop-shadow(0 0 15px rgba(255, 215, 0, 0.7));
        }
        
        /* Custom scrollbar */
        ::-webkit-scrollbar {
          width: 8px;
          background: #000000;
        }
        
        ::-webkit-scrollbar-thumb {
          background: #FFD700;
          border-radius: 4px;
        }
        
        /* Sidebar menu items */
        .sidebar-menu > li > a {
          border-left: 3px solid transparent;
          transition: all 0.3s ease;
        }
        
        .sidebar-menu > li > a:hover {
          border-left: 3px solid #FFD700;
          background-color: #222222 !important;
        }
      "))
    ),
    
    tabItems(
      # TRADING DESK TAB
      tabItem(
        tabName = "trading",
        fluidRow(
          # Key Metrics
          valueBoxOutput("total_patients", width = 3),
          valueBoxOutput("total_revenue", width = 3),
          valueBoxOutput("avg_stay", width = 3),
          valueBoxOutput("avg_billing", width = 3)
        ),
        
        fluidRow(
          # Main Trading Chart
          box(
            title = "📈 PATIENT VOLUME TRADING CHART",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            height = "550px",
            plotlyOutput("trading_chart", height = "500px") %>%
              tagAppendAttributes(class = "golden-glow")
          )
        )
      ),
      
      # HEAT MAP TAB
      tabItem(
        tabName = "heatmap",
        fluidRow(
          box(
            title = "🔥 HEALTHCARE HEAT MAP",
            status = "danger",
            solidHeader = TRUE,
            width = 12,
            height = "650px",
            plotlyOutput("heatmap_plot", height = "600px") %>%
              tagAppendAttributes(class = "golden-glow")
          )
        ),
        
        fluidRow(
          box(
            title = "⚙️ HEAT MAP CONTROLS",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            fluidRow(
              column(4,
                selectInput("heatmap_metric", "Select Metric:",
                           choices = c("Patient Count", "Total Revenue", 
                                      "Average Stay", "Average Age"),
                           selected = "Patient Count")
              ),
              column(4,
                selectInput("heatmap_x", "X-Axis:",
                           choices = c("Hospital", "Medical Condition", 
                                      "Insurance Provider", "Admission Type"),
                           selected = "Hospital")
              ),
              column(4,
                selectInput("heatmap_y", "Y-Axis:",
                           choices = c("Medical Condition", "Age Group", 
                                      "Test Results", "Medication"),
                           selected = "Medical Condition")
              )
            )
          )
        )
      ),
      
      # CANDLESTICK TAB
      tabItem(
        tabName = "candlestick",
        fluidRow(
          box(
            title = "📊 HEALTHCARE CANDLESTICK CHART",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            height = "650px",
            plotlyOutput("candlestick_chart", height = "600px") %>%
              tagAppendAttributes(class = "golden-glow")
          )
        )
      ),
      
      # REVENUE TAB
      tabItem(
        tabName = "revenue",
        fluidRow(
          box(
            title = "💰 REVENUE TREND",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            height = "500px",
            plotlyOutput("revenue_chart", height = "450px") %>%
              tagAppendAttributes(class = "golden-glow")
          )
        ),
        
        fluidRow(
          box(
            title = "📊 REVENUE COMPOSITION",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            height = "450px",
            plotlyOutput("revenue_composition", height = "400px")
          ),
          
          box(
            title = "🏆 TOP REVENUE GENERATORS",
            status = "danger",
            solidHeader = TRUE,
            width = 6,
            height = "450px",
            DTOutput("top_revenue_table")
          )
        )
      ),
      
      # RAW DATA TAB
      tabItem(
        tabName = "data",
        box(
          title = "📋 RAW HEALTHCARE DATA",
          status = "primary",
          solidHeader = TRUE,
          width = 12,
          height = "700px",
          DTOutput("raw_data_table") %>%
            tagAppendAttributes(style = "height: 650px; overflow-y: auto;")
        )
      )
    )
  )
)

# SERVER LOGIC
server <- function(input, output, session) {
  
  # Reactive data filtering
  filtered_data <- reactive({
    data <- df_clean
    
    # Apply date filter
    if(!is.null(input$date_range)) {
      data <- data %>%
        filter(date_of_admission >= input$date_range[1] &
               date_of_admission <= input$date_range[2])
    }
    
    # Apply hospital filter
    if(!"ALL" %in% input$hospital_filter) {
      data <- data %>% filter(hospital %in% input$hospital_filter)
    }
    
    # Apply condition filter
    if(!"ALL" %in% input$condition_filter) {
      data <- data %>% filter(medical_condition %in% input$condition_filter)
    }
    
    # Apply age filter
    data <- data %>%
      filter(age >= input$age_range[1] & age <= input$age_range[2])
    
    return(data)
  })
  
  # Reactive time series data
  filtered_ts_data <- reactive({
    create_healthcare_time_series(filtered_data())
  })
  
  # Value boxes
  output$total_patients <- renderValueBox({
    data <- filtered_data()
    valueBox(
      value = format(nrow(data), big.mark = ","),
      subtitle = "TOTAL PATIENTS",
      icon = icon("users"),
      color = "yellow",
      width = 3
    )
  })
  
  output$total_revenue <- renderValueBox({
    data <- filtered_data()
    total <- sum(data$billing_amount, na.rm = TRUE)
    valueBox(
      value = paste0("$", format(round(total/1000, 1), big.mark = ","), "K"),
      subtitle = "TOTAL REVENUE",
      icon = icon("dollar-sign"),
      color = "green",
      width = 3
    )
  })
  
  output$avg_stay <- renderValueBox({
    data <- filtered_data()
    avg <- mean(data$length_of_stay, na.rm = TRUE)
    valueBox(
      value = paste(round(avg, 1), "days"),
      subtitle = "AVG LENGTH OF STAY",
      icon = icon("clock"),
      color = "blue",
      width = 3
    )
  })
  
  output$avg_billing <- renderValueBox({
    data <- filtered_data()
    avg <- mean(data$billing_amount, na.rm = TRUE)
    valueBox(
      value = paste0("$", format(round(avg, 1), big.mark = ",")),
      subtitle = "AVG BILLING",
      icon = icon("money-bill-wave"),
      color = "purple",
      width = 3
    )
  })
  
  # 1. TRADING CHART - Stock Market Style Visualization
  output$trading_chart <- renderPlotly({
    ts_data <- filtered_ts_data()
    
    if(nrow(ts_data) > 0) {
      # Calculate dynamic line properties based on volume
      max_vol <- max(ts_data$volume, na.rm = TRUE)
      min_vol <- min(ts_data$volume, na.rm = TRUE)
      
      # Handle case where all volumes are the same
      if(max_vol == min_vol) {
        ts_data$line_width <- 3
        ts_data$line_opacity <- 0.7
      } else {
        ts_data$line_width <- 1 + (ts_data$volume - min_vol) / (max_vol - min_vol) * 4
        ts_data$line_opacity <- 0.3 + (ts_data$volume - min_vol) / (max_vol - min_vol) * 0.7
      }
      
      # Create the main trading chart
      p <- plot_ly(ts_data, x = ~date) %>%
        # Add volume background (patient count)
        add_bars(
          y = ~volume,
          name = "Patient Volume",
          marker = list(
            color = 'rgba(255, 215, 0, 0.3)',
            line = list(color = 'rgba(255, 215, 0, 0.8)', width = 1)
          ),
          opacity = 0.4,
          yaxis = "y2"
        ) %>%
        # Add billing trend line with variable width and opacity
        add_trace(
          y = ~close,
          type = 'scatter',
          mode = 'lines',
          name = "Billing Trend",
          line = list(
            color = '#FFD700',
            width = ~line_width,
            shape = 'spline'
          ),
          fillcolor = 'rgba(255, 215, 0, 0.1)',
          fill = 'tozeroy',
          hoverinfo = 'text',
          text = ~paste(
            "Date: ", date, "<br>",
            "Billing: $", format(round(close, 2), big.mark = ","), "<br>",
            "Patients: ", volume, "<br>",
            "Line Width: ", round(line_width, 1)
          )
        )
      
      # Add moving averages if available
      if(!all(is.na(ts_data$sma_7))) {
        p <- p %>%
          add_trace(
            y = ~sma_7,
            type = 'scatter',
            mode = 'lines',
            name = "7-Day MA",
            line = list(color = '#00FF00', width = 1, dash = 'dot')
          )
      }
      
      if(!all(is.na(ts_data$sma_30))) {
        p <- p %>%
          add_trace(
            y = ~sma_30,
            type = 'scatter',
            mode = 'lines',
            name = "30-Day MA",
            line = list(color = '#FF4500', width = 1, dash = 'dash')
          )
      }
      
      p <- p %>%
        layout(
          title = list(
            text = "HEALTHCARE TRADING CHART",
            font = list(color = '#FFD700', size = 24, family = 'Arial')
          ),
          xaxis = list(
            title = "Date",
            gridcolor = '#333333',
            tickfont = list(color = '#FFFFFF'),
            titlefont = list(color = '#FFD700', size = 14),
            showline = TRUE,
            linecolor = '#FFD700',
            linewidth = 1
          ),
          yaxis = list(
            title = "Billing Amount ($)",
            gridcolor = '#333333',
            tickfont = list(color = '#FFFFFF'),
            titlefont = list(color = '#FFD700', size = 14),
            tickformat = '$,.0f',
            showline = TRUE,
            linecolor = '#FFD700',
            linewidth = 1
          ),
          yaxis2 = list(
            title = "Patient Volume",
            overlaying = "y",
            side = "right",
            gridcolor = 'transparent',
            tickfont = list(color = '#FFFFFF'),
            titlefont = list(color = '#FFD700', size = 14),
            showline = FALSE
          ),
          plot_bgcolor = '#000000',
          paper_bgcolor = '#000000',
          font = list(color = '#FFFFFF', family = 'Arial'),
          hovermode = 'x unified',
          hoverlabel = list(
            bgcolor = '#111111',
            bordercolor = '#FFD700',
            font = list(color = '#FFFFFF', family = 'Arial')
          ),
          legend = list(
            font = list(color = '#FFFFFF', family = 'Arial'),
            bgcolor = 'rgba(0,0,0,0.7)',
            bordercolor = '#FFD700',
            borderwidth = 1,
            x = 0.01,
            y = 0.99
          ),
          margin = list(t = 50, b = 50, l = 80, r = 80)
        )
      
      return(p)
    }
  })
  
  # 2. HEAT MAP Visualization
  output$heatmap_plot <- renderPlotly({
    data <- filtered_data()
    
    if(nrow(data) > 0) {
      # Prepare data based on selected dimensions
      x_var <- switch(input$heatmap_x,
                     "Hospital" = data$hospital,
                     "Medical Condition" = data$medical_condition,
                     "Insurance Provider" = data$insurance_provider,
                     "Admission Type" = data$admission_type)
      
      y_var <- switch(input$heatmap_y,
                     "Medical Condition" = data$medical_condition,
                     "Age Group" = data$age_group,
                     "Test Results" = data$test_results,
                     "Medication" = data$medication)
      
      # Calculate metric
      metric_name <- input$heatmap_metric
      
      heatmap_data <- data.frame(
        x = x_var,
        y = y_var
      )
      
      # Calculate the selected metric
      if(metric_name == "Patient Count") {
        heatmap_data <- heatmap_data %>%
          group_by(x, y) %>%
          summarise(value = n(), .groups = 'drop')
      } else if(metric_name == "Total Revenue") {
        heatmap_data <- heatmap_data %>%
          mutate(revenue = data$billing_amount) %>%
          group_by(x, y) %>%
          summarise(value = sum(revenue, na.rm = TRUE), .groups = 'drop')
      } else if(metric_name == "Average Stay") {
        heatmap_data <- heatmap_data %>%
          mutate(stay = data$length_of_stay) %>%
          group_by(x, y) %>%
          summarise(value = mean(stay, na.rm = TRUE), .groups = 'drop')
      } else if(metric_name == "Average Age") {
        heatmap_data <- heatmap_data %>%
          mutate(age_val = data$age) %>%
          group_by(x, y) %>%
          summarise(value = mean(age_val, na.rm = TRUE), .groups = 'drop')
      }
      
      # Create heatmap with golden color scale
      p <- plot_ly(
        data = heatmap_data,
        x = ~x,
        y = ~y,
        z = ~value,
        type = "heatmap",
        colorscale = list(
          c(0, "rgba(255,215,0,0.1)"),
          c(0.3, "rgba(255,180,0,0.4)"),
          c(0.6, "rgba(255,140,0,0.7)"),
          c(1, "rgba(255,100,0,0.9)")
        ),
        colorbar = list(
          title = metric_name,
          titlefont = list(color = '#FFFFFF'),
          tickfont = list(color = '#FFFFFF')
        ),
        hovertemplate = paste(
          "<b>%{x}</b> × <b>%{y}</b><br>",
          metric_name, ": %{z:.2f}<br>",
          "<extra></extra>"
        )
      ) %>%
        layout(
          title = list(
            text = paste("HEAT MAP:", metric_name),
            font = list(color = '#FFD700', size = 22, family = 'Arial')
          ),
          xaxis = list(
            title = input$heatmap_x,
            tickangle = 45,
            gridcolor = '#333333',
            tickfont = list(color = '#FFFFFF', size = 10),
            titlefont = list(color = '#FFD700', size = 14)
          ),
          yaxis = list(
            title = input$heatmap_y,
            gridcolor = '#333333',
            tickfont = list(color = '#FFFFFF', size = 10),
            titlefont = list(color = '#FFD700', size = 14)
          ),
          plot_bgcolor = '#000000',
          paper_bgcolor = '#000000',
          margin = list(l = 100, r = 50, b = 100, t = 70)
        )
      
      return(p)
    }
  })
  
  # 3. CANDLESTICK CHART
  output$candlestick_chart <- renderPlotly({
    ts_data <- filtered_ts_data()
    
    if(nrow(ts_data) > 0) {
      # Create candlestick chart
      p <- plot_ly(ts_data, x = ~date, type = "candlestick",
                   open = ~open, high = ~high, low = ~low, close = ~close,
                   increasing = list(line = list(color = '#00FF00', width = 2),
                                     fillcolor = 'rgba(0,255,0,0.3)'),
                   decreasing = list(line = list(color = '#FF4500', width = 2),
                                     fillcolor = 'rgba(255,69,0,0.3)'),
                   name = "Billing OHLC",
                   hoverinfo = 'text',
                   text = ~paste(
                     "Date: ", date, "<br>",
                     "Open: $", format(round(open, 2), big.mark = ","), "<br>",
                     "High: $", format(round(high, 2), big.mark = ","), "<br>",
                     "Low: $", format(round(low, 2), big.mark = ","), "<br>",
                     "Close: $", format(round(close, 2), big.mark = ","), "<br>",
                     "Volume: ", volume, " patients"
                   )) %>%
        add_bars(x = ~date, y = ~volume, name = "Patient Volume",
                 marker = list(color = 'rgba(255,215,0,0.5)',
                               line = list(color = 'rgba(255,215,0,0.8)', width = 1)),
                 yaxis = "y2",
                 hoverinfo = 'y') %>%
        layout(
          title = list(
            text = "HEALTHCARE CANDLESTICK CHART",
            font = list(color = '#FFD700', size = 24, family = 'Arial')
          ),
          xaxis = list(
            title = "Date",
            rangeslider = list(visible = FALSE),
            gridcolor = '#333333',
            tickfont = list(color = '#FFFFFF'),
            titlefont = list(color = '#FFD700', size = 14)
          ),
          yaxis = list(
            title = "Billing Amount ($)",
            gridcolor = '#333333',
            tickfont = list(color = '#FFFFFF'),
            titlefont = list(color = '#FFD700', size = 14),
            tickformat = '$,.0f'
          ),
          yaxis2 = list(
            title = "Patient Volume",
            side = "right",
            overlaying = "y",
            gridcolor = 'transparent',
            tickfont = list(color = '#FFFFFF'),
            titlefont = list(color = '#FFD700', size = 14)
          ),
          plot_bgcolor = '#000000',
          paper_bgcolor = '#000000',
          font = list(color = '#FFFFFF', family = 'Arial'),
          showlegend = TRUE,
          legend = list(
            x = 0.01,
            y = 0.99,
            bgcolor = 'rgba(0,0,0,0.7)',
            bordercolor = '#FFD700',
            borderwidth = 1,
            font = list(color = '#FFFFFF')
          ),
          margin = list(t = 50, b = 50, l = 80, r = 80)
        )
      
      return(p)
    }
  })
  
  # 4. REVENUE CHART
  output$revenue_chart <- renderPlotly({
    ts_data <- filtered_ts_data()
    
    if(nrow(ts_data) > 0) {
      # Calculate line properties based on revenue
      max_rev <- max(ts_data$total_billing, na.rm = TRUE)
      min_rev <- min(ts_data$total_billing, na.rm = TRUE)
      
      if(max_rev == min_rev) {
        ts_data$line_width <- 3
      } else {
        ts_data$line_width <- 1 + (ts_data$total_billing - min_rev) / (max_rev - min_rev) * 5
      }
      
      p <- plot_ly(ts_data, x = ~date) %>%
        add_trace(
          y = ~total_billing,
          type = 'scatter',
          mode = 'lines',
          name = "Daily Revenue",
          line = list(color = '#FFD700', width = ~line_width, shape = 'spline'),
          fill = 'tozeroy',
          fillcolor = 'rgba(255,215,0,0.1)',
          hoverinfo = 'text',
          text = ~paste(
            "Date: ", date, "<br>",
            "Revenue: $", format(round(total_billing, 2), big.mark = ","), "<br>",
            "Line Width: ", round(line_width, 1)
          )
        ) %>%
        layout(
          title = list(
            text = "DAILY REVENUE TREND",
            font = list(color = '#FFD700', size = 22, family = 'Arial')
          ),
          xaxis = list(
            title = "Date",
            gridcolor = '#333333',
            tickfont = list(color = '#FFFFFF'),
            titlefont = list(color = '#FFD700', size = 14)
          ),
          yaxis = list(
            title = "Revenue ($)",
            gridcolor = '#333333',
            tickfont = list(color = '#FFFFFF'),
            titlefont = list(color = '#FFD700', size = 14),
            tickformat = '$,.0f'
          ),
          plot_bgcolor = '#000000',
          paper_bgcolor = '#000000',
          font = list(color = '#FFFFFF', family = 'Arial'),
          hovermode = 'x unified'
        )
      
      return(p)
    }
  })
  
  # 5. REVENUE COMPOSITION
  output$revenue_composition <- renderPlotly({
    data <- filtered_data()
    
    if(nrow(data) > 0) {
      revenue_by_condition <- data %>%
        group_by(medical_condition) %>%
        summarise(
          total_revenue = sum(billing_amount, na.rm = TRUE),
          .groups = 'drop'
        ) %>%
        arrange(desc(total_revenue)) %>%
        head(10)
      
      # Create color scale from gold to red
      colors <- colorRampPalette(c("#FFD700", "#FF8C00", "#FF4500"))(nrow(revenue_by_condition))
      
      p <- plot_ly(
        revenue_by_condition,
        labels = ~medical_condition,
        values = ~total_revenue,
        type = 'pie',
        textinfo = 'label+percent',
        insidetextorientation = 'radial',
        marker = list(
          colors = colors,
          line = list(color = '#000000', width = 1)
        ),
        hovertemplate = "<b>%{label}</b><br>Revenue: $%{value:,.0f}<br>%{percent}<extra></extra>"
      ) %>%
        layout(
          title = list(
            text = "REVENUE BY MEDICAL CONDITION",
            font = list(color = '#FFD700', size = 18, family = 'Arial')
          ),
          paper_bgcolor = '#000000',
          font = list(color = '#FFFFFF', family = 'Arial'),
          showlegend = TRUE,
          legend = list(
            font = list(color = '#FFFFFF'),
            bgcolor = 'rgba(0,0,0,0.5)'
          )
        )
      
      return(p)
    }
  })
  
  # 6. TOP REVENUE GENERATORS Table
  output$top_revenue_table <- renderDT({
    data <- filtered_data() %>%
      group_by(hospital, medical_condition) %>%
      summarise(
        `Total Revenue` = sum(billing_amount, na.rm = TRUE),
        `Avg Revenue per Case` = mean(billing_amount, na.rm = TRUE),
        `Cases` = n(),
        .groups = 'drop'
      ) %>%
      arrange(desc(`Total Revenue`)) %>%
      head(15) %>%
      mutate(
        `Total Revenue` = paste0("$", format(round(`Total Revenue`, 2), big.mark = ",")),
        `Avg Revenue per Case` = paste0("$", format(round(`Avg Revenue per Case`, 2), big.mark = ","))
      )
    
    datatable(
      data,
      options = list(
        pageLength = 10,
        dom = 't',
        scrollX = TRUE,
        initComplete = JS(
          "function(settings, json) {",
          "$(this.api().table().header()).css({'background-color': '#1a1a1a', 'color': '#FFD700'});",
          "}"
        )
      ),
      class = "display compact stripe",
      rownames = FALSE
    ) %>%
      formatStyle(
        columns = 1:ncol(data),
        backgroundColor = "#111111",
        color = "#FFFFFF"
      )
  })
  
  # 7. RAW DATA TABLE
  output$raw_data_table <- renderDT({
    data <- filtered_data() %>%
      select(name, age, gender, medical_condition, hospital, 
             billing_amount, length_of_stay, admission_type, test_results) %>%
      mutate(
        billing_amount = paste0("$", format(round(billing_amount, 2), big.mark = ",")),
        length_of_stay = paste(length_of_stay, "days")
      )
    
    datatable(
      data,
      extensions = c('Buttons'),
      options = list(
        pageLength = 25,
        scrollX = TRUE,
        dom = 'Bfrtip',
        buttons = c('copy', 'csv', 'excel'),
        scrollY = 500,
        initComplete = JS(
          "function(settings, json) {",
          "$(this.api().table().header()).css({'background-color': '#1a1a1a', 'color': '#FFD700'});",
          "}"
        )
      ),
      class = "display compact stripe hover",
      rownames = FALSE
    ) %>%
      formatStyle(
        columns = 1:ncol(data),
        backgroundColor = "#111111",
        color = "#FFFFFF"
      )
  })
  
  # Reset filters
  observeEvent(input$reset_filters, {
    updateDateRangeInput(session, "date_range",
                         start = min(df_clean$date_of_admission, na.rm = TRUE),
                         end = max(df_clean$date_of_admission, na.rm = TRUE))
    updateSelectInput(session, "hospital_filter", selected = "ALL")
    updateSelectInput(session, "condition_filter", selected = "ALL")
    updateSliderInput(session, "age_range",
                      value = c(min(df_clean$age, na.rm = TRUE), 
                               max(df_clean$age, na.rm = TRUE)))
  })
}

# Run the application
shinyApp(ui = ui, server = server)