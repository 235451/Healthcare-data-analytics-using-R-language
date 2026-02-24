# COMPLETE HEALTHCARE ANALYTICS DASHBOARD - FINAL FIXED VERSION
# =============================================================

# 1. LOAD ALL LIBRARIES
library(tidyverse)
library(plotly)
library(shiny)
library(DT)
library(ggthemes)
library(patchwork)
library(ggpubr)
library(viridis)
library(lubridate)
library(scales)
library(shinydashboard)
library(shinyWidgets)

# 2. IMPORT AND CLEAN YOUR SPECIFIC DATASET
# ==========================================

cat("Loading healthcare dataset...\n")

# Read the CSV file
healthcare_data <- read.csv("healthcare_dataset.csv", stringsAsFactors = FALSE)

cat("Dataset loaded successfully!\n")
cat("Rows:", nrow(healthcare_data), "\n")
cat("Columns:", ncol(healthcare_data), "\n")
cat("Column names:", paste(colnames(healthcare_data), collapse = ", "), "\n\n")

# Standardize column names (remove dots, make lowercase)
clean_names <- function(df) {
  names(df) <- tolower(gsub("\\.", "_", names(df)))
  return(df)
}

healthcare_data <- clean_names(healthcare_data)

cat("Cleaned column names:\n")
print(colnames(healthcare_data))
cat("\n")

# Convert date columns with proper format detection
convert_dates <- function(df) {
  # Convert Date.of.Admission
  if ("date_of_admission" %in% colnames(df)) {
    df$date_of_admission <- as.Date(df$date_of_admission)
    cat("Converted date_of_admission to Date format\n")
  }
  
  # Convert Discharge.Date
  if ("discharge_date" %in% colnames(df)) {
    df$discharge_date <- as.Date(df$discharge_date)
    cat("Converted discharge_date to Date format\n")
  }
  
  return(df)
}

healthcare_data <- convert_dates(healthcare_data)

# Data cleaning and transformation
healthcare_data <- healthcare_data %>%
  mutate(
    # Clean text columns
    name = str_to_title(name),
    gender = str_to_title(gender),
    blood_type = str_to_upper(blood_type),
    medical_condition = str_to_title(medical_condition),
    doctor = str_to_title(doctor),
    hospital = str_to_title(hospital),
    insurance_provider = str_to_title(insurance_provider),
    admission_type = str_to_title(admission_type),
    medication = str_to_title(medication),
    test_results = str_to_title(test_results),
    
    # Ensure numeric columns are correct
    age = as.numeric(age),
    billing_amount = as.numeric(billing_amount),
    room_number = as.numeric(room_number),
    
    # Calculate length of stay
    length_of_stay = as.numeric(discharge_date - date_of_admission),
    
    # Create age groups
    age_group = case_when(
      age < 18 ~ "0-17",
      age >= 18 & age < 30 ~ "18-29",
      age >= 30 & age < 45 ~ "30-44",
      age >= 45 & age < 60 ~ "45-59",
      age >= 60 ~ "60+"
    ),
    
    # Create time-based features
    admission_month = month(date_of_admission, label = TRUE, abbr = FALSE),
    admission_year = year(date_of_admission),
    admission_year_month = format(date_of_admission, "%Y-%m"),
    admission_quarter = quarter(date_of_admission),
    
    # Clean billing amounts
    billing_amount = ifelse(is.na(billing_amount) | billing_amount < 0, 
                           median(billing_amount, na.rm = TRUE), 
                           billing_amount)
  ) %>%
  # Remove any invalid rows
  filter(
    !is.na(name),
    !is.na(age),
    !is.na(gender),
    !is.na(date_of_admission),
    !is.na(billing_amount),
    length_of_stay >= 0
  )

cat("Data cleaning complete!\n")
cat("Final dataset rows:", nrow(healthcare_data), "\n")
cat("Date range:", as.character(min(healthcare_data$date_of_admission)), 
    "to", as.character(max(healthcare_data$date_of_admission)), "\n")
cat("Age range:", min(healthcare_data$age), "to", max(healthcare_data$age), "\n\n")

# Store original data
original_data <- healthcare_data

# 3. SHINY DASHBOARD UI
# =====================

ui <- dashboardPage(
  skin = "blue",
  
  # Header
  dashboardHeader(
    title = "Healthcare Analytics Dashboard",
    titleWidth = 300
  ),
  
  # Sidebar
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      id = "tabs",
      menuItem("Dashboard Overview", tabName = "dashboard", icon = icon("dashboard")),
      menuItem("Patient Analytics", tabName = "patients", icon = icon("user-injured")),
      menuItem("Medical Analysis", tabName = "medical", icon = icon("heartbeat")),
      menuItem("Financial Insights", tabName = "financial", icon = icon("dollar-sign")),
      menuItem("Hospital Statistics", tabName = "hospital", icon = icon("hospital-alt")),
      menuItem("Raw Data", tabName = "rawdata", icon = icon("database"))
    ),
    
    hr(),
    
    # Filters
    h4("Data Filters", style = "padding-left: 15px; color: #2c3e50;"),
    
    pickerInput(
      inputId = "gender_filter",
      label = "Gender:",
      choices = c("All", unique(original_data$gender)),
      selected = "All",
      multiple = TRUE,
      options = list(`actions-box` = TRUE)
    ),
    
    sliderInput(
      inputId = "age_filter",
      label = "Age Range:",
      min = min(original_data$age, na.rm = TRUE),
      max = max(original_data$age, na.rm = TRUE),
      value = c(min(original_data$age, na.rm = TRUE), max(original_data$age, na.rm = TRUE))
    ),
    
    pickerInput(
      inputId = "condition_filter",
      label = "Medical Condition:",
      choices = c("All", unique(original_data$medical_condition)),
      selected = "All",
      multiple = TRUE,
      options = list(`actions-box` = TRUE)
    ),
    
    pickerInput(
      inputId = "hospital_filter",
      label = "Hospital:",
      choices = c("All", unique(original_data$hospital)),
      selected = "All",
      multiple = TRUE,
      options = list(`actions-box` = TRUE)
    ),
    
    dateRangeInput(
      inputId = "date_filter",
      label = "Admission Date Range:",
      start = min(original_data$date_of_admission, na.rm = TRUE),
      end = max(original_data$date_of_admission, na.rm = TRUE),
      min = min(original_data$date_of_admission, na.rm = TRUE),
      max = max(original_data$date_of_admission, na.rm = TRUE)
    ),
    
    hr(),
    
    # Reset button
    actionBttn(
      inputId = "reset_filters",
      label = "Reset All Filters",
      style = "bordered",
      color = "primary",
      icon = icon("refresh"),
      block = TRUE
    )
  ),
  
  # Body
  dashboardBody(
    # Custom CSS
    tags$head(
      tags$style(HTML("
        /* Overall theme */
        .content-wrapper, .right-side {
          background-color: #f8f9fa;
        }
        
        /* Box styling */
        .box {
          border-radius: 10px;
          box-shadow: 0 4px 6px rgba(0,0,0,0.1);
          border-top: 3px solid #3c8dbc;
        }
        
        /* Value boxes */
        .small-box {
          border-radius: 10px;
          color: white !important;
        }
        
        /* Titles */
        h3 {
          font-weight: 600;
          color: #2c3e50;
          margin-top: 0;
        }
        
        /* Sidebar */
        .skin-blue .sidebar {
          background-color: #2c3e50;
        }
      "))
    ),
    
    tabItems(
      # DASHBOARD TAB
      tabItem(
        tabName = "dashboard",
        fluidRow(
          # Value boxes
          valueBoxOutput("total_patients_box", width = 3),
          valueBoxOutput("avg_age_box", width = 3),
          valueBoxOutput("total_revenue_box", width = 3),
          valueBoxOutput("avg_stay_box", width = 3)
        ),
        
        fluidRow(
          # Main charts
          box(
            title = "Patient Admissions Trend",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("admissions_trend_plot", height = "400px")
          )
        ),
        
        fluidRow(
          box(
            title = "Medical Condition Distribution",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("condition_distribution_plot", height = "350px")
          ),
          
          box(
            title = "Gender Distribution",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("gender_distribution_plot", height = "350px")
          )
        )
      ),
      
      # PATIENT ANALYTICS TAB
      tabItem(
        tabName = "patients",
        fluidRow(
          box(
            title = "Age Distribution",
            status = "primary",
            solidHeader = TRUE,
            width = 8,
            plotlyOutput("age_distribution_plot", height = "400px")
          ),
          
          box(
            title = "Patient Statistics",
            status = "info",
            solidHeader = TRUE,
            width = 4,
            tableOutput("patient_stats_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Blood Type Analysis",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("blood_type_plot", height = "350px")
          ),
          
          box(
            title = "Length of Stay Analysis",
            status = "danger",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("stay_analysis_plot", height = "350px")
          )
        )
      ),
      
      # MEDICAL ANALYSIS TAB
      tabItem(
        tabName = "medical",
        fluidRow(
          box(
            title = "Top Medical Conditions by Hospital",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("condition_hospital_plot", height = "450px")
          )
        ),
        
        fluidRow(
          box(
            title = "Test Results Analysis",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("test_results_plot", height = "350px")
          ),
          
          box(
            title = "Top Doctors by Patient Count",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("top_doctors_plot", height = "350px")
          )
        )
      ),
      
      # FINANCIAL INSIGHTS TAB
      tabItem(
        tabName = "financial",
        fluidRow(
          box(
            title = "Billing Amount Distribution",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("billing_distribution_plot", height = "350px")
          ),
          
          box(
            title = "Insurance Provider Analysis",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("insurance_analysis_plot", height = "350px")
          )
        ),
        
        fluidRow(
          box(
            title = "Monthly Revenue Trend",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("revenue_trend_plot", height = "400px")
          )
        ),
        
        fluidRow(
          box(
            title = "Top 20 Highest Billing Cases",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            DTOutput("top_billing_table")
          )
        )
      ),
      
      # HOSPITAL STATISTICS TAB
      tabItem(
        tabName = "hospital",
        fluidRow(
          box(
            title = "Hospital Performance Metrics",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            DTOutput("hospital_metrics_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Hospital Patient Volume",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("hospital_volume_plot", height = "350px")
          ),
          
          box(
            title = "Average Billing by Hospital",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("hospital_billing_plot", height = "350px")
          )
        )
      ),
      
      # RAW DATA TAB
      tabItem(
        tabName = "rawdata",
        box(
          title = "Complete Healthcare Dataset",
          status = "primary",
          solidHeader = TRUE,
          width = 12,
          collapsible = TRUE,
          DTOutput("raw_data_table")
        )
      )
    )
  )
)

# 4. SHINY SERVER LOGIC
# =====================

server <- function(input, output, session) {
  
  # Reactive data filtering
  filtered_data <- reactive({
    data <- original_data
    
    # Apply filters
    if (!"All" %in% input$gender_filter) {
      data <- data %>% filter(gender %in% input$gender_filter)
    }
    
    if (!"All" %in% input$condition_filter) {
      data <- data %>% filter(medical_condition %in% input$condition_filter)
    }
    
    if (!"All" %in% input$hospital_filter) {
      data <- data %>% filter(hospital %in% input$hospital_filter)
    }
    
    data <- data %>%
      filter(
        age >= input$age_filter[1] & age <= input$age_filter[2],
        date_of_admission >= input$date_filter[1] & 
          date_of_admission <= input$date_filter[2]
      )
    
    return(data)
  })
  
  # Reset filters
  observeEvent(input$reset_filters, {
    updatePickerInput(session, "gender_filter", selected = "All")
    updatePickerInput(session, "condition_filter", selected = "All")
    updatePickerInput(session, "hospital_filter", selected = "All")
    updateSliderInput(session, "age_filter",
                      value = c(min(original_data$age, na.rm = TRUE), 
                               max(original_data$age, na.rm = TRUE)))
    updateDateRangeInput(session, "date_filter",
                         start = min(original_data$date_of_admission, na.rm = TRUE),
                         end = max(original_data$date_of_admission, na.rm = TRUE))
  })
  
  # VALUE BOXES
  output$total_patients_box <- renderValueBox({
    data <- filtered_data()
    valueBox(
      value = format(nrow(data), big.mark = ","),
      subtitle = "Total Patients",
      icon = icon("users"),
      color = "blue"
    )
  })
  
  output$avg_age_box <- renderValueBox({
    data <- filtered_data()
    avg_age <- round(mean(data$age, na.rm = TRUE), 1)
    valueBox(
      value = avg_age,
      subtitle = "Average Age",
      icon = icon("calendar-alt"),
      color = "green"
    )
  })
  
  output$total_revenue_box <- renderValueBox({
    data <- filtered_data()
    total_rev <- sum(data$billing_amount, na.rm = TRUE)
    valueBox(
      value = paste0("$", format(round(total_rev/1000, 1), big.mark = ","), "K"),
      subtitle = "Total Revenue",
      icon = icon("dollar-sign"),
      color = "yellow"
    )
  })
  
  output$avg_stay_box <- renderValueBox({
    data <- filtered_data()
    avg_stay <- round(mean(data$length_of_stay, na.rm = TRUE), 1)
    valueBox(
      value = paste(avg_stay, "days"),
      subtitle = "Average Stay",
      icon = icon("bed"),
      color = "red"
    )
  })
  
  # PLOT 1: Admissions Trend
  output$admissions_trend_plot <- renderPlotly({
    data <- filtered_data() %>%
      mutate(month = floor_date(date_of_admission, "month")) %>%
      group_by(month) %>%
      summarise(admissions = n(), .groups = "drop")
    
    plot_ly(data, x = ~month, y = ~admissions,
            type = 'scatter', mode = 'lines+markers',
            line = list(color = '#3498db', width = 3),
            marker = list(color = '#2980b9', size = 8)) %>%
      layout(
        title = list(text = "Monthly Patient Admissions", font = list(size = 16)),
        xaxis = list(title = "Month", gridcolor = '#e0e0e0'),
        yaxis = list(title = "Number of Admissions", gridcolor = '#e0e0e0'),
        plot_bgcolor = '#f8f9fa',
        paper_bgcolor = '#f8f9fa'
      )
  })
  
  # PLOT 2: Condition Distribution
  output$condition_distribution_plot <- renderPlotly({
    data <- filtered_data() %>%
      count(medical_condition) %>%
      arrange(desc(n))
    
    plot_ly(data, x = ~reorder(medical_condition, n), y = ~n,
            type = 'bar',
            marker = list(color = viridis_pal()(nrow(data)))) %>%
      layout(
        title = list(text = "Medical Conditions Distribution", font = list(size = 14)),
        xaxis = list(title = "", tickangle = 45),
        yaxis = list(title = "Number of Patients"),
        margin = list(b = 100)
      )
  })
  
  # PLOT 3: Gender Distribution
  output$gender_distribution_plot <- renderPlotly({
    data <- filtered_data() %>%
      count(gender)
    
    plot_ly(data, labels = ~gender, values = ~n,
            type = 'pie',
            marker = list(colors = c('#3498db', '#e74c3c')),
            textinfo = 'label+percent',
            hoverinfo = 'label+value+percent') %>%
      layout(
        title = list(text = "Gender Distribution", font = list(size = 14)),
        showlegend = TRUE
      )
  })
  
  # PLOT 4: Age Distribution
  output$age_distribution_plot <- renderPlotly({
    data <- filtered_data()
    
    plot_ly(data, x = ~age,
            type = 'histogram',
            nbinsx = 30,
            marker = list(color = '#3498db', line = list(color = '#2980b9', width = 1))) %>%
      layout(
        title = list(text = "Patient Age Distribution", font = list(size = 14)),
        xaxis = list(title = "Age"),
        yaxis = list(title = "Count"),
        bargap = 0.1
      )
  })
  
  # PLOT 5: Blood Type Analysis
  output$blood_type_plot <- renderPlotly({
    data <- filtered_data() %>%
      count(blood_type) %>%
      arrange(desc(n))
    
    plot_ly(data, labels = ~blood_type, values = ~n,
            type = 'pie',
            marker = list(colors = viridis_pal()(nrow(data))),
            textinfo = 'label+percent',
            hoverinfo = 'label+value+percent') %>%
      layout(
        title = list(text = "Blood Type Distribution", font = list(size = 14)),
        showlegend = TRUE
      )
  })
  
  # PLOT 6: Stay Analysis
  output$stay_analysis_plot <- renderPlotly({
    data <- filtered_data()
    
    plot_ly(data, y = ~length_of_stay,
            type = 'box',
            boxpoints = 'outliers',
            marker = list(color = '#e74c3c'),
            line = list(color = '#c0392b')) %>%
      layout(
        title = list(text = "Length of Stay Distribution", font = list(size = 14)),
        yaxis = list(title = "Days")
      )
  })
  
  # PLOT 7: Condition by Hospital
  output$condition_hospital_plot <- renderPlotly({
    data <- filtered_data() %>%
      group_by(hospital, medical_condition) %>%
      summarise(patients = n(), .groups = "drop") %>%
      group_by(hospital) %>%
      arrange(desc(patients)) %>%
      slice_max(patients, n = 5)
    
    plot_ly(data, x = ~patients, y = ~reorder(hospital, patients),
            color = ~medical_condition,
            type = 'bar', orientation = 'h',
            colors = viridis_pal()(length(unique(data$medical_condition)))) %>%
      layout(
        title = list(text = "Top Medical Conditions by Hospital", font = list(size = 14)),
        xaxis = list(title = "Number of Patients"),
        yaxis = list(title = "Hospital"),
        barmode = 'stack',
        margin = list(l = 150),
        legend = list(title = list(text = "Medical Condition"))
      )
  })
  
  # PLOT 8: Test Results
  output$test_results_plot <- renderPlotly({
    data <- filtered_data() %>%
      count(test_results)
    
    plot_ly(data, labels = ~test_results, values = ~n,
            type = 'pie',
            marker = list(colors = c('#27ae60', '#e74c3c', '#f39c12')),
            textinfo = 'label+percent') %>%
      layout(
        title = list(text = "Test Results Distribution", font = list(size = 14)),
        showlegend = TRUE
      )
  })
  
  # PLOT 9: Top Doctors
  output$top_doctors_plot <- renderPlotly({
    data <- filtered_data() %>%
      count(doctor) %>%
      arrange(desc(n)) %>%
      head(10)
    
    plot_ly(data, x = ~n, y = ~reorder(doctor, n),
            type = 'bar', orientation = 'h',
            marker = list(color = viridis_pal()(nrow(data)))) %>%
      layout(
        title = list(text = "Top Doctors by Patient Count", font = list(size = 14)),
        xaxis = list(title = "Number of Patients"),
        yaxis = list(title = ""),
        margin = list(l = 150)
      )
  })
  
  # PLOT 10: Billing Distribution
  output$billing_distribution_plot <- renderPlotly({
    data <- filtered_data()
    
    plot_ly(data, y = ~billing_amount,
            type = 'box',
            name = 'Billing Amount',
            boxpoints = 'suspectedoutliers',
            marker = list(color = '#9b59b6'),
            line = list(color = '#8e44ad')) %>%
      layout(
        title = list(text = "Billing Amount Distribution", font = list(size = 14)),
        yaxis = list(title = "Amount ($)", tickformat = "$,.0f")
      )
  })
  
  # PLOT 11: Insurance Analysis
  output$insurance_analysis_plot <- renderPlotly({
    data <- filtered_data() %>%
      group_by(insurance_provider) %>%
      summarise(
        patients = n(),
        avg_billing = mean(billing_amount, na.rm = TRUE),
        .groups = "drop"
      )
    
    plot_ly(data, x = ~reorder(insurance_provider, patients), 
            y = ~patients,
            type = 'bar',
            name = 'Patient Count',
            marker = list(color = '#3498db')) %>%
      layout(
        title = list(text = "Insurance Provider Analysis", font = list(size = 14)),
        xaxis = list(title = "", tickangle = 45),
        yaxis = list(title = "Patient Count"),
        margin = list(b = 100)
      )
  })
  
  # PLOT 12: Revenue Trend
  output$revenue_trend_plot <- renderPlotly({
    data <- filtered_data() %>%
      mutate(month = floor_date(date_of_admission, "month")) %>%
      group_by(month) %>%
      summarise(revenue = sum(billing_amount, na.rm = TRUE), .groups = "drop")
    
    plot_ly(data, x = ~month, y = ~revenue,
            type = 'scatter', mode = 'lines+markers',
            fill = 'tozeroy',
            fillcolor = 'rgba(46, 204, 113, 0.2)',
            line = list(color = '#27ae60', width = 3),
            marker = list(color = '#2ecc71', size = 8)) %>%
      layout(
        title = list(text = "Monthly Revenue Trend", font = list(size = 14)),
        xaxis = list(title = "Month"),
        yaxis = list(title = "Revenue ($)", tickformat = "$,.0f")
      )
  })
  
  # PLOT 13: Hospital Volume
  output$hospital_volume_plot <- renderPlotly({
    data <- filtered_data() %>%
      count(hospital) %>%
      arrange(desc(n))
    
    plot_ly(data, x = ~n, y = ~reorder(hospital, n),
            type = 'bar', orientation = 'h',
            marker = list(color = viridis_pal()(nrow(data)))) %>%
      layout(
        title = list(text = "Hospital Patient Volume", font = list(size = 14)),
        xaxis = list(title = "Number of Patients"),
        yaxis = list(title = ""),
        margin = list(l = 200)
      )
  })
  
  # PLOT 14: Hospital Billing
  output$hospital_billing_plot <- renderPlotly({
    data <- filtered_data() %>%
      group_by(hospital) %>%
      summarise(avg_billing = mean(billing_amount, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(avg_billing))
    
    plot_ly(data, x = ~avg_billing, y = ~reorder(hospital, avg_billing),
            type = 'bar', orientation = 'h',
            marker = list(color = viridis_pal()(nrow(data)))) %>%
      layout(
        title = list(text = "Average Billing by Hospital", font = list(size = 14)),
        xaxis = list(title = "Average Billing ($)", tickformat = "$,.0f"),
        yaxis = list(title = ""),
        margin = list(l = 200)
      )
  })
  
  # TABLE 1: Patient Statistics
  output$patient_stats_table <- renderTable({
    data <- filtered_data()
    
    stats <- data.frame(
      Metric = c("Total Patients", "Average Age", "Male Patients", 
                 "Female Patients", "Min Age", "Max Age",
                 "Avg Length of Stay", "Avg Billing", "Total Revenue"),
      Value = c(
        format(nrow(data), big.mark = ","),
        round(mean(data$age, na.rm = TRUE), 1),
        format(sum(data$gender == "Male", na.rm = TRUE), big.mark = ","),
        format(sum(data$gender == "Female", na.rm = TRUE), big.mark = ","),
        min(data$age, na.rm = TRUE),
        max(data$age, na.rm = TRUE),
        paste(round(mean(data$length_of_stay, na.rm = TRUE), 1), "days"),
        paste0("$", format(round(mean(data$billing_amount, na.rm = TRUE), 2), big.mark = ",")),
        paste0("$", format(round(sum(data$billing_amount, na.rm = TRUE), 2), big.mark = ","))
      )
    )
    
    return(stats)
  }, striped = TRUE, hover = TRUE, bordered = TRUE, align = 'lr', width = "100%")
  
  # TABLE 2: Top Billing Cases
  output$top_billing_table <- renderDT({
    data <- filtered_data() %>%
      select(name, age, gender, medical_condition, billing_amount, 
             hospital, doctor, length_of_stay) %>%
      arrange(desc(billing_amount)) %>%
      head(20) %>%
      mutate(
        billing_amount = paste0("$", format(round(billing_amount, 2), big.mark = ",")),
        length_of_stay = paste(length_of_stay, "days")
      )
    
    datatable(data,
              options = list(
                pageLength = 10,
                scrollX = TRUE,
                dom = 'Bfrtip'
              ),
              colnames = c("Patient", "Age", "Gender", "Condition", 
                          "Billing", "Hospital", "Doctor", "Stay"),
              class = "display compact stripe hover") %>%
      formatStyle(columns = 1:8, fontSize = '12px')
  })
  
  # TABLE 3: Hospital Metrics
  output$hospital_metrics_table <- renderDT({
    data <- filtered_data() %>%
      group_by(hospital) %>%
      summarise(
        Patients = n(),
        `Avg Age` = round(mean(age, na.rm = TRUE), 1),
        `Avg Stay (Days)` = round(mean(length_of_stay, na.rm = TRUE), 1),
        `Avg Billing` = round(mean(billing_amount, na.rm = TRUE), 2),
        `Total Revenue` = round(sum(billing_amount, na.rm = TRUE), 2),
        .groups = "drop"
      ) %>%
      arrange(desc(Patients)) %>%
      mutate(
        `Avg Billing` = paste0("$", format(`Avg Billing`, big.mark = ",")),
        `Total Revenue` = paste0("$", format(`Total Revenue`, big.mark = ","))
      )
    
    datatable(data,
              options = list(
                pageLength = 15,
                scrollX = TRUE
              ),
              class = "display compact stripe hover")
  })
  
  # TABLE 4: Raw Data
  output$raw_data_table <- renderDT({
    datatable(filtered_data(),
              extensions = c('Buttons', 'Scroller'),
              options = list(
                pageLength = 20,
                scrollX = TRUE,
                dom = 'Bfrtip',
                buttons = c('copy', 'csv', 'excel', 'pdf'),
                scrollY = 500,
                scroller = TRUE
              ),
              filter = 'top',
              class = "display compact stripe hover") %>%
      formatCurrency(columns = "billing_amount", currency = "$", digits = 2) %>%
      formatStyle(columns = 1:ncol(filtered_data()), fontSize = '12px')
  })
}

# 5. RUN THE APPLICATION
# ======================

shinyApp(ui = ui, server = server)