# COLORFUL HEALTHCARE DASHBOARD - OPTIMIZED FOR SPEED
# Copy and paste ALL of this code

library(shiny)
library(shinydashboard)
library(plotly)
library(DT)
library(dplyr)

# Load data with performance optimizations
cat("Loading healthcare data...\n")

# Try to load data or create sample data if file doesn't exist
tryCatch({
  df <- read.csv("healthcare_dataset.csv")
  cat("✅ Data loaded from CSV file\n")
}, error = function(e) {
  cat("⚠️  CSV file not found. Creating sample data...\n")
  
  # Create sample healthcare data (reduced size for better performance)
  set.seed(123)
  n <- 10000  # Reduced from 55,500 for better performance
  
  df <- data.frame(
    Patient.ID = paste0("PID", 1000001:(1000001 + n - 1)),
    Name = paste("Patient", 1:n),
    Age = sample(13:89, n, replace = TRUE),
    Gender = sample(c("Male", "Female"), n, replace = TRUE),
    Blood.Type = sample(c("A+", "A-", "B+", "B-", "O+", "O-", "AB+", "AB-"), n, replace = TRUE),
    Medical.Condition = sample(c("Diabetes", "Hypertension", "Asthma", "Obesity", 
                                 "Arthritis", "Migraine", "Cancer", "Flu"), n, replace = TRUE),
    Date.of.Admission = sample(seq(as.Date('2020-01-01'), as.Date('2023-12-31'), by="day"), n, replace = TRUE),
    Doctor = sample(paste("Dr.", sample(c("Smith", "Johnson", "Williams", "Jones", 
                                          "Brown", "Davis", "Miller", "Wilson"), 
                                        n, replace = TRUE))),
    Hospital = sample(c("General Hospital", "City Medical", "Memorial Hospital", 
                        "Children's Hospital", "University Medical"), n, replace = TRUE),
    Insurance.Provider = sample(c("Medicare", "Aetna", "Blue Cross", "UnitedHealth", 
                                  "Cigna", "Kaiser"), n, replace = TRUE),
    Billing.Amount = round(runif(n, 500, 50000), 2),
    Room.Number = sample(100:599, n, replace = TRUE),
    Medication = sample(c("Aspirin", "Paracetamol", "Ibuprofen", "Penicillin", 
                         "Insulin", "Lipitor", "Ventolin"), n, replace = TRUE)
  )
  
  cat("✅ Sample data created with", n, "records\n")
})

# Simple cleaning and optimization
df$Date.of.Admission <- as.Date(df$Date.of.Admission)
df$Discharge.Date <- df$Date.of.Admission + sample(1:30, nrow(df), replace = TRUE)
df$Length.of.Stay <- as.numeric(df$Discharge.Date - df$Date.of.Admission)

# Create additional features
df$Admission.Month <- format(df$Date.of.Admission, "%Y-%m")
df$Age.Group <- cut(df$Age, 
                    breaks = c(0, 18, 30, 45, 60, 75, 100),
                    labels = c("0-17", "18-29", "30-44", "45-59", "60-74", "75+"))

# Pre-aggregate data for faster rendering
monthly_summary <- df %>%
  group_by(Admission.Month) %>%
  summarise(
    patients = n(),
    avg_billing = mean(Billing.Amount, na.rm = TRUE),
    total_revenue = sum(Billing.Amount, na.rm = TRUE),
    .groups = "drop"
  )

condition_summary <- df %>%
  count(Medical.Condition) %>%
  arrange(desc(n))

hospital_summary <- df %>%
  group_by(Hospital) %>%
  summarise(
    patients = n(),
    avg_billing = mean(Billing.Amount, na.rm = TRUE),
    .groups = "drop"
  )

cat(paste("✅ Data ready:", nrow(df), "patients\n"))

# Define color schemes
colors <- list(
  categorical = c("#FF6B6B", "#4ECDC4", "#45B7D1", "#96CEB4", "#FFEAA7", 
                  "#DDA0DD", "#98D8C8", "#F7DC6F", "#BB8FCE", "#85C1E9"),
  blues = c("#E3F2FD", "#BBDEFB", "#90CAF9", "#64B5F6", "#42A5F5",
            "#2196F3", "#1E88E5", "#1976D2", "#1565C0", "#0D47A1"),
  heat = c("#FFF5F0", "#FEE0D2", "#FCBBA1", "#FC9272", "#FB6A4A",
           "#EF3B2C", "#CB181D", "#A50F15", "#67000D")
)

# UI - Simplified but colorful
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(
    title = tags$span(icon("heartbeat"), " Healthcare Dashboard"),
    titleWidth = 300
  ),
  
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      menuItem("📊 Dashboard", tabName = "dashboard", icon = icon("dashboard"), selected = TRUE),
      menuItem("📈 Analytics", tabName = "analytics", icon = icon("chart-line")),
      menuItem("👥 Patients", tabName = "patients", icon = icon("user-md")),
      menuItem("💰 Financial", tabName = "financial", icon = icon("money-bill-wave")),
      menuItem("📋 Data", tabName = "data", icon = icon("database"))
    ),
    
    hr(),
    
    h4("Quick Filters", style = "padding-left: 15px; color: #2c3e50;"),
    
    radioButtons("gender", "Gender:", 
                 choices = c("All", "Male", "Female"),
                 selected = "All",
                 inline = TRUE),
    
    sliderInput("age", "Age Range:",
                min = min(df$Age), max = max(df$Age),
                value = c(min(df$Age), max(df$Age)),
                width = "100%"),
    
    selectInput("condition", "Medical Condition:",
                choices = c("All", unique(df$Medical.Condition)),
                selected = "All"),
    
    hr(),
    
    div(style = "text-align: center;",
        actionButton("apply", "Apply Filters", 
                     icon = icon("filter"),
                     style = "background: #FF6B6B; color: white; border: none; 
                              border-radius: 25px; padding: 10px 20px; font-weight: bold;
                              width: 90%; margin-bottom: 10px;"),
        
        actionButton("reset", "Reset", 
                     icon = icon("refresh"),
                     style = "background: #45B7D1; color: white; border: none; 
                              border-radius: 25px; padding: 10px 20px; font-weight: bold;
                              width: 90%;")
    )
  ),
  
  dashboardBody(
    # Custom CSS
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side {
          background: linear-gradient(135deg, #f5f7fa 0%, #c3cfe2 100%);
        }
        
        .box {
          border-radius: 15px;
          box-shadow: 0 5px 15px rgba(0,0,0,0.1);
          border: none;
          background: white;
        }
        
        .small-box {
          border-radius: 15px;
          color: white !important;
          box-shadow: 0 5px 15px rgba(0,0,0,0.1);
        }
        
        .bg-blue { background: linear-gradient(45deg, #2196F3, #21CBF3) !important; }
        .bg-green { background: linear-gradient(45deg, #4CAF50, #8BC34A) !important; }
        .bg-yellow { background: linear-gradient(45deg, #FF9800, #FFC107) !important; }
        .bg-red { background: linear-gradient(45deg, #F44336, #E91E63) !important; }
        
        .nav-tabs-custom > .nav-tabs > li.active {
          border-top-color: #2196F3;
        }
      "))
    ),
    
    tabItems(
      # DASHBOARD TAB
      tabItem(
        tabName = "dashboard",
        fluidRow(
          valueBoxOutput("total_patients", width = 3),
          valueBoxOutput("avg_age", width = 3),
          valueBoxOutput("total_revenue", width = 3),
          valueBoxOutput("avg_stay", width = 3)
        ),
        
        fluidRow(
          box(
            title = tags$span(icon("chart-bar"), " Monthly Overview"),
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("monthly_chart", height = "350px")
          )
        ),
        
        fluidRow(
          box(
            title = tags$span(icon("pie-chart"), " Gender Distribution"),
            status = "info",
            solidHeader = TRUE,
            width = 4,
            plotlyOutput("gender_chart", height = "300px")
          ),
          
          box(
            title = tags$span(icon("heartbeat"), " Top Conditions"),
            status = "success",
            solidHeader = TRUE,
            width = 8,
            plotlyOutput("conditions_chart", height = "300px")
          )
        )
      ),
      
      # ANALYTICS TAB
      tabItem(
        tabName = "analytics",
        fluidRow(
          box(
            title = tags$span(icon("chart-line"), " Age Analysis"),
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("age_histogram", height = "350px")
          ),
          
          box(
            title = tags$span(icon("clock"), " Length of Stay"),
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("stay_histogram", height = "350px")
          )
        ),
        
        fluidRow(
          box(
            title = tags$span(icon("hospital"), " Hospital Distribution"),
            status = "success",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("hospital_chart", height = "350px")
          )
        )
      ),
      
      # PATIENTS TAB
      tabItem(
        tabName = "patients",
        fluidRow(
          box(
            title = tags$span(icon("tint"), " Blood Types"),
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("blood_chart", height = "350px")
          ),
          
          box(
            title = tags$span(icon("user-md"), " Top Doctors"),
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("doctor_chart_simple", height = "350px")
          )
        ),
        
        fluidRow(
          box(
            title = tags$span(icon("procedures"), " Medications by Condition"),
            status = "success",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("medication_chart", height = "350px")
          )
        )
      ),
      
      # FINANCIAL TAB
      tabItem(
        tabName = "financial",
        fluidRow(
          box(
            title = tags$span(icon("chart-line"), " Revenue Trend"),
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("revenue_chart", height = "350px")
          )
        ),
        
        fluidRow(
          box(
            title = tags$span(icon("shield-alt"), " Insurance Distribution"),
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("insurance_chart_simple", height = "350px")
          ),
          
          box(
            title = tags$span(icon("money-bill"), " Billing vs Stay"),
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("billing_scatter_simple", height = "350px")
          )
        )
      ),
      
      # DATA TAB
      tabItem(
        tabName = "data",
        box(
          title = tags$span(icon("table"), " Patient Data"),
          status = "primary",
          solidHeader = TRUE,
          width = 12,
          DTOutput("data_table_simple"),
          br(),
          downloadButton("download_simple", "Download CSV", class = "btn-primary")
        )
      )
    )
  )
)

# Server logic - OPTIMIZED
server <- function(input, output, session) {
  
  # Reactive value to track filter status
  filter_applied <- reactiveVal(FALSE)
  
  # Reactive data with caching
  filtered_data <- reactive({
    data <- df
    
    if (input$gender != "All") {
      data <- data[data$Gender == input$gender, ]
    }
    
    data <- data[data$Age >= input$age[1] & data$Age <= input$age[2], ]
    
    if (!is.null(input$condition) && input$condition != "All") {
      data <- data[data$Medical.Condition %in% input$condition, ]
    }
    
    return(data)
  }) %>% bindCache(input$gender, input$age, input$condition)
  
  # Apply button
  observeEvent(input$apply, {
    filter_applied(TRUE)
    showNotification(
      paste("✅ Showing", nrow(filtered_data()), "patients"),
      type = "success",
      duration = 2
    )
  })
  
  # Reset filters
  observeEvent(input$reset, {
    filter_applied(FALSE)
    updateRadioButtons(session, "gender", selected = "All")
    updateSliderInput(session, "age", 
                      value = c(min(df$Age), max(df$Age)))
    updateSelectInput(session, "condition", selected = "All")
    showNotification("🔄 Filters reset", type = "info", duration = 2)
  })
  
  # Get current data
  current_data <- reactive({
    if (filter_applied()) {
      filtered_data()
    } else {
      df
    }
  })
  
  # Value boxes
  output$total_patients <- renderValueBox({
    data <- current_data()
    valueBox(
      format(nrow(data), big.mark = ","),
      "Total Patients",
      icon = icon("users"),
      color = "blue"
    )
  })
  
  output$avg_age <- renderValueBox({
    data <- current_data()
    valueBox(
      round(mean(data$Age), 1),
      "Average Age",
      icon = icon("calendar-alt"),
      color = "green"
    )
  })
  
  output$total_revenue <- renderValueBox({
    data <- current_data()
    total <- sum(data$Billing.Amount, na.rm = TRUE)
    valueBox(
      paste0("$", format(round(total/1000, 0), big.mark = ","), "K"),
      "Total Revenue",
      icon = icon("dollar-sign"),
      color = "yellow"
    )
  })
  
  output$avg_stay <- renderValueBox({
    data <- current_data()
    avg_stay <- round(mean(data$Length.of.Stay, na.rm = TRUE), 1)
    valueBox(
      paste(avg_stay, "days"),
      "Average Stay",
      icon = icon("bed"),
      color = "red"
    )
  })
  
  # Monthly Chart
  output$monthly_chart <- renderPlotly({
    data <- current_data()
    
    monthly <- data %>%
      group_by(Admission.Month) %>%
      summarise(patients = n(), .groups = "drop") %>%
      arrange(Admission.Month) %>%
      tail(12)  # Show last 12 months for performance
    
    plot_ly(monthly, x = ~Admission.Month, y = ~patients,
            type = "bar",
            marker = list(color = colors$categorical[1])) %>%
      layout(
        xaxis = list(title = "", tickangle = 45),
        yaxis = list(title = "Patients"),
        showlegend = FALSE
      )
  })
  
  # Gender Chart
  output$gender_chart <- renderPlotly({
    data <- current_data()
    gender_counts <- data %>% count(Gender)
    
    plot_ly(gender_counts, labels = ~Gender, values = ~n,
            type = "pie",
            marker = list(colors = colors$categorical[1:2]),
            textinfo = "label+percent") %>%
      layout(showlegend = FALSE)
  })
  
  # Conditions Chart
  output$conditions_chart <- renderPlotly({
    data <- current_data()
    
    conditions <- data %>%
      count(Medical.Condition) %>%
      arrange(desc(n)) %>%
      head(8)
    
    plot_ly(conditions, 
            x = ~reorder(Medical.Condition, n), 
            y = ~n,
            type = "bar",
            marker = list(color = colors$categorical)) %>%
      layout(
        xaxis = list(title = "", tickangle = 45),
        yaxis = list(title = "Patients"),
        showlegend = FALSE
      )
  })
  
  # Age Histogram
  output$age_histogram <- renderPlotly({
    data <- current_data()
    
    plot_ly(data, x = ~Age,
            type = "histogram",
            nbinsx = 20,
            marker = list(color = colors$categorical[3],
                         line = list(color = "white", width = 1))) %>%
      layout(
        xaxis = list(title = "Age"),
        yaxis = list(title = "Count")
      )
  })
  
  # Stay Histogram
  output$stay_histogram <- renderPlotly({
    data <- current_data()
    
    plot_ly(data, x = ~Length.of.Stay,
            type = "histogram",
            nbinsx = 15,
            marker = list(color = colors$categorical[4],
                         line = list(color = "white", width = 1))) %>%
      layout(
        xaxis = list(title = "Length of Stay (Days)"),
        yaxis = list(title = "Count")
      )
  })
  
  # Hospital Chart
  output$hospital_chart <- renderPlotly({
    data <- current_data()
    
    hospitals <- data %>%
      count(Hospital) %>%
      arrange(desc(n))
    
    plot_ly(hospitals, 
            x = ~reorder(Hospital, n), 
            y = ~n,
            type = "bar",
            marker = list(color = colors$categorical)) %>%
      layout(
        xaxis = list(title = "", tickangle = 45),
        yaxis = list(title = "Patients")
      )
  })
  
  # Blood Type Chart
  output$blood_chart <- renderPlotly({
    data <- current_data()
    
    blood_counts <- data %>%
      count(Blood.Type) %>%
      arrange(desc(n))
    
    plot_ly(blood_counts, labels = ~Blood.Type, values = ~n,
            type = "pie",
            marker = list(colors = colors$categorical),
            textinfo = "label+percent") %>%
      layout(showlegend = FALSE)
  })
  
  # Simple Doctor Chart
  output$doctor_chart_simple <- renderPlotly({
    data <- current_data()
    
    doctors <- data %>%
      count(Doctor) %>%
      arrange(desc(n)) %>%
      head(10)
    
    plot_ly(doctors, 
            x = ~n, 
            y = ~reorder(Doctor, n),
            type = "bar",
            orientation = "h",
            marker = list(color = colors$categorical)) %>%
      layout(
        xaxis = list(title = "Patients"),
        yaxis = list(title = "")
      )
  })
  
  # Medication Chart
  output$medication_chart <- renderPlotly({
    data <- current_data()
    
    meds <- data %>%
      count(Medical.Condition, Medication) %>%
      group_by(Medical.Condition) %>%
      slice_max(n, n = 2) %>%
      ungroup()
    
    plot_ly(meds,
            x = ~Medical.Condition,
            y = ~n,
            color = ~Medication,
            colors = colors$categorical,
            type = "bar") %>%
      layout(
        xaxis = list(title = "", tickangle = 45),
        yaxis = list(title = "Count"),
        barmode = "group"
      )
  })
  
  # Revenue Chart
  output$revenue_chart <- renderPlotly({
    data <- current_data()
    
    revenue <- data %>%
      mutate(Month = format(Date.of.Admission, "%Y-%m")) %>%
      group_by(Month) %>%
      summarise(revenue = sum(Billing.Amount, na.rm = TRUE), .groups = "drop") %>%
      arrange(Month) %>%
      tail(12)
    
    plot_ly(revenue, x = ~Month, y = ~revenue,
            type = "scatter",
            mode = "lines+markers",
            line = list(color = colors$categorical[1], width = 3),
            marker = list(color = colors$categorical[1], size = 8)) %>%
      layout(
        xaxis = list(title = "", tickangle = 45),
        yaxis = list(title = "Revenue ($)", tickformat = "$,")
      )
  })
  
  # Simple Insurance Chart
  output$insurance_chart_simple <- renderPlotly({
    data <- current_data()
    
    insurance <- data %>%
      count(Insurance.Provider) %>%
      arrange(desc(n)) %>%
      head(6)
    
    plot_ly(insurance,
            x = ~reorder(Insurance.Provider, n),
            y = ~n,
            type = "bar",
            marker = list(color = colors$categorical)) %>%
      layout(
        xaxis = list(title = "", tickangle = 45),
        yaxis = list(title = "Patients")
      )
  })
  
  # Simple Billing Scatter
  output$billing_scatter_simple <- renderPlotly({
    data <- current_data()
    
    # Sample for performance
    sample_data <- data %>%
      slice_sample(n = min(500, nrow(data)))
    
    plot_ly(sample_data,
            x = ~Length.of.Stay,
            y = ~Billing.Amount,
            color = ~Medical.Condition,
            colors = colors$categorical,
            type = "scatter",
            mode = "markers",
            marker = list(size = 6, opacity = 0.6)) %>%
      layout(
        xaxis = list(title = "Length of Stay (Days)"),
        yaxis = list(title = "Billing Amount ($)", tickformat = "$,")
      )
  })
  
  # Simple Data Table
  output$data_table_simple <- renderDT({
    data <- current_data() %>%
      select(Patient.ID, Name, Age, Gender, Medical.Condition, 
             Hospital, Billing.Amount, Length.of.Stay) %>%
      head(1000)  # Limit rows for performance
    
    datatable(
      data,
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        dom = 'Bfrtip',
        buttons = c('copy', 'csv')
      ),
      filter = 'top',
      class = "display compact stripe hover"
    ) %>%
      formatCurrency(columns = "Billing.Amount", currency = "$", digits = 0)
  })
  
  # Download handler
  output$download_simple <- downloadHandler(
    filename = function() {
      paste0("healthcare_data_", Sys.Date(), ".csv")
    },
    content = function(file) {
      data <- current_data()
      write.csv(data, file, row.names = FALSE)
    }
  )
}

# Run the app
cat("🎨 Launching Optimized Healthcare Dashboard...\n")
cat("⚡ Performance improvements:\n")
cat("   - Reduced dataset size\n")
cat("   - Added data caching\n")
cat("   - Simplified visualizations\n")
cat("   - Limited data table rows\n")
cat("👥 Patients:", nrow(df), "records\n")
cat("🌐 Opening browser window...\n\n")

shinyApp(ui = ui, server = server)