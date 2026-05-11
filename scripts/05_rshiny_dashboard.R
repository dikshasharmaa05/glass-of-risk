# =============================================================================
# Script 05: Interactive R Shiny Dashboard
# =============================================================================
# Project: Esophageal Cancer Analysis
# Dataset: Cleaned 'esoph' dataset
# Author: Capstone Project
# Date: Created
#
# Purpose:
# This script creates an interactive R Shiny dashboard for exploring the
# esophageal cancer dataset. Users can filter by age group and alcohol
# consumption to dynamically visualize cases, controls, and risk metrics.
#
# HOW TO RUN THIS APP:
# ====================
# 1. Make sure you have the required packages installed:
#    install.packages(c("shiny", "shinydashboard", "tidyverse", "DT"))
#
# 2. Set your working directory to the project folder:
#    setwd("D:/Capstone Project")
#
# 3. Run the app using one of these methods:
#    Method A: Source this entire script, then run:
#              shinyApp(ui = ui, server = server)
#
#    Method B: In RStudio, click the "Run App" button if RStudio detects
#              this is a Shiny app
#
#    Method C: Use the runApp() function:
#              runApp("scripts/05_rshiny_dashboard.R")
#
# 4. The app will open in your default web browser
#
# 5. To stop the app, press Esc in R/RStudio or close the browser window
#
# Packages Used:
# - shiny: Core Shiny framework for interactive web apps
# - shinydashboard: Enhanced dashboard layout with sidebar and boxes
# - tidyverse: For data manipulation (dplyr, ggplot2)
# - DT: For interactive data tables
# =============================================================================

# -----------------------------------------------------------------------------
# 1. Load Required Packages
# -----------------------------------------------------------------------------

# Load Shiny framework for building interactive web applications
library(shiny)

# Load shinydashboard for enhanced dashboard layout
library(shinydashboard)

# Load tidyverse for data manipulation and visualization
library(tidyverse)

# Load DT for interactive HTML tables
library(DT)

cat("Shiny Dashboard Script Loaded\n")
cat("To run the app, execute: shinyApp(ui = ui, server = server)\n\n")

# -----------------------------------------------------------------------------
# 1.5. Set Working Directory
# -----------------------------------------------------------------------------

# Ensure we're in the project root directory
if (basename(getwd()) == "scripts") {
  setwd("..")
  cat("Changed working directory to project root\n")
} else if (basename(getwd()) != "Capstone Project") {
  if (dir.exists("scripts") && dir.exists("data")) {
    # Already in project root
  } else if (dir.exists("../scripts") && dir.exists("../data")) {
    setwd("..")
    cat("Changed working directory to project root\n")
  } else {
    if (dir.exists("D:/Capstone Project")) {
      setwd("D:/Capstone Project")
      cat("Set working directory to: D:/Capstone Project\n")
    }
  }
}

cat("Current working directory:", getwd(), "\n\n")

# -----------------------------------------------------------------------------
# 2. Load and Prepare Data
# -----------------------------------------------------------------------------

# Load the cleaned dataset
# This data will be used by the Shiny app
# Note: In a real deployment, you might want to load this in the server
# function to avoid loading it every time the script is sourced
df <- read_csv("data/esoph_cleaned.csv", 
               col_types = cols(
                 agegp = col_factor(ordered = TRUE),
                 alcgp = col_factor(ordered = TRUE),
                 tobgp = col_factor(ordered = TRUE),
                 ncases = col_integer(),
                 ncontrols = col_integer(),
                 total_participants = col_integer(),
                 cases_to_controls_ratio = col_double(),
                 case_rate = col_double(),
                 high_risk = col_logical()
               ))

# Get unique values for dropdown/checkbox options
# These will be used in the UI to populate selection inputs
age_groups <- levels(df$agegp)
alcohol_groups <- levels(df$alcgp)
tobacco_groups <- levels(df$tobgp)

cat("Data loaded successfully.\n")
cat("Age groups:", length(age_groups), "\n")
cat("Alcohol groups:", length(alcohol_groups), "\n")
cat("Tobacco groups:", length(tobacco_groups), "\n\n")

# -----------------------------------------------------------------------------
# 3. USER INTERFACE (UI) - Dashboard Layout
# -----------------------------------------------------------------------------

# UI STRUCTURE EXPLANATION:
# The UI defines what the user sees and interacts with. We use shinydashboard
# which provides a professional dashboard layout with:
# - Header: Title and branding
# - Sidebar: Input controls (filters)
# - Body: Main content area with outputs (plots, tables)

ui <- dashboardPage(
  
  # ---------------------------------------------------------------------------
  # 3.1 Dashboard Header
  # ---------------------------------------------------------------------------
  # The header appears at the top of the dashboard
  
  dashboardHeader(
    title = "Esophageal Cancer Analysis Dashboard",
    titleWidth = 350
  ),
  
  # ---------------------------------------------------------------------------
  # 3.2 Dashboard Sidebar
  # ---------------------------------------------------------------------------
  # The sidebar contains input controls that allow users to filter data
  # All inputs are reactive - when changed, they trigger updates in outputs
  
  dashboardSidebar(
    width = 300,
    
    # Sidebar menu with collapsible sections
    sidebarMenu(
      
      # Input Section 1: Age Group Selection
      # This allows users to select one or more age groups
      # The selection determines which data is displayed in the outputs
      menuItem("Data Filters", 
               icon = icon("filter"),
               startExpanded = TRUE,
               
               # Age Group Selector
               # Using checkboxGroupInput allows multiple selections
               # Users can select any combination of age groups
               h4("Age Group Selection", style = "margin-left: 15px; margin-top: 10px;"),
               checkboxGroupInput(
                 inputId = "selected_agegp",  # ID used in server to access this input
                 label = "Select Age Groups:",
                 choices = age_groups,  # Options from the dataset
                 selected = age_groups  # Initially all groups selected
               ),
               
               br(),  # Line break for spacing
               
               # Input Section 2: Alcohol Group Selection
               # Similar to age groups, allows multiple alcohol consumption groups
               h4("Alcohol Consumption Selection", style = "margin-left: 15px;"),
               checkboxGroupInput(
                 inputId = "selected_alcgp",  # ID used in server to access this input
                 label = "Select Alcohol Groups:",
                 choices = alcohol_groups,  # Options from the dataset
                 selected = alcohol_groups  # Initially all groups selected
               ),
               
               br(),
               
               # Optional: Tobacco Group Filter (bonus feature)
               h4("Tobacco Consumption (Optional)", style = "margin-left: 15px;"),
               checkboxGroupInput(
                 inputId = "selected_tobgp",
                 label = "Select Tobacco Groups:",
                 choices = tobacco_groups,
                 selected = tobacco_groups
               ),
               
               br(),
               
               # Action button to refresh/update (optional, reactive inputs update automatically)
               actionButton(
                 inputId = "update_button",
                 label = "Update Dashboard",
                 icon = icon("refresh"),
                 style = "margin-left: 15px; width: 200px;"
               )
      ),
      
      # Information section
      menuItem("About", 
               icon = icon("info-circle"),
               menuSubItem("Dataset: Esophageal Cancer Study", 
                           icon = icon("database")),
               menuSubItem("Variables: Age, Alcohol, Tobacco", 
                           icon = icon("list")),
               menuSubItem("Metrics: Cases, Controls, Risk", 
                           icon = icon("chart-line"))
      )
    )
  ),
  
  # ---------------------------------------------------------------------------
  # 3.3 Dashboard Body
  # ---------------------------------------------------------------------------
  # The body contains the main content: plots, tables, and summaries
  # All outputs are reactive and update when inputs change
  
  dashboardBody(
    
    # Use fluidRow and column for responsive layout
    # This creates a grid system similar to Bootstrap
    
    fluidRow(
      
      # Output 1: Bar Plot Box
      # This displays a bar plot that updates based on selected filters
      box(
        title = "Cases and Controls by Selected Groups",
        status = "primary",
        solidHeader = TRUE,
        width = 12,  # Full width (12 columns out of 12)
        height = 500,
        collapsible = TRUE,
        
        # Plot output - this is rendered in the server function
        plotOutput(
          outputId = "cases_controls_plot",  # ID used in server to render this
          height = "450px"
        ),
        
        # Help text below the plot
        br(),
        helpText("This plot shows the number of cases (esophageal cancer) and controls",
                 "for the selected age and alcohol consumption groups.",
                 "Bars update dynamically based on your filter selections.")
      )
    ),
    
    fluidRow(
      
      # Output 2: Risk Summary Table
      # This displays a summary table with risk metrics
      box(
        title = "Risk Summary Table",
        status = "success",
        solidHeader = TRUE,
        width = 12,
        collapsible = TRUE,
        
        # Interactive table output using DT package
        # DT provides searchable, sortable tables
        DT::dataTableOutput(
          outputId = "risk_summary_table"  # ID used in server to render this
        ),
        
        br(),
        helpText("This table shows risk metrics for the filtered data.",
                 "You can search, sort, and filter the table using the controls above.")
      )
    ),
    
    fluidRow(
      
      # Output 3: Summary Statistics Box
      box(
        title = "Summary Statistics",
        status = "info",
        solidHeader = TRUE,
        width = 6,
        collapsible = TRUE,
        
        # Text output for summary statistics
        verbatimTextOutput(
          outputId = "summary_stats"  # ID used in server to render this
        )
      ),
      
      # Output 4: Data Info Box
      box(
        title = "Filtered Data Information",
        status = "warning",
        solidHeader = TRUE,
        width = 6,
        collapsible = TRUE,
        
        # Text output for data information
        verbatimTextOutput(
          outputId = "data_info"  # ID used in server to render this
        )
      )
    )
  )
)

# -----------------------------------------------------------------------------
# 4. SERVER LOGIC - Reactive Data Processing
# -----------------------------------------------------------------------------

# SERVER STRUCTURE EXPLANATION:
# The server function contains the logic that processes inputs and generates
# outputs. It uses reactive programming where:
# - Inputs are accessed via input$inputId
# - Outputs are assigned via output$outputId
# - Reactive expressions (reactive({})) compute values that update when
#   dependencies change
# - renderPlot(), renderTable(), etc. create the actual output objects

server <- function(input, output, session) {
  
  # Load data inside server to ensure it's available
  # This ensures data is loaded in the server's environment
  if (!exists("df") || is.null(df)) {
    df <- read_csv("data/esoph_cleaned.csv", 
                   col_types = cols(
                     agegp = col_factor(ordered = TRUE),
                     alcgp = col_factor(ordered = TRUE),
                     tobgp = col_factor(ordered = TRUE),
                     ncases = col_integer(),
                     ncontrols = col_integer(),
                     total_participants = col_integer(),
                     cases_to_controls_ratio = col_double(),
                     case_rate = col_double(),
                     high_risk = col_logical()
                   ))
  }
  
  # ---------------------------------------------------------------------------
  # 4.1 Reactive Data Filtering
  # ---------------------------------------------------------------------------
  # This reactive expression filters the data based on user selections
  # It automatically updates when any of the input selections change
  
  filtered_data <- reactive({
    
    # Validate inputs - ensure at least one group is selected
    # This prevents errors when all options are deselected
    if (is.null(input$selected_agegp) || length(input$selected_agegp) == 0) {
      return(df %>% filter(FALSE))  # Return empty dataset
    }
    
    if (is.null(input$selected_alcgp) || length(input$selected_alcgp) == 0) {
      return(df %>% filter(FALSE))  # Return empty dataset
    }
    
    if (is.null(input$selected_tobgp) || length(input$selected_tobgp) == 0) {
      return(df %>% filter(FALSE))  # Return empty dataset
    }
    
    # Filter data based on selected age groups, alcohol groups, and tobacco groups
    # The filter() function from dplyr keeps only rows matching the conditions
    filtered <- df %>%
      filter(
        agegp %in% input$selected_agegp,      # Age group in selected list
        alcgp %in% input$selected_alcgp,      # Alcohol group in selected list
        tobgp %in% input$selected_tobgp        # Tobacco group in selected list
      )
    
    return(filtered)
  })
  
  # ---------------------------------------------------------------------------
  # 4.2 Output 1: Bar Plot - Cases and Controls
  # ---------------------------------------------------------------------------
  # This renders a bar plot showing cases and controls for filtered data
  
  output$cases_controls_plot <- renderPlot({
    
    # Get the filtered dataset
    data <- filtered_data()
    
    # Check if data is empty (no matches)
    if (nrow(data) == 0) {
      # Create empty plot with message
      plot(1, 1, type = "n", axes = FALSE, xlab = "", ylab = "")
      text(1, 1, "No data available for selected filters.\nPlease select at least one group in each category.",
           cex = 1.2, col = "red")
      return()
    }
    
    # Prepare data for plotting
    # Group by age and alcohol groups, then summarize cases and controls
    plot_data <- data %>%
      group_by(agegp, alcgp) %>%
      summarise(
        total_cases = sum(ncases),
        total_controls = sum(ncontrols),
        .groups = 'drop'
      ) %>%
      # Create a combined label for x-axis
      mutate(combination = paste(agegp, "\n", alcgp))
    
    # Create the bar plot using ggplot2
    # This is a grouped bar chart showing cases and controls side by side
    p <- ggplot(plot_data, aes(x = combination)) +
      # Bars for cases
      geom_bar(aes(y = total_cases, fill = "Cases"),
               stat = "identity",
               position = position_dodge(width = 0.9),
               alpha = 0.8,
               color = "black") +
      # Bars for controls
      geom_bar(aes(y = total_controls, fill = "Controls"),
               stat = "identity",
               position = position_dodge(width = 0.9),
               alpha = 0.8,
               color = "black") +
      # Customize colors
      scale_fill_manual(
        name = "Type",
        values = c("Cases" = "coral", "Controls" = "lightblue")
      ) +
      # Labels and title
      labs(
        title = "Cases and Controls by Age and Alcohol Consumption Groups",
        subtitle = paste("Filtered data:", nrow(data), "group combinations"),
        x = "Age Group × Alcohol Consumption Group",
        y = "Count",
        fill = "Type"
      ) +
      # Theme customization
      theme_minimal() +
      theme(
        plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 11, hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
        axis.text.y = element_text(size = 10),
        legend.position = "bottom",
        panel.grid.major.x = element_blank()
      )
    
    # Return the plot
    print(p)
  })
  
  # ---------------------------------------------------------------------------
  # 4.3 Output 2: Risk Summary Table
  # ---------------------------------------------------------------------------
  # This renders an interactive table with risk metrics
  
  output$risk_summary_table <- DT::renderDataTable({
    
    # Get the filtered dataset
    data <- filtered_data()
    
    # Check if data is empty
    if (nrow(data) == 0) {
      return(data.frame(Message = "No data available for selected filters."))
    }
    
    # Create summary table with risk metrics
    # This table shows risk ratios and proportions for each group combination
    summary_table <- data %>%
      group_by(agegp, alcgp, tobgp) %>%
      summarise(
        Cases = sum(ncases),
        Controls = sum(ncontrols),
        Total_Participants = sum(total_participants),
        Case_Rate = round(mean(case_rate, na.rm = TRUE), 4),
        Risk_Ratio = round(mean(cases_to_controls_ratio, na.rm = TRUE), 4),
        High_Risk = ifelse(any(high_risk), "Yes", "No"),
        .groups = 'drop'
      ) %>%
      arrange(desc(Case_Rate))  # Sort by case rate (highest first)
    
    # Create interactive DataTable
    # DT::datatable() creates an HTML table with search, sort, and filter features
    DT::datatable(
      summary_table,
      options = list(
        pageLength = 10,           # Show 10 rows per page
        lengthMenu = c(5, 10, 25, 50),  # Page length options
        searching = TRUE,           # Enable search box
        ordering = TRUE,            # Enable column sorting
        scrollX = TRUE              # Horizontal scroll for wide tables
      ),
      rownames = FALSE,             # Don't show row numbers
      filter = "top",               # Show filters at top of table
      caption = "Risk metrics for selected age, alcohol, and tobacco groups"
    ) %>%
      # Format numeric columns
      DT::formatRound(
        columns = c("Case_Rate", "Risk_Ratio"),
        digits = 4
      )
  })
  
  # ---------------------------------------------------------------------------
  # 4.4 Output 3: Summary Statistics
  # ---------------------------------------------------------------------------
  # This displays summary statistics for the filtered data
  
  output$summary_stats <- renderPrint({
    
    # Get the filtered dataset
    data <- filtered_data()
    
    # Check if data is empty
    if (nrow(data) == 0) {
      cat("No data available for selected filters.\n")
      return()
    }
    
    cat("SUMMARY STATISTICS FOR FILTERED DATA\n")
    cat("=====================================\n\n")
    
    cat("Total Cases:", sum(data$ncases), "\n")
    cat("Total Controls:", sum(data$ncontrols), "\n")
    cat("Total Participants:", sum(data$total_participants), "\n\n")
    
    cat("Mean Cases per Group:", round(mean(data$ncases), 2), "\n")
    cat("Mean Controls per Group:", round(mean(data$ncontrols), 2), "\n")
    cat("Mean Case Rate:", round(mean(data$case_rate, na.rm = TRUE), 4), "\n")
    cat("Mean Risk Ratio:", round(mean(data$cases_to_controls_ratio, na.rm = TRUE), 4), "\n\n")
    
    cat("High-Risk Groups:", sum(data$high_risk, na.rm = TRUE), 
        "out of", nrow(data), "\n")
  })
  
  # ---------------------------------------------------------------------------
  # 4.5 Output 4: Data Information
  # ---------------------------------------------------------------------------
  # This displays information about the filtered dataset
  
  output$data_info <- renderPrint({
    
    # Get the filtered dataset
    data <- filtered_data()
    
    cat("FILTERED DATA INFORMATION\n")
    cat("=========================\n\n")
    
    cat("Number of Rows:", nrow(data), "\n")
    cat("Number of Columns:", ncol(data), "\n\n")
    
    if (nrow(data) > 0) {
      cat("Selected Age Groups:", paste(input$selected_agegp, collapse = ", "), "\n")
      cat("Selected Alcohol Groups:", paste(input$selected_alcgp, collapse = ", "), "\n")
      cat("Selected Tobacco Groups:", paste(input$selected_tobgp, collapse = ", "), "\n\n")
      
      cat("Unique Age Groups in Data:", length(unique(data$agegp)), "\n")
      cat("Unique Alcohol Groups in Data:", length(unique(data$alcgp)), "\n")
      cat("Unique Tobacco Groups in Data:", length(unique(data$tobgp)), "\n")
    } else {
      cat("No data matches the selected filters.\n")
      cat("Please adjust your filter selections.\n")
    }
  })
}

# -----------------------------------------------------------------------------
# 5. CREATE AND RETURN SHINY APP OBJECT
# -----------------------------------------------------------------------------

# This creates the Shiny application object
# For runApp() to work, the script must return this object
# The shinyApp() function combines the UI and server into a runnable app

app <- shinyApp(ui = ui, server = server)

# Return the app object (required for runApp() to work)
# This allows the script to work with both:
# - runApp("scripts/05_rshiny_dashboard.R")
# - source() then shinyApp(ui = ui, server = server)
app

# -----------------------------------------------------------------------------
# END OF SCRIPT
# -----------------------------------------------------------------------------
# 
# ALTERNATIVE WAYS TO RUN:
# 
# 1. If you want to run without automatically opening browser:
#    shinyApp(ui = ui, server = server, options = list(launch.browser = FALSE))
#
# 2. If you want to specify a port:
#    shinyApp(ui = ui, server = server, options = list(port = 3838))
#
# 3. To run from RStudio:
#    - Click "Source" to load the script
#    - Then run: shinyApp(ui = ui, server = server)
#    - Or use the "Run App" button if RStudio detects it's a Shiny app
#
# 4. To deploy the app:
#    - Use shinyapps.io (free tier available)
#    - Or deploy to your own Shiny Server
#    - Or use RStudio Connect
#
# TROUBLESHOOTING:
# - If packages are missing, install them: install.packages(c("shiny", "shinydashboard", "tidyverse", "DT"))
# - If data file not found, check working directory: getwd()
# - Set working directory: setwd("D:/Capstone Project")
# - Check data file exists: file.exists("data/esoph_cleaned.csv")
#
# -----------------------------------------------------------------------------

