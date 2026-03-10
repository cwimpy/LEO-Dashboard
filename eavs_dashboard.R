# EAVS Shiny Dashboard
# Election Administration and Voting Survey Data Visualization

library(shiny)
library(shinydashboard)
library(DT)
library(plotly)
library(dplyr)
library(ggplot2)
library(leaflet)
library(leaflet.extras)
library(readr)
library(scales)
library(tidyr)
library(sf)
library(jsonlite)

# Load the cleaned data (assumes data preparation script has been run)
load_dashboard_data <- function() {
  data_dir <- "dashboard_data"
  
  if (!dir.exists(data_dir)) {
    stop("Dashboard data directory not found. Please run the data preparation script first.")
  }
  
  cat("Loading dashboard data...\n")

  # Use enhanced data if it exists (produced by demographic_prep.R)
  jurisdiction_file <- if (file.exists(file.path(data_dir, "jurisdiction_data_enhanced.csv"))) {
    cat("Enhanced jurisdiction data found – loading demographic layer.\n")
    file.path(data_dir, "jurisdiction_data_enhanced.csv")
  } else {
    cat("No enhanced data found. Run demographic_prep.R to add demographics.\n")
    file.path(data_dir, "jurisdiction_data.csv")
  }

  # Load with error handling
  tryCatch({
    jurisdiction_data <- read_csv(jurisdiction_file, show_col_types = FALSE)
    
    # Debug: Check column names
    cat("Jurisdiction data columns (first 10):\n")
    print(head(names(jurisdiction_data), 10))
    
    # Check for empty column names
    empty_cols <- which(names(jurisdiction_data) == "" | 
                          is.na(names(jurisdiction_data)) | 
                          nchar(names(jurisdiction_data)) == 0)
    
    if (length(empty_cols) > 0) {
      cat("Warning: Found empty column names, removing them.\n")
      jurisdiction_data <- jurisdiction_data[, -empty_cols]
    }
    
    # Fix any remaining column name issues
    names(jurisdiction_data) <- make.names(names(jurisdiction_data), unique = TRUE)
    
    result <- list(
      jurisdiction = jurisdiction_data,
      state_summary = read_csv(file.path(data_dir, "state_summary.csv"), show_col_types = FALSE),
      national_summary = read_csv(file.path(data_dir, "national_summary.csv"), show_col_types = FALSE),
      overview = read_csv(file.path(data_dir, "overview_data.csv"), show_col_types = FALSE),
      registration = read_csv(file.path(data_dir, "registration_data.csv"), show_col_types = FALSE),
      mail_voting = read_csv(file.path(data_dir, "mail_voting_data.csv"), show_col_types = FALSE),
      provisional = read_csv(file.path(data_dir, "provisional_data.csv"), show_col_types = FALSE),
      polling = read_csv(file.path(data_dir, "polling_data.csv"), show_col_types = FALSE),
      uocava = read_csv(file.path(data_dir, "uocava_data.csv"), show_col_types = FALSE)
    )
    
    cat("Data loaded successfully!\n")
    return(result)
    
  }, error = function(e) {
    cat("Error loading data:", e$message, "\n")
    stop(e)
  })
}

# UI
ui <- dashboardPage(
  dashboardHeader(
    title = tags$span(
      tags$img(src = "iri.png", height = "40px", style = "margin-right: 10px; vertical-align: middle;"),
      "LEO Dashboard"
    ),
    titleWidth = 300
  ),
  
  dashboardSidebar(
    sidebarMenu(
      id = "tabs",
      menuItem("Overview", tabName = "overview", icon = icon("chart-line")),
      menuItem("Registration", tabName = "registration", icon = icon("user-plus")),
      menuItem("Turnout Analysis", tabName = "turnout", icon = icon("vote-yea")),
      menuItem("Mail Voting", tabName = "mail_voting", icon = icon("envelope")),
      menuItem("Provisional Ballots", tabName = "provisional", icon = icon("question-circle")),
      menuItem("Polling Operations", tabName = "polling", icon = icon("building")),
      menuItem("UOCAVA", tabName = "uocava", icon = icon("globe")),
      menuItem("Jurisdiction Profile", tabName = "jurisdiction_profile", icon = icon("map-marker-alt")),
      menuItem("Interactive Map", tabName = "map", icon = icon("map")),
      menuItem("Data Explorer", tabName = "explorer", icon = icon("table"))
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        /* Custom IRI Branding */
        .skin-blue .main-header .navbar {
          background-color: #ffffff;
          border-bottom: 2px solid #cc092f;
        }
        .skin-blue .main-header .logo {
          background-color: #ffffff;
          color: #333333;
          border-bottom: 2px solid #cc092f;
          font-weight: bold;
        }
        .skin-blue .main-header .logo:hover {
          background-color: #f5f5f5;
        }
        .skin-blue .main-header .navbar .sidebar-toggle {
          color: #333333;
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover {
          background-color: #f5f5f5;
        }
        .skin-blue .main-sidebar {
          background-color: #222d32;
        }
        .skin-blue .sidebar-menu > li.active > a,
        .skin-blue .sidebar-menu > li:hover > a {
          border-left-color: #cc092f;
        }
        .box.box-primary {
          border-top-color: #cc092f;
        }
        .box.box-solid.box-primary > .box-header {
          background: #cc092f;
          background-color: #cc092f;
        }
        .btn-primary {
          background-color: #cc092f;
          border-color: #a60726;
        }
        .btn-primary:hover, .btn-primary:active, .btn-primary:focus {
          background-color: #a60726;
          border-color: #8a0620;
        }
        .nav-tabs-custom > .nav-tabs > li.active {
          border-top-color: #cc092f;
        }
        .content-wrapper, .right-side {
          background-color: #f4f4f4;
        }
        .small-box {
          border-radius: 5px;
        }
        /* Value box custom colors */
        .bg-blue {
          background-color: #cc092f !important;
        }
        /* Info boxes */
        .info-box-icon {
          border-radius: 2px;
        }
        .small-box.bg-blue {
          background-color: #cc092f !important;
        }
        /* Clickable similar jurisdictions */
        .similar-jurisdiction-item {
          cursor: pointer;
          transition: background-color 0.2s;
        }
        .similar-jurisdiction-item:hover {
          background-color: #f0f0f0;
        }
      "))
    ),
    
    tabItems(
      # Overview Tab
      tabItem(tabName = "overview",
              fluidRow(
                valueBoxOutput("total_jurisdictions"),
                valueBoxOutput("total_registered"),
                valueBoxOutput("national_turnout")
              ),
              
              fluidRow(
                box(
                  title = "Turnout Rate by State", status = "primary", solidHeader = TRUE,
                  width = 6, height = 450,
                  plotlyOutput("state_turnout_plot")
                ),
                box(
                  title = "Jurisdiction Size Distribution", status = "primary", solidHeader = TRUE,
                  width = 6, height = 450,
                  plotlyOutput("jurisdiction_size_plot")
                )
              ),
              
              fluidRow(
                box(
                  title = "Regional Comparison", status = "primary", solidHeader = TRUE,
                  width = 12, height = 400,
                  plotlyOutput("regional_comparison")
                )
              )
      ),
      
      # Registration Tab
      tabItem(tabName = "registration",
              fluidRow(
                box(
                  title = "Filters", status = "primary", solidHeader = TRUE,
                  width = 3, height = 200,
                  selectInput("reg_state", "Select State:", 
                              choices = NULL, multiple = TRUE),
                  selectInput("reg_size", "Jurisdiction Size:", 
                              choices = NULL, multiple = TRUE)
                ),
                box(
                  title = "Registration Summary", status = "info", solidHeader = TRUE,
                  width = 9, height = 200,
                  DT::dataTableOutput("reg_summary_table")
                )
              ),
              
              fluidRow(
                box(
                  title = "Registration Methods", status = "primary", solidHeader = TRUE,
                  width = 6, height = 400,
                  plotlyOutput("registration_methods_plot")
                ),
                box(
                  title = "Active vs Inactive Registrations", status = "primary", solidHeader = TRUE,
                  width = 6, height = 400,
                  plotlyOutput("active_inactive_plot")
                )
              )
      ),
      
      # Turnout Analysis Tab
      tabItem(tabName = "turnout",
              fluidRow(
                box(
                  title = "Turnout Rate Distribution", status = "primary", solidHeader = TRUE,
                  width = 6, height = 400,
                  plotlyOutput("turnout_distribution")
                ),
                box(
                  title = "Voting Methods", status = "primary", solidHeader = TRUE,
                  width = 6, height = 400,
                  plotlyOutput("voting_methods_plot")
                )
              ),
              
              fluidRow(
                box(
                  title = "Turnout vs Registration Scatterplot", status = "primary", solidHeader = TRUE,
                  width = 12, height = 450,
                  plotlyOutput("turnout_scatter")
                )
              )
      ),
      
      # Mail Voting Tab
      tabItem(tabName = "mail_voting",
              fluidRow(
                valueBoxOutput("mail_sent_total"),
                valueBoxOutput("mail_return_rate"),
                valueBoxOutput("mail_acceptance_rate")
              ),
              
              fluidRow(
                box(
                  title = "Mail Ballot Return Rates by State", status = "primary", solidHeader = TRUE,
                  width = 8, height = 450,
                  plotlyOutput("mail_return_by_state")
                ),
                box(
                  title = "Mail Voting Statistics", status = "info", solidHeader = TRUE,
                  width = 4, height = 450,
                  DT::dataTableOutput("mail_stats_table")
                )
              )
      ),
      
      # Provisional Ballots Tab
      tabItem(tabName = "provisional",
              fluidRow(
                box(
                  title = "Provisional Ballot Outcomes", status = "primary", solidHeader = TRUE,
                  width = 6, height = 400,
                  plotlyOutput("provisional_outcomes")
                ),
                box(
                  title = "Provisional Rates by State", status = "primary", solidHeader = TRUE,
                  width = 6, height = 400,
                  plotlyOutput("provisional_by_state")
                )
              )
      ),
      
      # Polling Operations Tab
      tabItem(tabName = "polling",
              fluidRow(
                box(
                  title = "Poll Worker Ratios", status = "primary", solidHeader = TRUE,
                  width = 6, height = 400,
                  plotlyOutput("poll_worker_ratio")
                ),
                box(
                  title = "Polling Places per Jurisdiction", status = "primary", solidHeader = TRUE,
                  width = 6, height = 400,
                  plotlyOutput("polling_places_plot")
                )
              )
      ),
      
      # UOCAVA Tab
      tabItem(tabName = "uocava",
              fluidRow(
                box(
                  title = "UOCAVA Ballot Return Rates", status = "primary", solidHeader = TRUE,
                  width = 6, height = 400,
                  plotlyOutput("uocava_return_rates")
                ),
                box(
                  title = "UOCAVA by State", status = "primary", solidHeader = TRUE,
                  width = 6, height = 400,
                  plotlyOutput("uocava_by_state")
                )
              )
      ),
      
      # Jurisdiction Profile Tab
      tabItem(tabName = "jurisdiction_profile",
              fluidRow(
                box(
                  title = "Select Jurisdiction", status = "primary", solidHeader = TRUE,
                  width = 4, height = 150,
                  selectInput("profile_state", "Select State:", 
                              choices = NULL, selected = NULL),
                  selectInput("profile_jurisdiction", "Select Jurisdiction:", 
                              choices = NULL, selected = NULL)
                ),
                box(
                  title = "Quick Stats", status = "info", solidHeader = TRUE,
                  width = 8, height = 150,
                  div(id = "quick_stats_content",
                      style = "padding: 10px;",
                      h4("Select a jurisdiction to view detailed statistics")
                  )
                )
              ),
              
              # Main jurisdiction profile content (initially hidden)
              conditionalPanel(
                condition = "input.profile_jurisdiction != ''",
                
                fluidRow(
                  valueBoxOutput("jurisdiction_registered", width = 3),
                  valueBoxOutput("jurisdiction_turnout", width = 3),
                  valueBoxOutput("jurisdiction_mail_rate", width = 3),
                  valueBoxOutput("jurisdiction_size_category", width = 3)
                ),

                # Demographics row — only visible when enhanced data is loaded
                uiOutput("jurisdiction_demographics_row"),

                fluidRow(
                  box(
                    title = "Registration Details", status = "primary", solidHeader = TRUE,
                    width = 6, height = 350,
                    tableOutput("jurisdiction_registration_table")
                  ),
                  box(
                    title = "Voting Methods Breakdown", status = "primary", solidHeader = TRUE,
                    width = 6, height = 350,
                    plotlyOutput("jurisdiction_voting_methods")
                  )
                ),
                
                fluidRow(
                  box(
                    title = "Mail Voting Performance", status = "primary", solidHeader = TRUE,
                    width = 4, height = 300,
                    tableOutput("jurisdiction_mail_table")
                  ),
                  box(
                    title = "Provisional Ballots", status = "primary", solidHeader = TRUE,
                    width = 4, height = 300,
                    tableOutput("jurisdiction_provisional_table")
                  ),
                  box(
                    title = "Similar Jurisdictions", status = "warning", solidHeader = TRUE,
                    width = 4, height = 300,
                    div(
                      style = "text-align: center; padding: 20px;",
                      h5("Find Similar Jurisdictions"),
                      br(),
                      actionButton("find_similar_size", "Similar by Size", 
                                   class = "btn-warning", style = "margin: 5px;"),
                      br(),
                      actionButton("find_similar_demographics", "Similar Demographics", 
                                   class = "btn-warning", style = "margin: 5px;"),
                      br(),
                      actionButton("find_similar_performance", "Similar Performance",
                                   class = "btn-warning", style = "margin: 5px;"),
                      br(),
                      hr(),
                      uiOutput("similar_jurisdictions_display")
                    )
                  )
                ),
                
                fluidRow(
                  box(
                    title = "Complete Jurisdiction Data", status = "info", solidHeader = TRUE,
                    width = 12, height = 400, collapsible = TRUE, collapsed = TRUE,
                    DT::dataTableOutput("jurisdiction_complete_data")
                  )
                )
              )
      ),

      # Interactive Map Tab
      tabItem(tabName = "map",
              fluidRow(
                box(
                  title = "Interactive Jurisdiction Map", status = "primary", solidHeader = TRUE,
                  width = 12,
                  p("Click on a state to view jurisdictions, then click a jurisdiction to view its details."),
                  leafletOutput("jurisdiction_map", height = 600)
                )
              ),
              fluidRow(
                box(
                  title = "Map Controls", status = "info", solidHeader = TRUE,
                  width = 12,
                  selectInput("map_metric", "Color By:",
                              choices = c("Turnout Rate" = "turnout_rate",
                                        "Mail Return Rate" = "mail_return_rate",
                                        "Registration Rate" = "registration_rate",
                                        "Jurisdiction Size" = "jurisdiction_size"),
                              selected = "turnout_rate"),
                  p("Map shows jurisdictions colored by the selected metric. Darker colors indicate higher values.")
                )
              )
      ),

      # Data Explorer Tab
      tabItem(tabName = "explorer",
              fluidRow(
                box(
                  title = "Data Explorer", status = "primary", solidHeader = TRUE,
                  width = 12,
                  DT::dataTableOutput("data_explorer_table")
                )
              )
      )
    )
  )
)

# Server - Minimal version for debugging
server <- function(input, output, session) {
  
  cat("=== SERVER STARTING ===\n")
  
  # Load data with extensive error checking
  data <- reactive({
    cat("=== ATTEMPTING TO LOAD DATA ===\n")
    tryCatch({
      loaded_data <- load_dashboard_data()
      
      # Detailed data inspection
      cat("=== DETAILED DATA INSPECTION ===\n")
      
      # Check jurisdiction data
      if (!is.null(loaded_data$jurisdiction)) {
        cat("Jurisdiction data rows:", nrow(loaded_data$jurisdiction), "\n")
        cat("Jurisdiction data columns:", ncol(loaded_data$jurisdiction), "\n")
        cat("All column names:\n")
        print(names(loaded_data$jurisdiction))
        
        # Check specific columns we need
        key_cols <- c("a1a", "a1b", "f1a", "state_abbr", "jurisdiction_name")
        for (col in key_cols) {
          if (col %in% names(loaded_data$jurisdiction)) {
            non_na_count <- sum(!is.na(loaded_data$jurisdiction[[col]]))
            cat(col, "- Non-NA values:", non_na_count, "\n")
            
            if (non_na_count > 0) {
              if (is.numeric(loaded_data$jurisdiction[[col]])) {
                cat("  Range:", min(loaded_data$jurisdiction[[col]], na.rm = TRUE), 
                    "to", max(loaded_data$jurisdiction[[col]], na.rm = TRUE), "\n")
              } else {
                unique_vals <- unique(loaded_data$jurisdiction[[col]])
                cat("  Sample values:", paste(head(unique_vals, 3), collapse = ", "), "\n")
              }
            }
          } else {
            cat(col, "- MISSING from data\n")
          }
        }
      }
      
      # Check other datasets
      for (dataset_name in names(loaded_data)) {
        if (dataset_name != "jurisdiction" && !is.null(loaded_data[[dataset_name]])) {
          cat(dataset_name, "data rows:", nrow(loaded_data[[dataset_name]]), "\n")
        } else if (is.null(loaded_data[[dataset_name]])) {
          cat(dataset_name, "- IS NULL\n")
        }
      }
      
      cat("=== DATA INSPECTION COMPLETE ===\n")
      return(loaded_data)
      
    }, error = function(e) {
      cat("ERROR in data reactive:", e$message, "\n")
      cat("Call stack:", paste(capture.output(traceback()), collapse = "\n"), "\n")
      return(NULL)
    })
  })
  
  cat("=== DATA REACTIVE CREATED ===\n")
  
  # Test basic outputs first
  output$total_jurisdictions <- renderValueBox({
    cat("=== RENDERING TOTAL JURISDICTIONS ===\n")
    tryCatch({
      if (is.null(data())) {
        cat("Data is NULL\n")
        return(valueBox(0, "Loading...", icon = icon("hourglass")))
      }
      
      cat("Data is not NULL, checking jurisdiction data\n")
      if (is.null(data()$jurisdiction)) {
        cat("Jurisdiction data is NULL\n")
        return(valueBox(0, "No Data", icon = icon("exclamation")))
      }
      
      row_count <- nrow(data()$jurisdiction)
      cat("Row count:", row_count, "\n")
      
      valueBox(
        value = row_count,
        subtitle = "Total Jurisdictions",
        icon = icon("building"),
        color = "blue"
      )
    }, error = function(e) {
      cat("ERROR in total_jurisdictions:", e$message, "\n")
      valueBox("Error", "Check Console", icon = icon("exclamation"), color = "red")
    })
  })
  
  cat("=== TOTAL JURISDICTIONS OUTPUT CREATED ===\n")
  
  # Add the second output
  output$total_registered <- renderValueBox({
    cat("=== RENDERING TOTAL REGISTERED ===\n")
    tryCatch({
      if (is.null(data())) {
        cat("Data is NULL for total_registered\n")
        return(valueBox(0, "Loading...", icon = icon("hourglass")))
      }
      
      cat("Checking for a1a column\n")
      if (!"a1a" %in% names(data()$jurisdiction)) {
        cat("Column a1a not found\n")
        return(valueBox(0, "No A1A Data", icon = icon("exclamation")))
      }
      
      total_reg <- sum(data()$jurisdiction$a1a, na.rm = TRUE)
      cat("Total registered calculated:", total_reg, "\n")
      
      valueBox(
        value = paste(round(total_reg / 1000000, 1), "M"),
        subtitle = "Total Registered Voters",
        icon = icon("users"),
        color = "green"
      )
    }, error = function(e) {
      cat("ERROR in total_registered:", e$message, "\n")
      valueBox("Error", "Check Console", icon = icon("exclamation"), color = "red")
    })
  })
  
  cat("=== TOTAL REGISTERED OUTPUT CREATED ===\n")
  
  # Add the third output
  output$national_turnout <- renderValueBox({
    cat("=== RENDERING NATIONAL TURNOUT ===\n")
    tryCatch({
      if (is.null(data())) {
        cat("Data is NULL for national_turnout\n")
        return(valueBox(0, "Loading...", icon = icon("hourglass")))
      }
      
      cat("Checking for national_summary\n")
      if (is.null(data()$national_summary)) {
        cat("National summary is NULL\n")
        return(valueBox(0, "No Summary", icon = icon("exclamation")))
      }
      
      nat_summary <- data()$national_summary
      cat("National summary columns:", names(nat_summary), "\n")
      
      if (!"national_turnout_rate" %in% names(nat_summary)) {
        cat("national_turnout_rate column not found\n")
        return(valueBox("N/A", "No Turnout Data", icon = icon("vote-yea"), color = "yellow"))
      }
      
      turnout_rate <- nat_summary$national_turnout_rate
      cat("National turnout rate:", turnout_rate, "\n")
      
      valueBox(
        value = paste0(turnout_rate, "%"),
        subtitle = "National Turnout Rate",
        icon = icon("vote-yea"),
        color = "yellow"
      )
    }, error = function(e) {
      cat("ERROR in national_turnout:", e$message, "\n")
      valueBox("Error", "Check Console", icon = icon("exclamation"), color = "red")
    })
  })
  
  cat("=== NATIONAL TURNOUT OUTPUT CREATED ===\n")
  
  # Add plots one by one
  output$state_turnout_plot <- renderPlotly({
    cat("=== RENDERING STATE TURNOUT PLOT ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$state_summary)) {
        cat("No state summary data\n")
        return(plotly_empty())
      }
      
      state_data <- data()$state_summary %>%
        filter(!is.na(state_turnout_rate), state_turnout_rate > 0) %>%
        arrange(desc(state_turnout_rate)) %>%
        head(20)
      
      cat("State data rows for plot:", nrow(state_data), "\n")
      
      if (nrow(state_data) == 0) return(plotly_empty())
      
      p <- ggplot(state_data, aes(x = reorder(state_abbr, state_turnout_rate), y = state_turnout_rate)) +
        geom_col(fill = "steelblue") +
        coord_flip() +
        labs(title = "Top 20 States by Turnout Rate",
             x = "State", y = "Turnout Rate (%)") +
        theme_minimal()
      
      ggplotly(p)
    }, error = function(e) {
      cat("ERROR in state_turnout_plot:", e$message, "\n")
      plotly_empty()
    })
  })
  
  cat("=== STATE TURNOUT PLOT CREATED ===\n")
  
  output$jurisdiction_size_plot <- renderPlotly({
    cat("=== RENDERING JURISDICTION SIZE PLOT ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$overview)) {
        cat("No overview data\n")
        return(plotly_empty())
      }
      
      size_data <- data()$overview %>%
        filter(!is.na(jurisdiction_size)) %>%
        count(jurisdiction_size)
      
      cat("Size data rows:", nrow(size_data), "\n")
      
      if (nrow(size_data) == 0) return(plotly_empty())
      
      p <- ggplot(size_data, aes(x = jurisdiction_size, y = n, fill = jurisdiction_size)) +
        geom_col() +
        labs(title = "Jurisdictions by Size",
             x = "Size Category", y = "Number of Jurisdictions") +
        theme_minimal() +
        theme(legend.position = "none",
              axis.text.x = element_text(angle = 45, hjust = 1))
      
      ggplotly(p)
    }, error = function(e) {
      cat("ERROR in jurisdiction_size_plot:", e$message, "\n")
      plotly_empty()
    })
  })
  
  cat("=== JURISDICTION SIZE PLOT CREATED ===\n")
  
  output$regional_comparison <- renderPlotly({
    cat("=== RENDERING REGIONAL COMPARISON ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$jurisdiction)) {
        cat("No jurisdiction data for regional comparison\n")
        return(plotly_empty())
      }
      
      regional_data <- data()$jurisdiction %>%
        filter(!is.na(region), !is.na(turnout_rate), !is.na(mail_return_rate)) %>%
        group_by(region) %>%
        summarise(
          avg_turnout = mean(turnout_rate, na.rm = TRUE),
          avg_mail_return = mean(mail_return_rate, na.rm = TRUE),
          jurisdictions = n(),
          .groups = "drop"
        ) %>%
        pivot_longer(cols = c(avg_turnout, avg_mail_return), 
                     names_to = "metric", values_to = "rate")
      
      cat("Regional data rows:", nrow(regional_data), "\n")
      
      if (nrow(regional_data) == 0) return(plotly_empty())
      
      p <- ggplot(regional_data, aes(x = region, y = rate, fill = metric)) +
        geom_col(position = "dodge") +
        labs(title = "Regional Averages",
             x = "Region", y = "Rate (%)") +
        theme_minimal() +
        scale_fill_discrete(name = "Metric", 
                            labels = c("Turnout Rate", "Mail Return Rate"))
      
      ggplotly(p)
    }, error = function(e) {
      cat("ERROR in regional_comparison:", e$message, "\n")
      plotly_empty()
    })
  })
  
  cat("=== REGIONAL COMPARISON CREATED ===\n")
  
  # Registration Tab Functionality
  observe({
    cat("=== SETTING UP REGISTRATION FILTERS ===\n")
    tryCatch({
      if (!is.null(data()) && !is.null(data()$registration)) {
        states <- sort(unique(data()$registration$state_abbr))
        states <- states[!is.na(states)]
        
        sizes <- sort(unique(data()$registration$jurisdiction_size))
        sizes <- sizes[!is.na(sizes)]
        
        cat("Registration states:", length(states), "\n")
        cat("Registration sizes:", length(sizes), "\n")
        
        updateSelectInput(session, "reg_state", choices = states)
        updateSelectInput(session, "reg_size", choices = sizes)
      }
    }, error = function(e) {
      cat("ERROR setting up registration filters:", e$message, "\n")
    })
  })
  
  output$reg_summary_table <- DT::renderDataTable({
    cat("=== RENDERING REGISTRATION SUMMARY TABLE ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$state_summary)) {
        cat("No state summary data for registration table\n")
        return(data.frame())
      }
      
      table_data <- data()$state_summary %>%
        select(state_abbr, jurisdictions, total_registered, total_active) %>%
        arrange(desc(total_registered)) %>%
        head(10)
      
      cat("Registration summary table rows:", nrow(table_data), "\n")
      return(table_data)
      
    }, error = function(e) {
      cat("ERROR in reg_summary_table:", e$message, "\n")
      return(data.frame())
    })
  }, options = list(pageLength = 10, scrollX = TRUE))
  
  # Mail Voting Tab Functionality
  output$mail_sent_total <- renderValueBox({
    cat("=== RENDERING MAIL SENT TOTAL ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$mail_voting)) {
        cat("No mail voting data\n")
        return(valueBox(0, "Loading...", icon = icon("hourglass")))
      }
      
      total_sent <- sum(data()$mail_voting$c1a, na.rm = TRUE)
      cat("Total mail sent:", total_sent, "\n")
      
      valueBox(
        value = paste(round(total_sent / 1000000, 1), "M"),
        subtitle = "Mail Ballots Sent",
        icon = icon("envelope"),
        color = "blue"
      )
    }, error = function(e) {
      cat("ERROR in mail_sent_total:", e$message, "\n")
      valueBox("Error", "Check Console", icon = icon("exclamation"), color = "red")
    })
  })
  
  output$mail_return_rate <- renderValueBox({
    cat("=== RENDERING MAIL RETURN RATE ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$national_summary)) {
        cat("No national summary for mail return rate\n")
        return(valueBox(0, "Loading...", icon = icon("hourglass")))
      }
      
      nat_summary <- data()$national_summary
      if (!"national_mail_return_rate" %in% names(nat_summary)) {
        cat("national_mail_return_rate column missing\n")
        return(valueBox("N/A", "No Data", icon = icon("reply"), color = "green"))
      }
      
      valueBox(
        value = paste0(round(nat_summary$national_mail_return_rate, 1), "%"),
        subtitle = "National Mail Return Rate",
        icon = icon("reply"),
        color = "green"
      )
    }, error = function(e) {
      cat("ERROR in mail_return_rate:", e$message, "\n")
      valueBox("Error", "Check Console", icon = icon("exclamation"), color = "red")
    })
  })
  
  output$mail_acceptance_rate <- renderValueBox({
    cat("=== RENDERING MAIL ACCEPTANCE RATE ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$mail_voting)) {
        cat("No mail voting data for acceptance rate\n")
        return(valueBox(0, "Loading...", icon = icon("hourglass")))
      }
      
      # Calculate acceptance rate from mail voting data
      total_returned <- sum(data()$mail_voting$c1b, na.rm = TRUE)
      total_counted <- sum(data()$mail_voting$c8a, na.rm = TRUE)
      
      acceptance_rate <- if (total_returned > 0) {
        round((total_counted / total_returned) * 100, 1)
      } else {
        0
      }
      
      cat("Mail acceptance rate calculated:", acceptance_rate, "%\n")
      
      valueBox(
        value = paste0(acceptance_rate, "%"),
        subtitle = "Mail Acceptance Rate",
        icon = icon("check"),
        color = "yellow"
      )
    }, error = function(e) {
      cat("ERROR in mail_acceptance_rate:", e$message, "\n")
      valueBox("Error", "Check Console", icon = icon("exclamation"), color = "red")
    })
  })
  
  # Data Explorer Tab
  output$data_explorer_table <- DT::renderDataTable({
    cat("=== RENDERING DATA EXPLORER TABLE ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$overview)) {
        cat("No overview data for explorer\n")
        return(data.frame())
      }
      
      explorer_data <- data()$overview %>%
        select(jurisdiction_name, state_abbr, jurisdiction_size, a1a, f1a, turnout_rate, mail_return_rate) %>%
        arrange(desc(f1a))
      
      cat("Data explorer rows:", nrow(explorer_data), "\n")
      return(explorer_data)
      
    }, error = function(e) {
      cat("ERROR in data_explorer_table:", e$message, "\n")
      return(data.frame())
    })
  }, options = list(pageLength = 25, scrollX = TRUE))
  
  cat("=== ADDITIONAL TABS FUNCTIONALITY ADDED ===\n")

  # ============================================================================
  # JURISDICTION PROFILE TAB - Complete Implementation
  # ============================================================================

  # Populate state dropdown for jurisdiction profile
  observe({
    cat("=== SETTING UP JURISDICTION PROFILE STATE FILTER ===\n")
    tryCatch({
      if (!is.null(data()) && !is.null(data()$jurisdiction)) {
        states <- data()$jurisdiction %>%
          select(state_abbr, state_full) %>%
          distinct() %>%
          arrange(state_abbr)

        state_choices <- setNames(states$state_abbr, paste0(states$state_abbr, " - ", states$state_full))

        cat("Profile states available:", length(state_choices), "\n")
        updateSelectInput(session, "profile_state", choices = c("Select a state" = "", state_choices))
      }
    }, error = function(e) {
      cat("ERROR setting up profile state filter:", e$message, "\n")
    })
  })

  # Update jurisdiction dropdown based on selected state
  observe({
    cat("=== UPDATING JURISDICTION DROPDOWN ===\n")
    tryCatch({
      req(input$profile_state)

      if (input$profile_state != "" && !is.null(data()) && !is.null(data()$jurisdiction)) {
        jurisdictions <- data()$jurisdiction %>%
          filter(state_abbr == input$profile_state) %>%
          arrange(jurisdiction_name) %>%
          select(fips_code, jurisdiction_name)

        jurisdiction_choices <- setNames(jurisdictions$fips_code, jurisdictions$jurisdiction_name)

        cat("Jurisdictions for", input$profile_state, ":", length(jurisdiction_choices), "\n")
        updateSelectInput(session, "profile_jurisdiction",
                         choices = c("Select a jurisdiction" = "", jurisdiction_choices))
      } else {
        updateSelectInput(session, "profile_jurisdiction", choices = c("Select a jurisdiction" = ""))
      }
    }, error = function(e) {
      cat("ERROR updating jurisdiction dropdown:", e$message, "\n")
    })
  })

  # Reactive expression for selected jurisdiction data
  selected_jurisdiction <- reactive({
    cat("=== GETTING SELECTED JURISDICTION DATA ===\n")
    req(input$profile_jurisdiction, input$profile_jurisdiction != "")

    tryCatch({
      if (is.null(data()) || is.null(data()$jurisdiction)) {
        cat("No jurisdiction data available\n")
        return(NULL)
      }

      jurisdiction_data <- data()$jurisdiction %>%
        filter(fips_code == input$profile_jurisdiction)

      if (nrow(jurisdiction_data) == 0) {
        cat("No data found for FIPS code:", input$profile_jurisdiction, "\n")
        return(NULL)
      }

      cat("Selected jurisdiction:", jurisdiction_data$jurisdiction_name[1], "\n")
      return(jurisdiction_data)

    }, error = function(e) {
      cat("ERROR getting jurisdiction data:", e$message, "\n")
      return(NULL)
    })
  })

  # Value boxes for jurisdiction profile
  output$jurisdiction_registered <- renderValueBox({
    cat("=== RENDERING JURISDICTION REGISTERED ===\n")
    tryCatch({
      juris <- selected_jurisdiction()
      req(juris)

      registered <- juris$a1a
      if (is.na(registered)) registered <- 0

      valueBox(
        value = format(registered, big.mark = ","),
        subtitle = "Total Registered Voters",
        icon = icon("users"),
        color = "blue"
      )
    }, error = function(e) {
      cat("ERROR in jurisdiction_registered:", e$message, "\n")
      valueBox("N/A", "Registered Voters", icon = icon("exclamation"), color = "red")
    })
  })

  output$jurisdiction_turnout <- renderValueBox({
    cat("=== RENDERING JURISDICTION TURNOUT ===\n")
    tryCatch({
      juris <- selected_jurisdiction()
      req(juris)

      # Calculate turnout rate
      turnout_rate <- if (!is.na(juris$turnout_rate)) {
        paste0(round(juris$turnout_rate, 1), "%")
      } else if (!is.na(juris$f1a) && !is.na(juris$a1a) && juris$a1a > 0) {
        paste0(round((juris$f1a / juris$a1a) * 100, 1), "%")
      } else {
        "N/A"
      }

      valueBox(
        value = turnout_rate,
        subtitle = "Turnout Rate",
        icon = icon("vote-yea"),
        color = "green"
      )
    }, error = function(e) {
      cat("ERROR in jurisdiction_turnout:", e$message, "\n")
      valueBox("N/A", "Turnout Rate", icon = icon("exclamation"), color = "red")
    })
  })

  output$jurisdiction_mail_rate <- renderValueBox({
    cat("=== RENDERING JURISDICTION MAIL RATE ===\n")
    tryCatch({
      juris <- selected_jurisdiction()
      req(juris)

      # Calculate mail return rate
      mail_rate <- if (!is.na(juris$mail_return_rate)) {
        paste0(round(juris$mail_return_rate, 1), "%")
      } else if (!is.na(juris$c1b) && !is.na(juris$c1a) && juris$c1a > 0) {
        paste0(round((juris$c1b / juris$c1a) * 100, 1), "%")
      } else {
        "N/A"
      }

      valueBox(
        value = mail_rate,
        subtitle = "Mail Return Rate",
        icon = icon("envelope"),
        color = "yellow"
      )
    }, error = function(e) {
      cat("ERROR in jurisdiction_mail_rate:", e$message, "\n")
      valueBox("N/A", "Mail Return Rate", icon = icon("exclamation"), color = "red")
    })
  })

  output$jurisdiction_size_category <- renderValueBox({
    cat("=== RENDERING JURISDICTION SIZE CATEGORY ===\n")
    tryCatch({
      juris <- selected_jurisdiction()
      req(juris)

      size_category <- if (!is.na(juris$jurisdiction_size)) {
        juris$jurisdiction_size
      } else {
        "Unknown"
      }

      valueBox(
        value = size_category,
        subtitle = "Jurisdiction Size",
        icon = icon("chart-bar"),
        color = "purple"
      )
    }, error = function(e) {
      cat("ERROR in jurisdiction_size_category:", e$message, "\n")
      valueBox("Unknown", "Jurisdiction Size", icon = icon("exclamation"), color = "red")
    })
  })

  # Demographic row – renders only if enhanced data columns exist
  output$jurisdiction_demographics_row <- renderUI({
    cat("=== RENDERING DEMOGRAPHICS ROW ===\n")
    tryCatch({
      juris <- selected_jurisdiction()
      req(juris)

      demo_cols <- c("population", "rucc_code", "rurality_category",
                     "median_household_income", "pct_bachelors_plus",
                     "median_age", "pct_65plus", "registration_rate")
      available  <- intersect(demo_cols, names(juris))

      if (length(available) == 0) {
        # Offer a gentle prompt rather than a blank row
        return(fluidRow(
          column(12,
            div(
              style = "background:#fff8e1;border-left:4px solid #f0ad4e;
                       padding:10px 15px;margin:0 15px 10px;border-radius:3px;",
              icon("info-circle"), " ",
              strong("Demographic data not yet loaded."),
              " Run ",
              code("demographic_prep.R"),
              " after setting your Census API key to add population,
               rurality, income, education and age context."
            )
          )
        ))
      }

      # Helper to pull a value safely
      val <- function(col, fmt = "number", suffix = "") {
        if (!col %in% names(juris) || is.na(juris[[col]])) return("N/A")
        v <- juris[[col]]
        switch(fmt,
          number  = paste0(format(round(as.numeric(v)), big.mark = ","), suffix),
          decimal = paste0(round(as.numeric(v), 1), suffix),
          as.character(v)
        )
      }

      boxes <- tagList()

      if ("population" %in% available)
        boxes <- tagList(boxes, valueBox(
          val("population"), "Total Population",
          icon("city"), color = "navy", width = 3))

      if ("rurality_category" %in% available)
        boxes <- tagList(boxes, valueBox(
          val("rurality_category", "text"),
          paste0("Rurality",
                 if ("rucc_code" %in% available && !is.na(juris$rucc_code))
                   paste0(" (RUCC ", juris$rucc_code, ")")
                 else ""),
          icon("tree"), color = "olive", width = 3))

      if ("median_household_income" %in% available)
        boxes <- tagList(boxes, valueBox(
          paste0("$", val("median_household_income", "number")),
          "Median Household Income",
          icon("dollar-sign"), color = "teal", width = 3))

      if ("pct_bachelors_plus" %in% available)
        boxes <- tagList(boxes, valueBox(
          val("pct_bachelors_plus", "decimal", "%"),
          "Bachelor's Degree or Higher",
          icon("graduation-cap"), color = "maroon", width = 3))

      if ("registration_rate" %in% available)
        boxes <- tagList(boxes, valueBox(
          val("registration_rate", "decimal", "%"),
          "Registration Rate (of Population)",
          icon("id-card"), color = "blue", width = 3))

      if ("median_age" %in% available)
        boxes <- tagList(boxes, valueBox(
          val("median_age", "decimal"),
          "Median Age",
          icon("birthday-cake"), color = "orange", width = 3))

      if ("pct_65plus" %in% available)
        boxes <- tagList(boxes, valueBox(
          val("pct_65plus", "decimal", "%"),
          "Population 65+",
          icon("user-plus"), color = "yellow", width = 3))

      fluidRow(boxes)

    }, error = function(e) {
      cat("ERROR in jurisdiction_demographics_row:", e$message, "\n")
      NULL
    })
  })

  # Registration details table
  output$jurisdiction_registration_table <- renderTable({
    cat("=== RENDERING JURISDICTION REGISTRATION TABLE ===\n")
    tryCatch({
      juris <- selected_jurisdiction()
      req(juris)

      data.frame(
        Metric = c("Total Registered", "Active Voters", "Inactive Voters",
                   "Online Registration", "Mail Registration", "DMV Registration"),
        Value = c(
          format(ifelse(is.na(juris$a1a), 0, juris$a1a), big.mark = ","),
          format(ifelse(is.na(juris$a1b), 0, juris$a1b), big.mark = ","),
          format(ifelse(is.na(juris$a1c), 0, juris$a1c), big.mark = ","),
          format(ifelse(is.na(juris$a4c), 0, juris$a4c), big.mark = ","),
          format(ifelse(is.na(juris$a4a), 0, juris$a4a), big.mark = ","),
          format(ifelse(is.na(juris$a4e), 0, juris$a4e), big.mark = ",")
        ),
        stringsAsFactors = FALSE
      )
    }, error = function(e) {
      cat("ERROR in jurisdiction_registration_table:", e$message, "\n")
      data.frame(Metric = "Error", Value = "Unable to load data")
    })
  }, striped = TRUE, hover = TRUE, width = "100%")

  # Voting methods breakdown chart
  output$jurisdiction_voting_methods <- renderPlotly({
    cat("=== RENDERING JURISDICTION VOTING METHODS ===\n")
    tryCatch({
      juris <- selected_jurisdiction()
      req(juris)

      # Create voting methods data
      methods_data <- data.frame(
        Method = c("In-Person on Election Day", "Mail/Absentee", "Early In-Person", "Provisional"),
        Count = c(
          ifelse(is.na(juris$f1b), 0, juris$f1b),
          ifelse(is.na(juris$f1c), 0, juris$f1c),
          ifelse(is.na(juris$f1d), 0, juris$f1d),
          ifelse(is.na(juris$e1a), 0, juris$e1a)
        )
      ) %>%
        filter(Count > 0)

      if (nrow(methods_data) == 0) {
        return(plotly_empty())
      }

      p <- ggplot(methods_data, aes(x = reorder(Method, Count), y = Count, fill = Method)) +
        geom_col() +
        coord_flip() +
        labs(title = "Voting Methods Breakdown", x = "", y = "Number of Votes") +
        theme_minimal() +
        theme(legend.position = "none") +
        scale_y_continuous(labels = scales::comma)

      ggplotly(p)
    }, error = function(e) {
      cat("ERROR in jurisdiction_voting_methods:", e$message, "\n")
      plotly_empty()
    })
  })

  # Mail voting performance table
  output$jurisdiction_mail_table <- renderTable({
    cat("=== RENDERING JURISDICTION MAIL TABLE ===\n")
    tryCatch({
      juris <- selected_jurisdiction()
      req(juris)

      mail_sent <- ifelse(is.na(juris$c1a), 0, juris$c1a)
      mail_returned <- ifelse(is.na(juris$c1b), 0, juris$c1b)
      mail_counted <- ifelse(is.na(juris$c8a), 0, juris$c8a)

      return_rate <- if (mail_sent > 0) paste0(round((mail_returned/mail_sent)*100, 1), "%") else "N/A"
      acceptance_rate <- if (mail_returned > 0) paste0(round((mail_counted/mail_returned)*100, 1), "%") else "N/A"

      data.frame(
        Metric = c("Ballots Sent", "Ballots Returned", "Ballots Counted",
                   "Return Rate", "Acceptance Rate"),
        Value = c(
          format(mail_sent, big.mark = ","),
          format(mail_returned, big.mark = ","),
          format(mail_counted, big.mark = ","),
          return_rate,
          acceptance_rate
        ),
        stringsAsFactors = FALSE
      )
    }, error = function(e) {
      cat("ERROR in jurisdiction_mail_table:", e$message, "\n")
      data.frame(Metric = "Error", Value = "Unable to load data")
    })
  }, striped = TRUE, hover = TRUE, width = "100%")

  # Provisional ballots table
  output$jurisdiction_provisional_table <- renderTable({
    cat("=== RENDERING JURISDICTION PROVISIONAL TABLE ===\n")
    tryCatch({
      juris <- selected_jurisdiction()
      req(juris)

      prov_cast <- ifelse(is.na(juris$e1a), 0, juris$e1a)
      prov_counted <- ifelse(is.na(juris$e1b), 0, juris$e1b)
      prov_rejected <- ifelse(is.na(juris$e1c), 0, juris$e1c)

      acceptance_rate <- if (prov_cast > 0) paste0(round((prov_counted/prov_cast)*100, 1), "%") else "N/A"

      data.frame(
        Metric = c("Provisional Cast", "Counted", "Rejected", "Acceptance Rate"),
        Value = c(
          format(prov_cast, big.mark = ","),
          format(prov_counted, big.mark = ","),
          format(prov_rejected, big.mark = ","),
          acceptance_rate
        ),
        stringsAsFactors = FALSE
      )
    }, error = function(e) {
      cat("ERROR in jurisdiction_provisional_table:", e$message, "\n")
      data.frame(Metric = "Error", Value = "Unable to load data")
    })
  }, striped = TRUE, hover = TRUE, width = "100%")

  # Complete jurisdiction data table
  output$jurisdiction_complete_data <- DT::renderDataTable({
    cat("=== RENDERING COMPLETE JURISDICTION DATA ===\n")
    tryCatch({
      juris <- selected_jurisdiction()
      req(juris)

      # Transpose the data for better viewing
      juris_t <- data.frame(
        Variable = names(juris),
        Value = as.character(t(juris)[,1]),
        stringsAsFactors = FALSE
      )

      return(juris_t)
    }, error = function(e) {
      cat("ERROR in jurisdiction_complete_data:", e$message, "\n")
      data.frame(Variable = "Error", Value = "Unable to load data")
    })
  }, options = list(pageLength = 25, scrollX = TRUE, scrollY = "300px"))

  # ============================================================================
  # SIMILAR JURISDICTIONS FUNCTIONALITY
  # ============================================================================

  # Reactive value to store similar jurisdictions
  similar_jurisdictions <- reactiveVal(NULL)
  similar_method <- reactiveVal(NULL)

  # Find similar jurisdictions by size
  observeEvent(input$find_similar_size, {
    cat("=== FINDING SIMILAR JURISDICTIONS BY SIZE ===\n")
    tryCatch({
      juris <- selected_jurisdiction()
      req(juris)

      if (is.null(data()) || is.null(data()$jurisdiction)) {
        cat("No jurisdiction data available\n")
        return()
      }

      target_registered <- juris$a1a
      if (is.na(target_registered) || target_registered == 0) {
        similar_jurisdictions(data.frame())
        similar_method("size_error")
        return()
      }

      cat("Target registered voters:", target_registered, "\n")

      # Find jurisdictions within 20% of target size
      lower_bound <- target_registered * 0.8
      upper_bound <- target_registered * 1.2

      similar <- data()$jurisdiction %>%
        filter(
          fips_code != juris$fips_code,  # Exclude current jurisdiction
          !is.na(a1a),
          a1a >= lower_bound,
          a1a <= upper_bound
        ) %>%
        mutate(
          size_difference = abs(a1a - target_registered),
          size_diff_pct = round((size_difference / target_registered) * 100, 1)
        ) %>%
        arrange(size_difference) %>%
        head(10) %>%
        select(fips_code, jurisdiction_name, state_abbr, a1a, size_diff_pct, turnout_rate, mail_return_rate)

      cat("Found", nrow(similar), "similar jurisdictions by size\n")

      similar_jurisdictions(similar)
      similar_method("size")

    }, error = function(e) {
      cat("ERROR finding similar jurisdictions by size:", e$message, "\n")
      similar_jurisdictions(data.frame())
      similar_method("error")
    })
  })

  # Find similar jurisdictions by demographics
  observeEvent(input$find_similar_demographics, {
    cat("=== FINDING SIMILAR JURISDICTIONS BY DEMOGRAPHICS ===\n")
    tryCatch({
      juris <- selected_jurisdiction()
      req(juris)

      if (is.null(data()) || is.null(data()$jurisdiction)) {
        cat("No jurisdiction data available\n")
        return()
      }

      target_region <- juris$region
      target_size_category <- juris$jurisdiction_size

      if (is.na(target_region) && is.na(target_size_category)) {
        similar_jurisdictions(data.frame())
        similar_method("demographics_error")
        return()
      }

      target_rucc         <- if ("rucc_code" %in% names(juris)) juris$rucc_code else NA
      target_rurality     <- if ("rurality_category" %in% names(juris)) juris$rurality_category else NA
      has_rucc            <- !is.na(target_rucc)

      cat("Target region:", target_region, "| Size:", target_size_category,
          "| RUCC:", ifelse(has_rucc, target_rucc, "N/A"), "\n")

      # Find jurisdictions in same region/size/RUCC category
      # RUCC is a stronger signal when available — score it higher
      similar <- data()$jurisdiction %>%
        filter(fips_code != juris$fips_code) %>%
        mutate(
          region_match   = ifelse(!is.na(region) & !is.na(target_region) &
                                  region == target_region, 1, 0),
          size_match     = ifelse(!is.na(jurisdiction_size) & !is.na(target_size_category) &
                                  jurisdiction_size == target_size_category, 1, 0),
          rucc_match     = if (has_rucc && "rucc_code" %in% names(.))
                             ifelse(!is.na(rucc_code) & rucc_code == target_rucc, 2, 0)
                           else 0,
          rurality_match = if (!is.na(target_rurality) && "rurality_category" %in% names(.))
                             ifelse(!is.na(rurality_category) & rurality_category == target_rurality, 1, 0)
                           else 0,
          match_score    = region_match + size_match + rucc_match + rurality_match
        ) %>%
        filter(match_score > 0) %>%
        arrange(desc(match_score), jurisdiction_name) %>%
        head(10) %>%
        select(fips_code, jurisdiction_name, state_abbr, region, jurisdiction_size,
               any_of("rurality_category"), any_of("rucc_code"),
               a1a, turnout_rate, match_score)

      cat("Found", nrow(similar), "similar jurisdictions by demographics\n")

      similar_jurisdictions(similar)
      similar_method("demographics")

    }, error = function(e) {
      cat("ERROR finding similar jurisdictions by demographics:", e$message, "\n")
      similar_jurisdictions(data.frame())
      similar_method("error")
    })
  })

  # Find similar jurisdictions by performance
  observeEvent(input$find_similar_performance, {
    cat("=== FINDING SIMILAR JURISDICTIONS BY PERFORMANCE ===\n")
    tryCatch({
      juris <- selected_jurisdiction()
      req(juris)

      if (is.null(data()) || is.null(data()$jurisdiction)) {
        cat("No jurisdiction data available\n")
        return()
      }

      target_turnout <- juris$turnout_rate
      target_mail_return <- juris$mail_return_rate

      if (is.na(target_turnout) && is.na(target_mail_return)) {
        similar_jurisdictions(data.frame())
        similar_method("performance_error")
        return()
      }

      cat("Target turnout:", target_turnout, "Target mail return:", target_mail_return, "\n")

      # Calculate performance similarity score
      similar <- data()$jurisdiction %>%
        filter(
          fips_code != juris$fips_code,
          !is.na(turnout_rate) | !is.na(mail_return_rate)
        ) %>%
        mutate(
          turnout_diff = ifelse(!is.na(turnout_rate) & !is.na(target_turnout),
                               abs(turnout_rate - target_turnout), NA),
          mail_diff = ifelse(!is.na(mail_return_rate) & !is.na(target_mail_return),
                            abs(mail_return_rate - target_mail_return), NA),
          # Combined performance score (lower is better)
          perf_score = ifelse(!is.na(turnout_diff) & !is.na(mail_diff),
                             (turnout_diff + mail_diff) / 2,
                             ifelse(!is.na(turnout_diff), turnout_diff, mail_diff))
        ) %>%
        filter(!is.na(perf_score)) %>%
        arrange(perf_score) %>%
        head(10) %>%
        select(fips_code, jurisdiction_name, state_abbr, turnout_rate, mail_return_rate,
               jurisdiction_size, a1a, perf_score)

      cat("Found", nrow(similar), "similar jurisdictions by performance\n")

      similar_jurisdictions(similar)
      similar_method("performance")

    }, error = function(e) {
      cat("ERROR finding similar jurisdictions by performance:", e$message, "\n")
      similar_jurisdictions(data.frame())
      similar_method("error")
    })
  })

  # Display similar jurisdictions
  output$similar_jurisdictions_display <- renderUI({
    cat("=== RENDERING SIMILAR JURISDICTIONS DISPLAY ===\n")

    method <- similar_method()
    similar <- similar_jurisdictions()

    if (is.null(method)) {
      return(div(
        style = "text-align: left; padding: 10px; font-size: 12px; color: #666;",
        p("Click a button above to find similar jurisdictions")
      ))
    }

    if (method == "error" || method == "size_error" ||
        method == "demographics_error" || method == "performance_error") {
      return(div(
        style = "text-align: left; padding: 10px; font-size: 12px; color: #d9534f;",
        p(strong("Unable to find similar jurisdictions")),
        p("Insufficient data for comparison")
      ))
    }

    if (is.null(similar) || nrow(similar) == 0) {
      return(div(
        style = "text-align: left; padding: 10px; font-size: 12px; color: #666;",
        p("No similar jurisdictions found")
      ))
    }

    # Create display based on method (with clickable links)
    if (method == "size") {
      jurisdiction_items <- lapply(1:nrow(similar), function(i) {
        fips <- similar$fips_code[i]
        state <- similar$state_abbr[i]
        tags$div(
          class = "similar-jurisdiction-item",
          style = "padding: 5px; border-bottom: 1px solid #eee;",
          onclick = sprintf("Shiny.setInputValue('clicked_similar_jurisdiction', {fips: '%s', state: '%s', random: Math.random()})",
                           fips, state),
          tags$strong(paste0(similar$jurisdiction_name[i], ", ", similar$state_abbr[i])),
          tags$br(),
          tags$small(
            paste0("Registered: ", format(similar$a1a[i], big.mark = ","),
                   " (", similar$size_diff_pct[i], "% diff)")
          )
        )
      })
    } else if (method == "demographics") {
      jurisdiction_items <- lapply(1:nrow(similar), function(i) {
        fips  <- similar$fips_code[i]
        state <- similar$state_abbr[i]
        rucc_label <- if ("rucc_code" %in% names(similar) && !is.na(similar$rucc_code[i]))
          paste0(" | RUCC ", similar$rucc_code[i]) else ""
        rurality_label <- if ("rurality_category" %in% names(similar) && !is.na(similar$rurality_category[i]))
          similar$rurality_category[i] else similar$region[i]
        tags$div(
          class = "similar-jurisdiction-item",
          style = "padding: 5px; border-bottom: 1px solid #eee;",
          onclick = sprintf("Shiny.setInputValue('clicked_similar_jurisdiction', {fips: '%s', state: '%s', random: Math.random()})",
                           fips, state),
          tags$strong(paste0(similar$jurisdiction_name[i], ", ", similar$state_abbr[i])),
          tags$br(),
          tags$small(paste0(rurality_label, rucc_label, " | ", similar$jurisdiction_size[i]))
        )
      })
    } else if (method == "performance") {
      jurisdiction_items <- lapply(1:nrow(similar), function(i) {
        fips <- similar$fips_code[i]
        state <- similar$state_abbr[i]
        tags$div(
          class = "similar-jurisdiction-item",
          style = "padding: 5px; border-bottom: 1px solid #eee;",
          onclick = sprintf("Shiny.setInputValue('clicked_similar_jurisdiction', {fips: '%s', state: '%s', random: Math.random()})",
                           fips, state),
          tags$strong(paste0(similar$jurisdiction_name[i], ", ", similar$state_abbr[i])),
          tags$br(),
          tags$small(
            paste0("Turnout: ", round(similar$turnout_rate[i], 1), "% | ",
                   "Mail Return: ", round(similar$mail_return_rate[i], 1), "%")
          )
        )
      })
    }

    return(div(
      style = "text-align: left; max-height: 180px; overflow-y: auto; font-size: 11px;",
      jurisdiction_items
    ))
  })

  # Handle clicks on similar jurisdictions
  observeEvent(input$clicked_similar_jurisdiction, {
    cat("=== SIMILAR JURISDICTION CLICKED ===\n")
    tryCatch({
      clicked_data <- input$clicked_similar_jurisdiction
      req(clicked_data)

      fips <- clicked_data$fips
      state <- clicked_data$state

      cat("Clicked FIPS:", fips, "State:", state, "\n")

      # Update the state dropdown
      updateSelectInput(session, "profile_state", selected = state)

      # Wait a moment for the jurisdiction dropdown to update, then select the jurisdiction
      shiny::invalidateLater(100, session)
      updateSelectInput(session, "profile_jurisdiction", selected = fips)

    }, error = function(e) {
      cat("ERROR handling similar jurisdiction click:", e$message, "\n")
    })
  })

  cat("=== JURISDICTION PROFILE TAB COMPLETE ===\n")

  # ============================================================================
  # End of Jurisdiction Profile Implementation
  # ============================================================================

  # ============================================================================
  # INTERACTIVE MAP FUNCTIONALITY
  # ============================================================================

  # Load county GeoJSON once at startup
  counties_geo <- reactive({
    cat("=== LOADING COUNTY GEOJSON ===\n")
    tryCatch({
      geo_path <- "raw_data/counties.geojson"
      if (!file.exists(geo_path)) {
        cat("GeoJSON not found at:", geo_path, "\n")
        return(NULL)
      }
      geo <- sf::st_read(geo_path, quiet = TRUE)
      cat("GeoJSON loaded:", nrow(geo), "counties\n")
      return(geo)
    }, error = function(e) {
      cat("ERROR loading GeoJSON:", e$message, "\n")
      return(NULL)
    })
  })

  # Helper: build joined sf object for a given metric
  build_map_data <- function(metric) {
    geo  <- counties_geo()
    juris <- data()$jurisdiction
    if (is.null(geo) || is.null(juris)) return(NULL)

    juris_slim <- juris %>%
      mutate(fips_5 = substr(fips_code, 1, 5)) %>%
      select(fips_5, fips_code, jurisdiction_name, state_abbr,
             a1a, turnout_rate, mail_return_rate, jurisdiction_size,
             any_of("rucc_code"), any_of("population")) %>%
      group_by(fips_5) %>%
      slice(1) %>%
      ungroup()

    geo %>% left_join(juris_slim, by = c("id" = "fips_5"))
  }

  # Map metric label helper
  metric_label <- function(metric) {
    switch(metric,
      turnout_rate      = "Turnout Rate (%)",
      mail_return_rate  = "Mail Return Rate (%)",
      registration_rate = "Registration Rate (%)",
      jurisdiction_size = "Jurisdiction Size",
      metric
    )
  }

  # Render the initial map
  output$jurisdiction_map <- renderLeaflet({
    cat("=== RENDERING JURISDICTION MAP ===\n")
    tryCatch({
      leaflet() %>%
        addProviderTiles(providers$CartoDB.Positron) %>%
        setView(lng = -98.58, lat = 39.83, zoom = 4)
    }, error = function(e) {
      cat("ERROR creating base map:", e$message, "\n")
      leaflet() %>% addTiles()
    })
  })

  # Update map polygons whenever metric or data changes
  observe({
    cat("=== UPDATING MAP POLYGONS ===\n")
    tryCatch({
      req(input$map_metric, data()$jurisdiction, counties_geo())

      metric  <- input$map_metric
      geo_df  <- build_map_data(metric)
      if (is.null(geo_df)) return()

      vals <- geo_df[[metric]]

      if (metric == "jurisdiction_size") {
        size_levels <- c("Very Small", "Small", "Medium", "Large", "Very Large")
        geo_df$size_ordered <- factor(geo_df$jurisdiction_size, levels = size_levels)
        pal <- colorFactor(
          palette = c("#d0efff","#7ecfff","#f5a623","#e05c2c","#cc092f"),
          domain = size_levels, na.color = "#e0e0e0"
        )
        fill_color <- ~pal(size_ordered)
        legend_vals <- ~size_ordered
      } else {
        pal <- colorNumeric(
          palette = c("#fff7ec","#fee8c8","#fdd49e","#fdbb84",
                      "#fc8d59","#ef6548","#d7301f","#b30000","#7f0000"),
          domain = vals, na.color = "#e0e0e0"
        )
        fill_color <- pal(vals)
        legend_vals <- vals
      }

      labels <- sprintf(
        "<strong>%s, %s</strong><br/>%s: %s<br/><small>Click to view full profile</small>",
        ifelse(is.na(geo_df$jurisdiction_name), geo_df$NAME, geo_df$jurisdiction_name),
        ifelse(is.na(geo_df$state_abbr),        "",          geo_df$state_abbr),
        metric_label(metric),
        ifelse(is.na(vals), "N/A",
               ifelse(metric == "jurisdiction_size",
                      as.character(vals),
                      paste0(round(as.numeric(vals), 1),
                             ifelse(grepl("rate", metric), "%", ""))))
      )

      leafletProxy("jurisdiction_map", data = geo_df) %>%
        clearShapes() %>%
        clearControls() %>%
        addPolygons(
          fillColor   = fill_color,
          fillOpacity = 0.75,
          color       = "#555",
          weight      = 0.4,
          popup       = labels,
          layerId     = ~id,
          highlightOptions = highlightOptions(
            weight = 2, color = "#cc092f",
            fillOpacity = 0.95, bringToFront = TRUE
          )
        ) %>%
        addLegend(
          position  = "bottomright",
          pal       = pal,
          values    = legend_vals,
          title     = metric_label(metric),
          opacity   = 0.8
        )

      cat("Map updated for metric:", metric, "\n")
    }, error = function(e) {
      cat("ERROR updating map polygons:", e$message, "\n")
    })
  })

  # Handle county click → navigate to Jurisdiction Profile tab
  observeEvent(input$jurisdiction_map_shape_click, {
    cat("=== MAP COUNTY CLICKED ===\n")
    tryCatch({
      click  <- input$jurisdiction_map_shape_click
      req(click$id)

      fips_5 <- click$id
      cat("Clicked FIPS:", fips_5, "\n")

      match <- data()$jurisdiction %>%
        filter(substr(fips_code, 1, 5) == fips_5) %>%
        slice(1)

      if (nrow(match) == 0) {
        cat("No jurisdiction found for FIPS:", fips_5, "\n")
        return()
      }

      cat("Navigating to:", match$jurisdiction_name, match$state_abbr, "\n")

      # Switch to Jurisdiction Profile tab
      updateTabItems(session, "tabs", "jurisdiction_profile")

      # Update state then jurisdiction dropdowns
      updateSelectInput(session, "profile_state",        selected = match$state_abbr)
      updateSelectInput(session, "profile_jurisdiction", selected = match$fips_code)

    }, error = function(e) {
      cat("ERROR handling map click:", e$message, "\n")
    })
  })

  cat("=== MAP FUNCTIONALITY COMPLETE ===\n")

  # ============================================================================
  # End of Map Implementation
  # ============================================================================

  # Placeholder plots with basic functionality
  output$registration_methods_plot <- renderPlotly({
    tryCatch({
      if (is.null(data()) || is.null(data()$registration)) return(plotly_empty())
      
      # Simple registration methods plot
      reg_data <- data()$registration %>%
        filter(!is.na(a4a), !is.na(a4c), !is.na(a4e)) %>%
        summarise(
          Mail = sum(a4a, na.rm = TRUE),
          Online = sum(a4c, na.rm = TRUE),
          DMV = sum(a4e, na.rm = TRUE)
        ) %>%
        pivot_longer(everything(), names_to = "Method", values_to = "Count")
      
      p <- ggplot(reg_data, aes(x = Method, y = Count, fill = Method)) +
        geom_col() +
        labs(title = "Registration Methods", y = "Total Registrations") +
        theme_minimal() +
        theme(legend.position = "none") +
        scale_y_continuous(labels = scales::comma)
      
      ggplotly(p)
    }, error = function(e) {
      plotly_empty()
    })
  })
  
  output$turnout_distribution <- renderPlotly({
    tryCatch({
      if (is.null(data()) || is.null(data()$overview)) return(plotly_empty())
      
      turnout_data <- data()$overview %>%
        filter(!is.na(turnout_rate), turnout_rate > 0, turnout_rate <= 100)
      
      p <- ggplot(turnout_data, aes(x = turnout_rate)) +
        geom_histogram(binwidth = 5, fill = "steelblue", alpha = 0.7) +
        labs(title = "Distribution of Turnout Rates",
             x = "Turnout Rate (%)", y = "Number of Jurisdictions") +
        theme_minimal()
      
      ggplotly(p)
    }, error = function(e) {
      plotly_empty()
    })
  })
  
  output$voting_methods_plot <- renderPlotly({
    tryCatch({
      if (is.null(data()) || is.null(data()$overview)) return(plotly_empty())
      
      # Aggregate voting methods
      voting_data <- data()$overview %>%
        filter(!is.na(polling_place_pct), !is.na(mail_vote_pct)) %>%
        summarise(
          `Polling Place` = mean(polling_place_pct, na.rm = TRUE),
          `Mail Voting` = mean(mail_vote_pct, na.rm = TRUE),
          `Early Voting` = mean(early_vote_pct, na.rm = TRUE),
          `Provisional` = mean(provisional_pct, na.rm = TRUE)
        ) %>%
        pivot_longer(everything(), names_to = "Method", values_to = "Percentage")
      
      p <- ggplot(voting_data, aes(x = Method, y = Percentage, fill = Method)) +
        geom_col() +
        labs(title = "Average Voting Method Usage",
             y = "Average Percentage") +
        theme_minimal() +
        theme(legend.position = "none",
              axis.text.x = element_text(angle = 45, hjust = 1))
      
      ggplotly(p)
    }, error = function(e) {
      plotly_empty()
    })
  })
  
  # ============================================================================
  # COMPLETE ALL REMAINING VISUALIZATIONS
  # ============================================================================

  # 1. Active vs Inactive Registrations Plot (Registration Tab)
  output$active_inactive_plot <- renderPlotly({
    cat("=== RENDERING ACTIVE INACTIVE PLOT ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$state_summary)) return(plotly_empty())

      plot_data <- data()$state_summary %>%
        filter(!is.na(total_active), !is.na(total_registered)) %>%
        mutate(
          total_inactive = total_registered - total_active,
          active_pct = round((total_active / total_registered) * 100, 1)
        ) %>%
        arrange(desc(active_pct)) %>%
        head(20)

      if (nrow(plot_data) == 0) return(plotly_empty())

      p <- plot_ly(plot_data, x = ~state_abbr, y = ~total_active, type = 'bar',
                   name = 'Active', marker = list(color = '#5cb85c')) %>%
        add_trace(y = ~total_inactive, name = 'Inactive',
                 marker = list(color = '#d9534f')) %>%
        layout(
          title = "Active vs Inactive Registrations by State (Top 20)",
          xaxis = list(title = "State"),
          yaxis = list(title = "Number of Voters"),
          barmode = 'stack',
          showlegend = TRUE
        )

      cat("Active/Inactive plot created with", nrow(plot_data), "states\n")
      return(p)

    }, error = function(e) {
      cat("ERROR in active_inactive_plot:", e$message, "\n")
      plotly_empty()
    })
  })

  # 2. Turnout vs Registration Scatterplot (Turnout Tab)
  output$turnout_scatter <- renderPlotly({
    cat("=== RENDERING TURNOUT SCATTER ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$overview)) return(plotly_empty())

      scatter_data <- data()$overview %>%
        filter(!is.na(a1a), !is.na(f1a), !is.na(turnout_rate),
               a1a > 0, f1a > 0, turnout_rate > 0, turnout_rate <= 100) %>%
        mutate(
          size_log = log10(a1a),
          hover_text = paste0(jurisdiction_name, ", ", state_abbr,
                            "\nRegistered: ", format(a1a, big.mark = ","),
                            "\nTurnout: ", format(f1a, big.mark = ","),
                            "\nRate: ", round(turnout_rate, 1), "%")
        )

      if (nrow(scatter_data) == 0) return(plotly_empty())

      p <- plot_ly(scatter_data, x = ~a1a, y = ~f1a,
                   type = 'scatter', mode = 'markers',
                   marker = list(size = 5, opacity = 0.6,
                               color = ~turnout_rate,
                               colorscale = 'Viridis',
                               showscale = TRUE,
                               colorbar = list(title = "Turnout Rate (%)")),
                   text = ~hover_text, hoverinfo = 'text') %>%
        layout(
          title = "Turnout vs Registered Voters",
          xaxis = list(title = "Registered Voters", type = "log"),
          yaxis = list(title = "Total Votes Cast", type = "log")
        )

      cat("Turnout scatter created with", nrow(scatter_data), "jurisdictions\n")
      return(p)

    }, error = function(e) {
      cat("ERROR in turnout_scatter:", e$message, "\n")
      plotly_empty()
    })
  })

  # 3. Mail Return Rates by State (Mail Voting Tab)
  output$mail_return_by_state <- renderPlotly({
    cat("=== RENDERING MAIL RETURN BY STATE ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$state_summary)) return(plotly_empty())

      mail_data <- data()$state_summary %>%
        filter(!is.na(state_mail_return_rate), state_mail_return_rate > 0) %>%
        arrange(desc(state_mail_return_rate)) %>%
        head(25)

      if (nrow(mail_data) == 0) return(plotly_empty())

      p <- plot_ly(mail_data, x = ~reorder(state_abbr, state_mail_return_rate),
                   y = ~state_mail_return_rate, type = 'bar',
                   marker = list(color = ~state_mail_return_rate,
                               colorscale = 'Blues',
                               showscale = FALSE)) %>%
        layout(
          title = "Mail Ballot Return Rates by State (Top 25)",
          xaxis = list(title = "State"),
          yaxis = list(title = "Return Rate (%)")
        )

      cat("Mail return by state plot created with", nrow(mail_data), "states\n")
      return(p)

    }, error = function(e) {
      cat("ERROR in mail_return_by_state:", e$message, "\n")
      plotly_empty()
    })
  })

  # 4. Mail Voting Statistics Table (Mail Voting Tab)
  output$mail_stats_table <- DT::renderDataTable({
    cat("=== RENDERING MAIL STATS TABLE ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$mail_voting)) {
        cat("No mail voting data\n")
        return(data.frame())
      }

      mail_summary <- data()$mail_voting %>%
        filter(!is.na(state_abbr)) %>%
        group_by(state_abbr) %>%
        summarise(
          Total_Sent = sum(c1a, na.rm = TRUE),
          Total_Returned = sum(c1b, na.rm = TRUE),
          Return_Rate = round((Total_Returned / Total_Sent) * 100, 1),
          Jurisdictions = n(),
          .groups = "drop"
        ) %>%
        filter(Total_Sent > 0) %>%
        arrange(desc(Return_Rate)) %>%
        mutate(
          Total_Sent = format(Total_Sent, big.mark = ","),
          Total_Returned = format(Total_Returned, big.mark = ",")
        )

      cat("Mail stats table created with", nrow(mail_summary), "states\n")
      return(mail_summary)

    }, error = function(e) {
      cat("ERROR in mail_stats_table:", e$message, "\n")
      data.frame()
    })
  }, options = list(pageLength = 10, scrollX = TRUE))

  # 5. Provisional Ballot Outcomes (Provisional Tab)
  output$provisional_outcomes <- renderPlotly({
    cat("=== RENDERING PROVISIONAL OUTCOMES ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$provisional)) return(plotly_empty())

      prov_data <- data()$provisional %>%
        filter(!is.na(e1a), e1a > 0) %>%
        summarise(
          Counted = sum(e1b, na.rm = TRUE),
          Rejected = sum(e1c, na.rm = TRUE),
          Other = sum(e1d, na.rm = TRUE)
        ) %>%
        pivot_longer(everything(), names_to = "Outcome", values_to = "Count") %>%
        filter(Count > 0)

      if (nrow(prov_data) == 0) return(plotly_empty())

      p <- plot_ly(prov_data, labels = ~Outcome, values = ~Count, type = 'pie',
                   marker = list(colors = c('#5cb85c', '#d9534f', '#f0ad4e'))) %>%
        layout(title = "National Provisional Ballot Outcomes")

      cat("Provisional outcomes created\n")
      return(p)

    }, error = function(e) {
      cat("ERROR in provisional_outcomes:", e$message, "\n")
      plotly_empty()
    })
  })

  # 6. Provisional by State (Provisional Tab)
  output$provisional_by_state <- renderPlotly({
    cat("=== RENDERING PROVISIONAL BY STATE ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$provisional)) return(plotly_empty())

      prov_state <- data()$provisional %>%
        filter(!is.na(state_abbr), !is.na(e1a), !is.na(e1b)) %>%
        group_by(state_abbr) %>%
        summarise(
          Total_Cast = sum(e1a, na.rm = TRUE),
          Total_Counted = sum(e1b, na.rm = TRUE),
          Acceptance_Rate = round((Total_Counted / Total_Cast) * 100, 1),
          .groups = "drop"
        ) %>%
        filter(Total_Cast >= 100) %>%
        arrange(desc(Acceptance_Rate)) %>%
        head(20)

      if (nrow(prov_state) == 0) return(plotly_empty())

      p <- plot_ly(prov_state, x = ~reorder(state_abbr, Acceptance_Rate),
                   y = ~Acceptance_Rate, type = 'bar',
                   marker = list(color = ~Acceptance_Rate,
                               colorscale = 'Greens',
                               showscale = FALSE)) %>%
        layout(
          title = "Provisional Ballot Acceptance Rates by State (Top 20)",
          xaxis = list(title = "State"),
          yaxis = list(title = "Acceptance Rate (%)")
        )

      cat("Provisional by state created with", nrow(prov_state), "states\n")
      return(p)

    }, error = function(e) {
      cat("ERROR in provisional_by_state:", e$message, "\n")
      plotly_empty()
    })
  })

  # 7. Poll Worker Ratios (Polling Operations Tab)
  output$poll_worker_ratio <- renderPlotly({
    cat("=== RENDERING POLL WORKER RATIO ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$polling)) return(plotly_empty())

      worker_data <- data()$polling %>%
        filter(!is.na(d3a), !is.na(f1a), d3a > 0, f1a > 0) %>%
        mutate(
          voters_per_worker = round(f1a / d3a, 1)
        ) %>%
        filter(voters_per_worker > 0, voters_per_worker < 1000) %>%
        select(jurisdiction_name, state_abbr, voters_per_worker, d3a, f1a) %>%
        arrange(voters_per_worker) %>%
        head(30)

      if (nrow(worker_data) == 0) return(plotly_empty())

      p <- ggplot(worker_data, aes(x = reorder(paste0(jurisdiction_name, ", ", state_abbr),
                                               voters_per_worker),
                                   y = voters_per_worker)) +
        geom_col(fill = "steelblue") +
        coord_flip() +
        labs(title = "Voters per Poll Worker (Top 30 Efficient)",
             x = "", y = "Voters per Worker") +
        theme_minimal() +
        theme(axis.text.y = element_text(size = 7))

      cat("Poll worker ratio created with", nrow(worker_data), "jurisdictions\n")
      ggplotly(p)

    }, error = function(e) {
      cat("ERROR in poll_worker_ratio:", e$message, "\n")
      plotly_empty()
    })
  })

  # 8. Polling Places per Jurisdiction (Polling Operations Tab)
  output$polling_places_plot <- renderPlotly({
    cat("=== RENDERING POLLING PLACES PLOT ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$polling)) return(plotly_empty())

      places_data <- data()$polling %>%
        filter(!is.na(d1a), d1a > 0) %>%
        arrange(desc(d1a)) %>%
        head(25) %>%
        mutate(label = paste0(jurisdiction_name, ", ", state_abbr))

      if (nrow(places_data) == 0) return(plotly_empty())

      p <- plot_ly(places_data, x = ~reorder(label, d1a), y = ~d1a,
                   type = 'bar', marker = list(color = 'rgb(158,202,225)')) %>%
        layout(
          title = "Number of Polling Places (Top 25 Jurisdictions)",
          xaxis = list(title = ""),
          yaxis = list(title = "Number of Polling Places"),
          margin = list(l = 150)
        ) %>%
        layout(xaxis = list(tickangle = -45))

      cat("Polling places plot created with", nrow(places_data), "jurisdictions\n")
      return(p)

    }, error = function(e) {
      cat("ERROR in polling_places_plot:", e$message, "\n")
      plotly_empty()
    })
  })

  # 9. UOCAVA Return Rates (UOCAVA Tab)
  output$uocava_return_rates <- renderPlotly({
    cat("=== RENDERING UOCAVA RETURN RATES ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$uocava)) return(plotly_empty())

      uocava_data <- data()$uocava %>%
        filter(!is.na(b1a), !is.na(b1b), b1a > 0) %>%
        mutate(
          return_rate = round((b1b / b1a) * 100, 1)
        ) %>%
        filter(return_rate > 0, return_rate <= 100) %>%
        arrange(desc(return_rate)) %>%
        head(30) %>%
        mutate(label = paste0(jurisdiction_name, ", ", state_abbr))

      if (nrow(uocava_data) == 0) return(plotly_empty())

      p <- plot_ly(uocava_data, x = ~reorder(label, return_rate),
                   y = ~return_rate, type = 'bar',
                   marker = list(color = ~return_rate,
                               colorscale = 'Oranges',
                               showscale = FALSE)) %>%
        layout(
          title = "UOCAVA Ballot Return Rates (Top 30 Jurisdictions)",
          xaxis = list(title = "", tickangle = -45),
          yaxis = list(title = "Return Rate (%)"),
          margin = list(b = 120)
        )

      cat("UOCAVA return rates created with", nrow(uocava_data), "jurisdictions\n")
      return(p)

    }, error = function(e) {
      cat("ERROR in uocava_return_rates:", e$message, "\n")
      plotly_empty()
    })
  })

  # 10. UOCAVA by State (UOCAVA Tab)
  output$uocava_by_state <- renderPlotly({
    cat("=== RENDERING UOCAVA BY STATE ===\n")
    tryCatch({
      if (is.null(data()) || is.null(data()$uocava)) return(plotly_empty())

      uocava_state <- data()$uocava %>%
        filter(!is.na(state_abbr)) %>%
        group_by(state_abbr) %>%
        summarise(
          Total_Sent = sum(b1a, na.rm = TRUE),
          Total_Returned = sum(b1b, na.rm = TRUE),
          Return_Rate = if_else(Total_Sent > 0,
                               round((Total_Returned / Total_Sent) * 100, 1),
                               NA_real_),
          .groups = "drop"
        ) %>%
        filter(!is.na(Return_Rate), Total_Sent >= 50) %>%
        arrange(desc(Return_Rate)) %>%
        head(25)

      if (nrow(uocava_state) == 0) return(plotly_empty())

      p <- plot_ly(uocava_state, x = ~reorder(state_abbr, Return_Rate),
                   y = ~Return_Rate, type = 'bar',
                   marker = list(color = 'rgb(255,127,14)')) %>%
        layout(
          title = "UOCAVA Return Rates by State (Top 25)",
          xaxis = list(title = "State"),
          yaxis = list(title = "Return Rate (%)")
        )

      cat("UOCAVA by state created with", nrow(uocava_state), "states\n")
      return(p)

    }, error = function(e) {
      cat("ERROR in uocava_by_state:", e$message, "\n")
      plotly_empty()
    })
  })

  cat("=== ALL VISUALIZATIONS COMPLETED ===\n")
  
  cat("=== ALL BASIC OUTPUTS CREATED ===\n")
  
  # Comment out everything else for now
  # We'll add them back one by one
  
  cat("=== SERVER SETUP COMPLETE ===\n")
}

# Helper function for empty plots
plotly_empty <- function() {
  plotly::plot_ly() %>%
    plotly::add_annotations(
      text = "No data available",
      x = 0.5, y = 0.5,
      xref = "paper", yref = "paper",
      showarrow = FALSE
    )
}

# Run the application
shinyApp(ui = ui, server = server, options = list(launch.browser = TRUE))
