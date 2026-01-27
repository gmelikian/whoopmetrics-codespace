# Enhanced Whoop Metrics Dashboard
# Author: Claude Code
# Version: 1.1.0
# Features: Performance optimization, caching, export, dark mode, correlation analysis

# Load required libraries
library(shiny)
library(shinydashboard)
library(ggplot2)
library(plotly)
library(dplyr)
library(quantreg)
library(tidyverse)
library(zoo)
library(lubridate)
library(shinycssloaders)
library(shinyWidgets)
library(promises)
library(future)
library(DT)
library(corrplot)
library(yaml)
library(DBI)
library(RPostgres)

# ------------------------------------------------------------------------------
# PostgreSQL Database Configuration
# ------------------------------------------------------------------------------
DB_CONFIG <- list(
  host = "192.168.1.194",
  dbname = "whoop_data_shiny",
  user = "gmelikian",
  password = "6Radio12",
  port = 5432
)

#' Get a connection to the PostgreSQL database
get_db_connection <- function(config = DB_CONFIG) {
  tryCatch({
    conn <- dbConnect(
      RPostgres::Postgres(),
      host = config$host,
      dbname = config$dbname,
      user = config$user,
      password = config$password,
      port = config$port
    )
    return(conn)
  }, error = function(e) {
    cat("Database connection failed:", e$message, "\n")
    return(NULL)
  })
}

#' Read data from PostgreSQL table
read_from_db <- function(table_name) {
  conn <- get_db_connection()
  if (is.null(conn)) {
    return(tibble())
  }

  on.exit(dbDisconnect(conn))

  tryCatch({
    if (!dbExistsTable(conn, table_name)) {
      return(tibble())
    }
    result <- dbReadTable(conn, table_name)
    return(as_tibble(result))
  }, error = function(e) {
    cat("Error reading from database:", e$message, "\n")
    return(tibble())
  })
}

# Load enhanced modules and configuration
source("config_loader.R")
source("modules_enhanced.R")

# Load configuration
config <- load_config()
setup_logging(config)

# Set up future for async operations
if (config$features$enable_async_loading) {
  plan(multisession)
}

# Enhanced package installation function
ensure_packages <- function(pkgs) {
  missing_pkgs <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
  if (length(missing_pkgs) > 0) {
    cat("Installing missing packages:", paste(missing_pkgs, collapse = ", "), "\n")
    install.packages(missing_pkgs)
  }
  invisible(sapply(pkgs, library, character.only = TRUE))
}

required_packages <- c(
  "shiny", "shinydashboard", "ggplot2", "plotly", "dplyr", "quantreg",
  "tidyverse", "lubridate", "zoo", "shinycssloaders", "shinyWidgets",
  "promises", "future", "DT", "corrplot", "yaml", "DBI", "RPostgres"
)
ensure_packages(required_packages)

# Cache disabled
# init_cache()

# Enhanced data loading from PostgreSQL with file fallback
load_data_safely <- function() {
  tryCatch({
    cat("Loading data from PostgreSQL...\n")

    baseline_date <- as.Date(config$data$baseline_date)
    data_dir <- config$data$data_directory

    # Helper function to standardize column names (handle db lowercase)
    standardize_columns <- function(df) {
      if (nrow(df) == 0) return(df)
      # Database stores lowercase, ensure we have expected column names
      names(df) <- tolower(names(df))
      # Remove duplicate columns (keep first occurrence)
      df <- df[, !duplicated(names(df))]
      df
    }

    # Load recovery data from database first, fallback to file
    indat <- read_from_db("stg_recovery")
    if (nrow(indat) == 0) {
      cat("  Database empty, trying local file for recovery...\n")
      recovery_file <- file.path(data_dir, config$files$recovery)
      if (file.exists(recovery_file)) {
        indat <- read_rds(recovery_file)
      }
    }
    indat <- standardize_columns(indat)

    if (nrow(indat) > 0) {
      indat <- indat %>%
        mutate(
          decoupling = lnhrv / resting_heart_rate,
          days_since = as.numeric(as.Date(date) - baseline_date),
          Period = if_else(as.Date(date) < baseline_date, "Before", "After")
        )
    }

    # Load cycles data
    in_cycles <- read_from_db("stg_cycles")
    if (nrow(in_cycles) == 0) {
      cat("  Database empty, trying local file for cycles...\n")
      cycles_file <- file.path(data_dir, config$files$cycles)
      if (file.exists(cycles_file)) {
        in_cycles <- read_rds(cycles_file)
      }
    }
    in_cycles <- standardize_columns(in_cycles)

    if (nrow(in_cycles) > 0) {
      in_cycles <- in_cycles %>%
        mutate(
          days_since = as.numeric(as.Date(date) - baseline_date),
          Period = if_else(as.Date(date) < baseline_date, "Before", "After")
        )
    }

    # Load sleep data
    sleep_df <- read_from_db("stg_sleep")
    if (nrow(sleep_df) == 0) {
      cat("  Database empty, trying local file for sleep...\n")
      sleep_file <- file.path(data_dir, config$files$sleep)
      if (file.exists(sleep_file)) {
        sleep_df <- read_rds(sleep_file)
      }
    }
    sleep_df <- standardize_columns(sleep_df)

    if (nrow(sleep_df) > 0) {
      sleep_df <- sleep_df %>%
        mutate(
          days_since = as.numeric(as.Date(date) - baseline_date),
          Period = if_else(as.Date(date) < baseline_date, "Before", "After")
        ) %>%
        arrange(date)

      # Add rolling metrics if columns exist
      if ("respiratory_rate" %in% names(sleep_df)) {
        sleep_df <- sleep_df %>%
          mutate(resp_roll = rollapply(respiratory_rate, width = config$analytics$rolling_window_days,
                                       FUN = median, fill = NA, align = "right", na.rm = TRUE))
      }
      if ("sleep_efficiency_percentage" %in% names(sleep_df)) {
        sleep_df <- sleep_df %>%
          mutate(efficiency_roll = rollapply(sleep_efficiency_percentage, width = config$analytics$rolling_window_days,
                                             FUN = median, fill = NA, align = "right", na.rm = TRUE))
      }
      if ("sleep_performance_percentage" %in% names(sleep_df)) {
        sleep_df <- sleep_df %>%
          mutate(performance_roll = rollapply(sleep_performance_percentage, width = config$analytics$rolling_window_days,
                                              FUN = median, fill = NA, align = "right", na.rm = TRUE))
      }
    }

    # Load workout data
    workout_df <- read_from_db("stg_workouts")
    if (nrow(workout_df) == 0) {
      cat("  Database empty, trying local file for workouts...\n")
      workout_file <- file.path(data_dir, config$files$workouts)
      if (file.exists(workout_file)) {
        workout_df <- read_rds(workout_file)
      }
    }
    workout_df <- standardize_columns(workout_df)

    if (nrow(workout_df) > 0) {
      workout_df <- workout_df %>%
        mutate(
          days_since = as.numeric(as.Date(date) - baseline_date),
          Period = if_else(as.Date(date) < baseline_date, "Before", "After")
        ) %>%
        arrange(date)

      # Add rolling metrics if columns exist
      if ("strain" %in% names(workout_df)) {
        workout_df <- workout_df %>%
          mutate(strain_roll = rollapply(strain, width = config$analytics$rolling_window_days,
                                         FUN = median, fill = NA, align = "right", na.rm = TRUE))
      }
      if ("average_heart_rate" %in% names(workout_df)) {
        workout_df <- workout_df %>%
          mutate(avg_hr_roll = rollapply(average_heart_rate, width = config$analytics$rolling_window_days,
                                         FUN = median, fill = NA, align = "right", na.rm = TRUE))
      }
    }

    # Load intervals data (always from file - not from Whoop API)
    intervals_file <- config$files$intervals
    if (file.exists(intervals_file)) {
      intervals_df <- read_csv(intervals_file, show_col_types = FALSE) %>%
        mutate(
          Date = as.Date(Date),
          days_since = as.numeric(Date - baseline_date),
          Period = if_else(Date < baseline_date, "Before", "After")
        ) %>%
        filter(!is.na(.data[["Norm Power"]])) %>%
        arrange(Date)
    } else {
      intervals_df <- data.frame()
    }

    # Prepare data list
    data_list <- list(
      recovery = indat,
      cycles = in_cycles,
      sleep = sleep_df,
      workouts = workout_df,
      intervals = intervals_df
    )

    cat("Data loaded successfully from PostgreSQL. Records:",
        "Recovery:", nrow(indat),
        "Cycles:", nrow(in_cycles),
        "Sleep:", nrow(sleep_df),
        "Workouts:", nrow(workout_df),
        "Intervals:", nrow(intervals_df), "\n")

    return(data_list)

  }, error = function(e) {
    cat("Error loading data:", e$message, "\n")
    showNotification(
      paste("Error loading data:", e$message),
      type = "error",
      duration = NULL
    )
    return(list(
      recovery = data.frame(),
      cycles = data.frame(),
      sleep = data.frame(),
      workouts = data.frame(),
      intervals = data.frame()
    ))
  })
}

# Load data
data_list <- load_data_safely()

# Enhanced UI with new features
ui <- dashboardPage(
  dashboardHeader(
    title = config$app$title,
    tags$li(
      class = "dropdown",
      style = "margin-right: 10px; margin-top: 8px;",
      span(
        paste("v", config$app$version),
        style = "color: white; font-size: 12px;"
      )
    )
  ),
  dashboardSidebar(
    sidebarMenu(
      id = "sidebar",
      if (config$features$enable_summary_dashboard) {
        menuItem("Dashboard", tabName = "dashboard", icon = icon("tachometer-alt"))
      },
      menuItem("HRV Metrics", tabName = "hrv", icon = icon("heartbeat")),
      menuItem("Heart Rate", tabName = "hr", icon = icon("heart")),
      menuItem("Sleep & Recovery", tabName = "sleep", icon = icon("bed")),
      menuItem("Sleep Analysis", tabName = "sleep_analysis", icon = icon("moon")),
      menuItem("Workout Analysis", tabName = "workout_analysis", icon = icon("dumbbell")),
      menuItem("Intervals Analysis", tabName = "intervals_analysis", icon = icon("bicycle")),
      menuItem("Other Metrics", tabName = "other", icon = icon("chart-line"))
    ),
    
    # Enhanced controls sidebar
    div(
      style = "padding: 15px;",
      controls_ui("ctrl")
    )
  ),
  dashboardBody(
    # Enhanced CSS
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side {
          background-color: #f4f4f4;
        }
        .box {
          margin-bottom: 20px;
          border-radius: 8px;
        }
        .metric-card {
          transition: transform 0.2s;
        }
        .metric-card:hover {
          transform: translateY(-2px);
          box-shadow: 0 4px 8px rgba(0,0,0,0.15) !important;
        }
        .dark-theme .content-wrapper {
          background-color: #2c3e50 !important;
        }
        .dark-theme .box {
          background-color: #34495e !important;
          color: white !important;
        }
        .sidebar-menu > li > a {
          border-left: 3px solid transparent;
        }
        .sidebar-menu > li.active > a {
          border-left: 3px solid #3c8dbc;
        }
        .btn-sm {
          padding: 2px 8px;
          font-size: 12px;
        }
        .export-buttons {
          position: absolute;
          top: 10px;
          right: 15px;
          z-index: 1000;
        }
      "))
    ),
    
    tabItems(
      # Summary Dashboard Tab
      if (config$features$enable_summary_dashboard) {
        tabItem(
          tabName = "dashboard",
          summary_dashboard_ui("summary")
        )
      },
      
      # HRV Metrics Tab
      tabItem(
        tabName = "hrv",
        fluidRow(
          box(
            width = 12, title = "Log HRV", status = "primary", solidHeader = TRUE,
            plot_module_ui("lnhrv", "Log HRV (ms)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "HRV CV", status = "primary", solidHeader = TRUE,
            plot_module_ui("lnhrvcv", "HRV CV")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "HRV Baseline", status = "primary", solidHeader = TRUE,
            plot_module_ui("hrv", "HRV (ms)")
          )
        )
      ),
      
      # Heart Rate Tab
      tabItem(
        tabName = "hr",
        fluidRow(
          box(
            width = 12, title = "Resting Heart Rate", status = "info", solidHeader = TRUE,
            plot_module_ui("rhr", "Resting Heart Rate (bpm)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Average Heart Rate", status = "info", solidHeader = TRUE,
            plot_module_ui("ave_hr", "Average Heart Rate (bpm)")
          )
        )
      ),
      
      # Sleep & Recovery Tab  
      tabItem(
        tabName = "sleep",
        fluidRow(
          box(
            width = 12, title = "Respiratory Rate", status = "success", solidHeader = TRUE,
            plot_module_ui("resprate", "Respiratory Rate")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Recovery Score", status = "success", solidHeader = TRUE,
            plot_module_ui("recovery_score", "Recovery Score")
          )
        )
      ),
      
      # Sleep Analysis Tab
      tabItem(
        tabName = "sleep_analysis",
        fluidRow(
          box(
            width = 12, title = "Sleep Efficiency", status = "success", solidHeader = TRUE,
            plot_module_ui("sleep_efficiency", "Sleep Efficiency (%)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Sleep Performance", status = "success", solidHeader = TRUE,
            plot_module_ui("sleep_performance", "Sleep Performance (%)")
          )
        )
      ),
      
      # Workout Analysis Tab
      tabItem(
        tabName = "workout_analysis",
        fluidRow(
          box(
            width = 12, title = "Workout Strain", status = "warning", solidHeader = TRUE,
            plot_module_ui("strain", "Strain")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Average Heart Rate", status = "warning", solidHeader = TRUE,
            plot_module_ui("workout_avg_hr", "Average Heart Rate (bpm)")
          )
        )
      ),
      
      # Intervals Analysis Tab
      tabItem(
        tabName = "intervals_analysis",
        fluidRow(
          box(
            width = 12, title = "Normalized Power", status = "primary", solidHeader = TRUE,
            plot_module_ui("norm_power", "Normalized Power (W)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Training Load", status = "primary", solidHeader = TRUE,
            plot_module_ui("training_load", "Training Load")
          )
        )
      ),
      
      # Other Metrics Tab
      tabItem(
        tabName = "other",
        fluidRow(
          box(
            width = 12, title = "Decoupling", status = "warning", solidHeader = TRUE,
            plot_module_ui("decoupling", "Decoupling Rate")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Skin Temperature", status = "warning", solidHeader = TRUE,
            plot_module_ui("skin_temp", "Skin Temperature (°C)")
          )
        )
      )
    )
  )
)

# Enhanced Server with improved performance
server <- function(input, output, session) {
  
  # Reactive data cache
  data_cache <- reactiveValues(
    recovery = data_list$recovery,
    cycles = data_list$cycles,
    sleep = data_list$sleep,
    workouts = data_list$workouts,
    intervals = data_list$intervals
  )
  
  # Instantiate enhanced controls
  ctrl <- controls_server("ctrl", data_cache)
  
  # Reactive datasets with error handling
  df_rec <- reactive({
    req(data_cache$recovery)
    validate(need(nrow(data_cache$recovery) > 0, "No recovery data available"))
    data_cache$recovery
  })
  
  df_sleep <- reactive({
    req(data_cache$sleep)
    validate(need(nrow(data_cache$sleep) > 0, "No sleep data available"))
    data_cache$sleep
  })
  
  df_cycles <- reactive({
    req(data_cache$cycles)
    validate(need(nrow(data_cache$cycles) > 0, "No cycles data available"))
    data_cache$cycles
  })
  
  df_workout <- reactive({
    req(data_cache$workouts)
    validate(need(nrow(data_cache$workouts) > 0, "No workout data available"))
    data_cache$workouts
  })
  
  df_intervals <- reactive({
    req(data_cache$intervals)
    validate(need(nrow(data_cache$intervals) > 0, "No intervals data available"))
    data_cache$intervals
  })

  # Merged cycles-recovery dataframe for HRV metrics

  # Uses date from cycles, HRV data from recovery, matched on cycles$id == recovery$cycle_id
  df_hrv_merged <- reactive({
    req(data_cache$cycles, data_cache$recovery)
    validate(
      need(nrow(data_cache$cycles) > 0, "No cycles data available"),
      need(nrow(data_cache$recovery) > 0, "No recovery data available")
    )

    cycles_df <- data_cache$cycles %>%
      select(cycle_id, cycle_end_ts, days_since, period)

    recovery_df <- data_cache$recovery %>%
      select(cycle_id, lnhrv, hrv_cv, hrv)

    merged <- cycles_df %>%
      inner_join(recovery_df, by = "cycle_id") %>%
      mutate(end = ymd_hms(cycle_end_ts)) %>%
      arrange(end)

    merged
  })

  # Summary dashboard
  if (config$features$enable_summary_dashboard) {
    summary_dashboard_server("summary", list(
      recovery = df_rec,
      cycles = df_cycles,
      sleep = df_sleep,
      workouts = df_workout,
      intervals = df_intervals
    ))
  }
  
  # Initialize plot modules using named parameters (like original app.R)
  
  # HRV metrics (using end date from cycles, HRV data from recovery)
  plot_module_server("lnhrv",
    data = df_hrv_merged, x = "end", y = "lnhrv", title = "Log HRV (ms)", ctrl = ctrl,
    vline = as.POSIXct("2025-03-24"))
  plot_module_server("lnhrvcv",
    data = df_hrv_merged, x = "end", y = "hrv_cv", title = "HRV CV", ctrl = ctrl,
    vline = as.POSIXct("2025-03-24"))
  plot_module_server("hrv",
    data = df_hrv_merged, x = "end", y = "hrv", title = "HRV (ms)", ctrl = ctrl,
    vline = as.POSIXct("2025-03-24"))
    
  # Heart rate
  plot_module_server("rhr",
    data = df_rec, x = "days_since", y = "resting_heart_rate", title = "Resting Heart Rate (bpm)", ctrl = ctrl)
  plot_module_server("ave_hr",
    data = df_cycles, x = "days_since", y = "average_heart_rate", title = "Average Heart Rate (bpm)", ctrl = ctrl)
    
  # Sleep & Recovery
  plot_module_server("resprate",
    data = df_sleep, x = "days_since", y = "respiratory_rate", title = "Respiratory Rate", ctrl = ctrl)
  plot_module_server("recovery_score",
    data = df_rec, x = "days_since", y = "recovery_score", title = "Recovery Score", ctrl = ctrl)
    
  # Sleep Analysis
  plot_module_server("sleep_efficiency",
    data = df_sleep, x = "days_since", y = "sleep_efficiency_percentage", title = "Sleep Efficiency (%)", ctrl = ctrl)
  plot_module_server("sleep_performance", 
    data = df_sleep, x = "days_since", y = "sleep_performance_percentage", title = "Sleep Performance (%)", ctrl = ctrl)
    
  # Workout Analysis
  plot_module_server("strain",
    data = df_workout, x = "days_since", y = "strain", title = "Strain", ctrl = ctrl)
  plot_module_server("workout_avg_hr",
    data = df_workout, x = "days_since", y = "average_heart_rate", title = "Average Heart Rate (bpm)", ctrl = ctrl)
    
  # Intervals Analysis
  plot_module_server("norm_power",
    data = df_intervals, x = "days_since", y = "Norm Power", title = "Normalized Power (W)", ctrl = ctrl)
  plot_module_server("training_load",
    data = df_intervals, x = "days_since", y = "Load", title = "Training Load", ctrl = ctrl)
    
  # Other metrics
  plot_module_server("decoupling",
    data = df_rec, x = "days_since", y = "decoupling", title = "Decoupling Rate", ctrl = ctrl)
  plot_module_server("skin_temp",
    data = df_rec, x = "days_since", y = "skin_temp_celsius", title = "Skin Temperature (°C)", ctrl = ctrl)
  
  # Theme switching - disabled due to missing shinyjs dependency
  # observe({
  #   theme <- ctrl$theme()
  #   if (theme == "dark") {
  #     addClass(selector = "body", class = "dark-theme")
  #   } else {
  #     removeClass(selector = "body", class = "dark-theme")
  #   }
  # })
  
  # Auto refresh data from database
  if (config$data$auto_refresh_minutes > 0) {
    observe({
      invalidateLater(config$data$auto_refresh_minutes * 60 * 1000, session)

      cat("Auto-refreshing data from PostgreSQL...\n")
      new_data <- load_data_safely()

      data_cache$recovery <- new_data$recovery
      data_cache$cycles <- new_data$cycles
      data_cache$sleep <- new_data$sleep
      data_cache$workouts <- new_data$workouts
      data_cache$intervals <- new_data$intervals

      showNotification("Data refreshed from database", type = "message")
    })
  }
}

# Run the enhanced application
shinyApp(ui = ui, server = server)