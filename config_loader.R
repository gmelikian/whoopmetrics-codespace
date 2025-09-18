# Configuration Loader for Whoop Metrics Dashboard
# Handles loading and validation of configuration settings

library(yaml)

#' Load configuration from YAML file
#' @param config_file Path to the YAML configuration file
#' @return List containing all configuration settings
load_config <- function(config_file = "config.yaml") {
  if (!file.exists(config_file)) {
    warning(paste("Configuration file", config_file, "not found. Using defaults."))
    return(get_default_config())
  }
  
  tryCatch({
    config <- read_yaml(config_file)
    validate_config(config)
    return(config)
  }, error = function(e) {
    warning(paste("Error loading configuration:", e$message, "Using defaults."))
    return(get_default_config())
  })
}

#' Get default configuration if file is missing or invalid
get_default_config <- function() {
  list(
    app = list(
      title = "Whoop Metrics Dashboard",
      version = "1.1.0",
      author = "Fitness Analytics Team"
    ),
    data = list(
      baseline_date = "2024-06-15",
      data_directory = "data",
      cache_enabled = TRUE,
      cache_duration_minutes = 30,
      auto_refresh_minutes = 60
    ),
    files = list(
      recovery = "stg_recovery.rds",
      cycles = "stg_cycles.rds",
      sleep = "stg_sleep.rds",
      workouts = "stg_workouts.rds",
      intervals = "data/intervals/i80232_activities.csv"
    ),
    ui = list(
      theme = "light",
      sidebar_collapsed = FALSE,
      show_loading_spinners = TRUE,
      chart_height = "350px",
      default_colors = list(
        before = "#1f77b4",
        after = "#ff7f0e"
      )
    ),
    analytics = list(
      rolling_window_days = 7,
      default_quantile = 0.5,
      default_lambda = 11,
      default_loess_span = 0.2,
      max_days_range = 365
    ),
    features = list(
      enable_export = TRUE,
      enable_dark_mode = TRUE,
      enable_correlation_matrix = TRUE,
      enable_summary_dashboard = TRUE,
      enable_date_filtering = TRUE,
      enable_async_loading = TRUE
    ),
    export = list(
      formats = c("png", "pdf", "csv"),
      default_width = 1200,
      default_height = 800,
      default_dpi = 300
    ),
    performance = list(
      max_data_points = 10000,
      enable_data_sampling = FALSE,
      sampling_rate = 0.1,
      cache_plots = TRUE
    ),
    logging = list(
      enabled = TRUE,
      level = "INFO",
      file = "logs/dashboard.log"
    )
  )
}

#' Validate configuration settings
#' @param config Configuration list to validate
validate_config <- function(config) {
  # Check required sections
  required_sections <- c("app", "data", "files", "ui", "analytics", "features")
  missing_sections <- setdiff(required_sections, names(config))
  
  if (length(missing_sections) > 0) {
    stop(paste("Missing required configuration sections:", paste(missing_sections, collapse = ", ")))
  }
  
  # Validate baseline date
  if (!is.null(config$data$baseline_date)) {
    tryCatch({
      as.Date(config$data$baseline_date)
    }, error = function(e) {
      stop("Invalid baseline_date format. Use YYYY-MM-DD format.")
    })
  }
  
  # Validate file paths
  data_dir <- config$data$data_directory %||% "data"
  if (!dir.exists(data_dir)) {
    warning(paste("Data directory", data_dir, "does not exist."))
  }
  
  # Validate numeric parameters
  if (!is.numeric(config$analytics$rolling_window_days) || config$analytics$rolling_window_days <= 0) {
    warning("Invalid rolling_window_days. Using default value of 7.")
    config$analytics$rolling_window_days <- 7
  }
  
  if (!is.numeric(config$analytics$default_quantile) || 
      config$analytics$default_quantile <= 0 || 
      config$analytics$default_quantile >= 1) {
    warning("Invalid default_quantile. Using default value of 0.5.")
    config$analytics$default_quantile <- 0.5
  }
  
  return(TRUE)
}

#' Helper function for null coalescing
`%||%` <- function(x, y) if (is.null(x)) y else x

#' Create logs directory if it doesn't exist
ensure_logs_directory <- function(config) {
  if (config$logging$enabled) {
    log_file <- config$logging$file
    log_dir <- dirname(log_file)
    if (!dir.exists(log_dir)) {
      dir.create(log_dir, recursive = TRUE)
      cat("Created logs directory:", log_dir, "\n")
    }
  }
}

#' Setup logging based on configuration
setup_logging <- function(config) {
  if (config$logging$enabled) {
    ensure_logs_directory(config)
    # Note: Actual logging setup would depend on chosen logging library
    cat("Logging enabled. Level:", config$logging$level, "File:", config$logging$file, "\n")
  }
}