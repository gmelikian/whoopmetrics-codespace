# data_refresh.R - Modular data refresh functions for Whoop dashboard
# Updated to use managed OAuth from whoop_download_managed.R

# Load required packages
library(dplyr)
library(readr)
library(shinycssloaders)

# ------------------------------------------------------------------------------
# 5. Main Refresh Function using Managed OAuth --------------------------------
# ------------------------------------------------------------------------------
refresh_whoop_data <- function(progress_callback = NULL, data_dir = "data") {
  
  if (!is.null(progress_callback)) {
    progress_callback("Starting data refresh with managed OAuth...")
  }
  
  tryCatch({
    # Source the managed OAuth download script
    if (!file.exists("whoop_download_managed.R")) {
      stop("whoop_download_managed.R not found. Please ensure the file is in the working directory.")
    }
    
    if (!is.null(progress_callback)) {
      progress_callback("Loading managed OAuth functions...")
    }
    source("whoop_download_managed.R", local = TRUE)
    
    # Check if OAuth tokens are available and valid
    if (!is.null(progress_callback)) {
      progress_callback("Checking OAuth token status...")
    }
    
    # Capture console output for progress updates
    progress_capture <- function(expr) {
      if (!is.null(progress_callback)) {
        capture.output({
          result <- expr
          # Parse output for progress info
          if (exists("result") && is.list(result) && !is.null(result$summary)) {
            progress_callback("Download completed successfully!")
          }
        }, type = "message")
        return(result)
      } else {
        return(expr)
      }
    }
    
    # Use the managed OAuth download function
    if (!is.null(progress_callback)) {
      progress_callback("Starting managed OAuth data download...")
    }
    
    download_result <- download_whoop_data_managed(check_token_first = TRUE)
    
    if (!is.null(progress_callback)) {
      progress_callback("Data download completed successfully!")
    }
    
    # Extract summary information
    summary_info <- download_result$summary
    
    if (!is.null(progress_callback)) {
      progress_msg <- paste0(
        "Downloaded: ",
        summary_info$cycles_count, " cycles, ",
        summary_info$recovery_count, " recovery entries, ",
        summary_info$sleep_count, " sleep entries"
      )
      progress_callback(progress_msg)
    }
    
    return(list(
      success = TRUE,
      message = "Data refreshed successfully using managed OAuth",
      timestamp = summary_info$download_date,
      records = list(
        sleep = summary_info$sleep_count,
        recovery = summary_info$recovery_count, 
        cycles = summary_info$cycles_count,
        workouts = summary_info$workouts_count
      ),
      token_status = summary_info$token_status
    ))
    
  }, error = function(e) {
    error_msg <- paste("Data refresh failed:", e$message)
    if (!is.null(progress_callback)) {
      progress_callback(error_msg)
    }
    
    # Provide helpful error messages based on common issues
    if (grepl("token", tolower(e$message))) {
      error_msg <- paste(error_msg, "- Try running setup_whoop_oauth() first")
    }
    
    return(list(
      success = FALSE,
      message = error_msg,
      timestamp = Sys.time()
    ))
  })
}

# ------------------------------------------------------------------------------
# 6. Utility Functions --------------------------------------------------------
# ------------------------------------------------------------------------------
get_last_update_time <- function(data_dir = "data") {
  update_file <- file.path(data_dir, "last_update.txt")
  if (file.exists(update_file)) {
    return(readLines(update_file, n = 1))
  } else {
    return("Never updated")
  }
}

check_data_freshness <- function(data_dir = "data", hours_threshold = 24) {
  update_file <- file.path(data_dir, "last_update.txt")
  if (!file.exists(update_file)) {
    return(list(fresh = FALSE, message = "Data never updated"))
  }
  
  last_update <- as.POSIXct(readLines(update_file, n = 1))
  hours_since <- as.numeric(difftime(Sys.time(), last_update, units = "hours"))
  
  if (hours_since > hours_threshold) {
    return(list(
      fresh = FALSE, 
      message = paste("Data is", round(hours_since, 1), "hours old")
    ))
  } else {
    return(list(
      fresh = TRUE, 
      message = paste("Data updated", round(hours_since, 1), "hours ago")
    ))
  }
}