# Modern Whoop API Data Download Script (OAuth 2.0)
# Updated for 2024-2025 Whoop API
# Author: Claude Code
# Date: 2025-06-23

# Load required libraries
library(httr)
library(jsonlite)
library(dplyr)
library(purrr)
library(lubridate)
library(zoo)
library(readr)

# ------------------------------------------------------------------------------
# IMPORTANT: OAuth 2.0 Setup Required
# ------------------------------------------------------------------------------
# The Whoop API now uses OAuth 2.0 authentication instead of username/password.
# Before using this script, you need to:
# 
# 1. Create a Whoop Developer Account at https://developer.whoop.com/
# 2. Create a new application/client in the Whoop Developer Dashboard
# 3. Get your Client ID and Client Secret
# 4. Set up a redirect URL for OAuth flow
# 5. Obtain an access token through the OAuth 2.0 flow
#
# OAuth Endpoints:
# - Authorization: https://api.prod.whoop.com/oauth/oauth2/auth
# - Token: https://api.prod.whoop.com/oauth/oauth2/token
#
# Required Scopes: offline, read:recovery, read:cycles, read:sleep, read:workout
# ------------------------------------------------------------------------------

# Configuration - UPDATE THESE VALUES
WHOOP_CLIENT_ID <- "6adc871c-bc09-473d-b1be-bb9c6468de0d"
WHOOP_CLIENT_SECRET <- "4a2fc9edec295d8c8564853a9f85a0900c4eae0f3ec13c45af2d47a4088d1d4b"
WHOOP_ACCESS_TOKEN <- "nKQbtufycDwaEyRAFkm7lYOAFV74MbZCa7MtyQh6C6U.pqLK59tVUXuOtiNH3CWw3lnNR5EO2UmTSudDcybhgFo"  # Obtained through OAuth flow
BASE_URL <- "https://api.prod.whoop.com/developer/v1"

# Create data directory if it doesn't exist
if (!dir.exists("data")) {
  dir.create("data", recursive = TRUE)
}

# ------------------------------------------------------------------------------
# OAuth 2.0 Helper Functions
# ------------------------------------------------------------------------------

# Function to make authenticated API calls with OAuth token
make_oauth_api_call <- function(endpoint, access_token, params = list()) {
  url <- paste0(BASE_URL, endpoint)
  
  headers <- add_headers(
    Authorization = paste("Bearer", access_token),
    "Content-Type" = "application/json"
  )
  
  response <- GET(url, headers, query = params)
  
  if (status_code(response) != 200) {
    error_content <- content(response, "text")
    stop(paste(
      "API call failed with status:", status_code(response),
      "\nEndpoint:", endpoint,
      "\nResponse:", error_content
    ))
  }
  
  content(response, "text", encoding = "UTF-8") %>%
    fromJSON(flatten = TRUE)
}

# Paginated request function with rate limiting
make_paginated_oauth_request <- function(endpoint, access_token, limit = 25) {
  all_records <- tibble()
  next_token <- NULL
  page_count <- 0
  
  repeat {
    page_count <- page_count + 1
    cat(paste("Fetching page", page_count, "from", endpoint, "...\n"))
    
    params <- list(limit = limit)
    if (!is.null(next_token)) {
      params$nextToken <- next_token
    }
    
    # Add delay between requests to avoid rate limiting
    if (page_count > 1) {
      cat("Waiting 1 seconds to avoid rate limiting...\n")
      Sys.sleep(.3)
    }
    
    tryCatch({
      data <- make_oauth_api_call(endpoint, access_token, params)
      
      # Handle different response structures
      records <- NULL
      if ("records" %in% names(data)) {
        records <- data$records
      } else if (is.data.frame(data) || is.list(data)) {
        records <- data
      }
      
      if (!is.null(records) && length(records) > 0) {
        if (is.data.frame(records)) {
          all_records <- bind_rows(all_records, records)
        } else {
          # Convert list to data frame
          records_df <- bind_rows(records)
          all_records <- bind_rows(all_records, records_df)
        }
      }
      
      # Check for pagination
      if ("next_token" %in% names(data) && !is.null(data$next_token) && nzchar(data$next_token)) {
        next_token <- data$next_token
      } else {
        break
      }
      
    }, error = function(e) {
      # Handle rate limiting (429 error)
      if (grepl("429", e$message)) {
        cat("Rate limit hit, waiting 10 seconds before retrying...\n")
        Sys.sleep(10)
        # Don't increment page_count, retry the same page
        page_count <- page_count - 1
        next
      } else {
        cat("Error on page", page_count, ":", e$message, "\n")
        break
      }
    })
  }
  
  cat(paste("Retrieved", nrow(all_records), "records from", endpoint, "\n"))
  return(all_records)
}

# ------------------------------------------------------------------------------
# Data Download Functions (Updated for OAuth)
# ------------------------------------------------------------------------------

download_cycles_oauth <- function(access_token) {
  cat("Downloading cycles data...\n")
  cycles_raw <- make_paginated_oauth_request("/cycle", access_token)
  
  if (nrow(cycles_raw) > 0) {
    write_csv(cycles_raw, "data/cycles_raw.csv")
    write_rds(cycles_raw, "data/cycles_raw.rds")
  }
  
  return(cycles_raw)
}

download_recovery_oauth <- function(access_token) {
  cat("Downloading recovery data...\n")
  recovery_raw <- make_paginated_oauth_request("/recovery", access_token)
  
  if (nrow(recovery_raw) > 0) {
    write_csv(recovery_raw, "data/recovery_raw.csv")
    write_rds(recovery_raw, "data/recovery_raw.rds")
  }
  
  return(recovery_raw)
}

download_sleep_oauth <- function(access_token) {
  cat("Downloading sleep data...\n")
  sleep_raw <- make_paginated_oauth_request("/activity/sleep", access_token)
  
  if (nrow(sleep_raw) > 0) {
    write_csv(sleep_raw, "data/sleep_raw.csv")
    write_rds(sleep_raw, "data/sleep_raw.rds")
  }
  
  return(sleep_raw)
}

download_workouts_oauth <- function(access_token) {
  cat("Downloading workout data...\n")
  workouts_raw <- make_paginated_oauth_request("/activity/workout", access_token)
  
  if (nrow(workouts_raw) > 0) {
    write_csv(workouts_raw, "data/workouts_raw.csv")
    write_rds(workouts_raw, "data/workouts_raw.rds")
  }
  
  return(workouts_raw)
}

# ------------------------------------------------------------------------------
# Data Transformation Functions (Same as before)
# ------------------------------------------------------------------------------

replace_periods <- function(df) {
  names(df) <- gsub("\\.", "_", names(df))
  df
}

transform_sleep <- function(df) {
  if (nrow(df) == 0) return(df)
  
  df <- replace_periods(df)
  # convert 'milli' columns to hours
  milli_cols <- grep("milli", names(df), value = TRUE)
  df[milli_cols] <- lapply(df[milli_cols], function(x) x / 36e3)
  names(df) <- gsub("milli", "hrs", names(df))
  
  df %>% 
    rename_with(~case_when(
      .x == "id" ~ "sleep_id",
      .x == "created_at" ~ "created_ts",
      .x == "updated_at" ~ "updated_ts",
      .x == "start" ~ "sleep_start_ts",
      .x == "end" ~ "sleep_end_ts",
      TRUE ~ .x
    )) %>% 
    mutate(
      across(ends_with("_ts"), ~lubridate::ymd_hms(.x)),
      date = as.Date(created_ts),
      Period = if_else(date < as.Date("2024-06-15"), "Before", "After")
    ) %>%
    rename_with(~sub("^score_", "", .x)) %>% 
    select(order(names(.)))
}

transform_cycles <- function(df) {
  if (nrow(df) == 0) return(df)
  
  df <- replace_periods(df)
  df <- df %>% 
    rename_with(~case_when(
      .x == "id" ~ "cycle_id",
      .x == "start" ~ "cycle_start_ts",
      .x == "end" ~ "cycle_end_ts",
      .x == "created_at" ~ "created_ts",
      .x == "updated_at" ~ "updated_ts",
      .x == "score_strain" ~ "strain",
      .x == "score_kilojoule" ~ "kilojoule",
      .x == "score_average_heart_rate" ~ "average_heart_rate",
      .x == "score_max_heart_rate" ~ "max_heart_rate",
      TRUE ~ .x
    ))
  
  # parse timestamps
  ts_cols <- grep("_ts$", names(df), value = TRUE)
  df[ts_cols] <- lapply(df[ts_cols], ymd_hms)
  
  df %>% 
    mutate(
      date = as.Date(cycle_start_ts),
      Period = if_else(date < as.Date("2024-06-15"), "Before", "After"),
      cycle_length_timedelta = cycle_end_ts - cycle_start_ts,
      cycle_length_hours = as.numeric(difftime(cycle_end_ts, cycle_start_ts, units = "hours")),
      days_since = as.numeric(date - as.Date("2024-06-15"))
    ) %>% 
    {if("average_heart_rate" %in% names(.)) filter(., average_heart_rate > 0) else .} %>% 
    select(order(names(.)))
}

transform_recovery <- function(df) {
  if (nrow(df) == 0) return(df)
  
  df <- replace_periods(df)
  df <- df %>%
    rename_with(~case_when(
      .x == "created_at" ~ "created_ts",
      .x == "updated_at" ~ "updated_ts",
      .x == "score_user_calibrating" ~ "user_calibrating",
      .x == "score_recovery_score" ~ "recovery_score",
      .x == "score_resting_heart_rate" ~ "resting_heart_rate",
      .x == "score_hrv_rmssd_milli" ~ "hrv",
      .x == "score_spo2_percentage" ~ "spo2_percentage",
      .x == "score_skin_temp_celsius" ~ "skin_temp_celsius",
      TRUE ~ .x
    ))
  
  df <- df %>%
    mutate(
      created_ts = ymd_hms(created_ts),
      updated_ts = ymd_hms(updated_ts),
      date = as.Date(created_ts),
      lnhrv = log(hrv),
      Period = if_else(date < as.Date("2024-06-15"), "Before", "After"),
      days_since = as.numeric(date - as.Date("2024-06-15"))
    ) %>%
    arrange(date) %>%
    mutate( 
      hrv_baseline = rollapply(hrv, width = 7, FUN = mean, fill = NA, align = "right", na.rm = TRUE),
      lnhrv_baseline = rollapply(lnhrv, width = 7, FUN = mean, fill = NA, align = "right", na.rm = TRUE),
      hrv_ratio = hrv / hrv_baseline,
      hrv_cv = 100 * rollapply(hrv, width = 7, FUN = function(x) sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE), fill = NA, align = "right"),
      hrv_cv_log = 100 * rollapply(
        lnhrv,
        width = 7,
        FUN = function(x)
          sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE),
        align = "left",
        fill = NA
      ),
      rhr_baseline = rollapply(resting_heart_rate, width = 7, FUN = mean, fill = NA, align = "right", na.rm = TRUE),
      rhr_cv = 100 * rollapply(resting_heart_rate, width = 7, FUN = function(x) sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE), fill = NA, align = "right"),
      recovery_roll = rollapply(recovery_score, width = 7, FUN = median, fill = NA, align = "right")
    ) %>%
    select(order(names(.)))
  
  df
}

# ------------------------------------------------------------------------------
# Main Download Function
# ------------------------------------------------------------------------------

download_whoop_data_oauth <- function(access_token = WHOOP_ACCESS_TOKEN) {
  if (access_token == "your_access_token_here") {
    stop("Please update WHOOP_ACCESS_TOKEN with your actual OAuth access token")
  }
  
  cat("Starting Whoop data download with OAuth 2.0...\n")
  cat(paste("Timestamp:", Sys.time(), "\n\n"))
  
  # Download raw data with delays between endpoints
  cycles_raw <- download_cycles_oauth(access_token)
  cat("Waiting 3 seconds before next endpoint...\n")
  Sys.sleep(3)
  
  recovery_raw <- download_recovery_oauth(access_token)
  cat("Waiting 3 seconds before next endpoint...\n")
  Sys.sleep(3)
  
  sleep_raw <- download_sleep_oauth(access_token)
  cat("Waiting 3 seconds before next endpoint...\n")
  Sys.sleep(3)
  
  workouts_raw <- download_workouts_oauth(access_token)
  
  # Transform data
  cat("\nTransforming data...\n")
  stg_cycles <- transform_cycles(cycles_raw)
  stg_recovery <- transform_recovery(recovery_raw)
  if("user_calibrating" %in% names(stg_recovery)) {
    stg_recovery <- stg_recovery %>% filter(!user_calibrating)
  }
  stg_sleep <- transform_sleep(sleep_raw)
  
  # Add respiratory rate rolling median to sleep data
  if ("respiratory_rate" %in% names(stg_sleep)) {
    stg_sleep <- stg_sleep %>%
      arrange(date) %>%
      mutate(resp_roll = rollapply(respiratory_rate, width = 7, FUN = median, fill = NA, align = "right"))
  }
  
  # Save processed data
  cat("Saving processed data...\n")
  write_rds(stg_recovery, "data/stg_recovery.rds")
  write_csv(stg_recovery, "data/stg_recovery.csv")
  write_rds(stg_cycles, "data/stg_cycles.rds")
  write_csv(stg_cycles, "data/stg_cycles.csv")
  write_rds(stg_sleep, "data/stg_sleep.rds")
  write_csv(stg_sleep, "data/stg_sleep.csv")
  
  # Save timestamp
  write_lines(as.character(Sys.time()), "data/last_update.txt")
  
  # Create summary
  summary_info <- list(
    download_date = Sys.time(),
    method = "OAuth 2.0",
    cycles_count = nrow(stg_cycles),
    recovery_count = nrow(stg_recovery),
    sleep_count = nrow(stg_sleep),
    workouts_count = nrow(workouts_raw)
  )
  
  write_json(summary_info, "data/download_summary.json", pretty = TRUE)
  
  cat("\n=== Download Summary ===\n")
  cat(paste("Cycles:", summary_info$cycles_count, "\n"))
  cat(paste("Recovery entries:", summary_info$recovery_count, "\n"))
  cat(paste("Sleep entries:", summary_info$sleep_count, "\n"))
  cat(paste("Workout entries:", summary_info$workouts_count, "\n"))
  cat(paste("Data saved to: data/\n"))
  
  return(list(
    cycles = stg_cycles,
    recovery = stg_recovery,
    sleep = stg_sleep,
    workouts = workouts_raw,
    summary = summary_info
  ))
}

# ------------------------------------------------------------------------------
# OAuth Setup Instructions
# ------------------------------------------------------------------------------

print_oauth_setup_instructions <- function() {
  cat("\n=== WHOOP OAuth 2.0 Setup Instructions ===\n")
  cat("1. Go to https://developer.whoop.com/\n")
  cat("2. Create a developer account and log in\n")
  cat("3. Create a new application/client\n")
  cat("4. Note your Client ID and Client Secret\n")
  cat("5. Set up OAuth flow to get access token\n")
  cat("6. Update the configuration variables in this script\n")
  cat("7. Required scopes: offline, read:recovery, read:cycles, read:sleep, read:workout\n")
  cat("\nOAuth Endpoints:\n")
  cat("- Authorization: https://api.prod.whoop.com/oauth/oauth2/auth\n")
  cat("- Token: https://api.prod.whoop.com/oauth/oauth2/token\n")
  cat("\nFor testing, you can use Postman or similar tools to complete the OAuth flow.\n")
  cat("========================================\n\n")
}

# Print setup instructions when script is loaded
if (interactive()) {
  print_oauth_setup_instructions()
  cat("Script loaded. Complete OAuth setup, then run:\n")
  cat('whoop_data <- download_whoop_data_oauth("your_access_token")\n\n')
} else {
  print_oauth_setup_instructions()
}