# Whoop Data Download with Managed OAuth
# Integrated OAuth token management and data download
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

# Load OAuth manager
source("whoop_oauth_manager.R")

# ------------------------------------------------------------------------------
# Configuration
# ------------------------------------------------------------------------------

BASE_URL <- "https://api.prod.whoop.com/developer/v1"

# Create data directory if it doesn't exist
if (!dir.exists("data")) {
  dir.create("data", recursive = TRUE)
}

# ------------------------------------------------------------------------------
# Enhanced API Functions with Automatic Token Management
# ------------------------------------------------------------------------------

#' Make authenticated API call with automatic token management and rate limit display
#' @param endpoint API endpoint (e.g., "/cycle")
#' @param params Query parameters
#' @param auto_refresh Automatically refresh token if expired
#' @param show_rate_limits Show rate limiting information
#' @return List with parsed JSON response and rate limiting info
make_managed_api_call <- function(endpoint, params = list(), auto_refresh = TRUE, show_rate_limits = TRUE) {
  
  # Get valid access token
  access_token <- get_valid_access_token()
  
  if (is.null(access_token)) {
    stop("Failed to obtain valid access token. Please run complete_oauth_flow() first.")
  }
  
  url <- paste0(BASE_URL, endpoint)
  
  headers <- add_headers(
    Authorization = paste("Bearer", access_token),
    "Content-Type" = "application/json"
  )
  
  response <- GET(url, headers, query = params)
  
  # Display rate limiting information
  if (show_rate_limits) {
    rate_info <- display_rate_limits(response, show_details = FALSE)
  } else {
    rate_info <- display_rate_limits(response, show_details = FALSE)
  }
  
  # Handle token expiry during request
  if (status_code(response) == 401 && auto_refresh) {
    cat("Access token expired during request. Refreshing...\n")
    
    # Try to refresh token
    access_token <- get_valid_access_token(force_refresh = TRUE)
    
    if (!is.null(access_token)) {
      # Retry request with new token
      headers <- add_headers(
        Authorization = paste("Bearer", access_token),
        "Content-Type" = "application/json"
      )
      response <- GET(url, headers, query = params)
      
      # Update rate limiting info after retry
      if (show_rate_limits) {
        rate_info <- display_rate_limits(response, show_details = FALSE)
      }
    }
  }
  
  if (status_code(response) != 200) {
    # Show detailed rate limits on error for debugging
    if (status_code(response) == 429) {
      cat("\n⚠️  Rate limit exceeded!\n")
      display_rate_limits(response, show_details = TRUE)
    }
    
    error_content <- content(response, "text")
    stop(paste(
      "API call failed with status:", status_code(response),
      "\nEndpoint:", endpoint,
      "\nResponse:", error_content
    ))
  }
  
  parsed_response <- content(response, "text", encoding = "UTF-8") %>%
    fromJSON(flatten = TRUE)
  
  return(list(
    data = parsed_response,
    rate_info = rate_info
  ))
}

#' Paginated request with managed authentication and rate limiting metrics
#' @param endpoint API endpoint
#' @param limit Records per page (max 25)
#' @param show_rate_details Show detailed rate limiting info on first request
#' @return Combined data frame of all records
make_managed_paginated_request <- function(endpoint, limit = 25, show_rate_details = TRUE) {
  all_records <- tibble()
  next_token <- NULL
  page_count <- 0
  total_remaining <- NULL
  
  cat(paste("🔄 Starting download from", endpoint, "\n"))
  
  repeat {
    page_count <- page_count + 1
    cat(paste("   📄 Fetching page", page_count, "..."))
    
    params <- list(limit = limit)
    if (!is.null(next_token)) {
      params$nextToken <- next_token
    }
    
    # Smart rate limiting - only delay when approaching limits
    if (page_count > 1 && !is.null(total_remaining)) {
      smart_delay <- get_smart_delay(list(remaining = total_remaining), threshold = 5, delay_seconds = 10)
      if (smart_delay > 0) {
        cat(paste(" [Rate limit protection: sleeping", smart_delay, "seconds]"))
        Sys.sleep(smart_delay)
      }
    }
    
    tryCatch({
      result <- make_managed_api_call(endpoint, params, show_rate_limits = TRUE)
      data <- result$data
      rate_info <- result$rate_info
      
      # Store rate info for adaptive throttling
      total_remaining <- rate_info$remaining
      
      # Show detailed rate info on first request
      if (page_count == 1 && show_rate_details && !is.null(rate_info$limit)) {
        cat("\n📊 Rate Limiting Info:\n")
        cat(paste("   Limits:", rate_info$limit, "\n"))
        parse_rate_limits(rate_info$limit)
        if (!is.na(rate_info$remaining)) {
          cat(paste("   Remaining:", rate_info$remaining, "requests\n"))
        }
        if (!is.na(rate_info$reset)) {
          cat(paste("   Reset in:", rate_info$reset, "seconds\n"))
        }
        cat("\n")
      }
      
      cat("\n")
      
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
          records_df <- bind_rows(records)
          all_records <- bind_rows(all_records, records_df)
        }
        cat(paste("     ✅", nrow(if(is.data.frame(records)) records else records_df), "records added\n"))
      } else {
        cat("     ℹ️  No records in this page\n")
      }
      
      # Check for pagination
      if ("next_token" %in% names(data) && !is.null(data$next_token) && nzchar(data$next_token)) {
        next_token <- data$next_token
        cat(paste("     🔗 Next page token found, continuing...\n"))
      } else {
        cat("     🏁 No more pages\n")
        break
      }
      
      # Smart throttling only when very close to limits
      smart_delay <- get_smart_delay(rate_info, threshold = 5, delay_seconds = 10)
      if (smart_delay > 0) {
        cat(paste("     ⚠️  Rate limit protection: sleeping", smart_delay, "seconds...\n"))
        Sys.sleep(smart_delay)
      }
      
    }, error = function(e) {
      # Handle rate limiting with shorter recovery time
      if (grepl("429", e$message)) {
        cat("\n     🚫 Rate limit exceeded, waiting 8 seconds before retrying...\n")
        Sys.sleep(8)
        page_count <<- page_count - 1  # Retry same page
        next
      } else {
        cat("\n     ❌ Error on page", page_count, ":", e$message, "\n")
        break
      }
    })
  }
  
  cat(paste("✅ Total retrieved:", nrow(all_records), "records from", endpoint, "\n\n"))
  return(all_records)
}

# ------------------------------------------------------------------------------
# Data Download Functions
# ------------------------------------------------------------------------------

download_cycles_managed <- function() {
  cat("Downloading cycles data...\n")
  cycles_raw <- make_managed_paginated_request("/cycle")
  
  if (nrow(cycles_raw) > 0) {
    write_csv(cycles_raw, "data/cycles_raw.csv")
    write_rds(cycles_raw, "data/cycles_raw.rds")
  }
  
  return(cycles_raw)
}

download_recovery_managed <- function() {
  cat("Downloading recovery data...\n")
  recovery_raw <- make_managed_paginated_request("/recovery")
  
  if (nrow(recovery_raw) > 0) {
    write_csv(recovery_raw, "data/recovery_raw.csv")
    write_rds(recovery_raw, "data/recovery_raw.rds")
  }
  
  return(recovery_raw)
}

download_sleep_managed <- function() {
  cat("Downloading sleep data...\n")
  sleep_raw <- make_managed_paginated_request("/activity/sleep")
  
  if (nrow(sleep_raw) > 0) {
    write_csv(sleep_raw, "data/sleep_raw.csv")
    write_rds(sleep_raw, "data/sleep_raw.rds")
  }
  
  return(sleep_raw)
}

download_workouts_managed <- function() {
  cat("Downloading workout data...\n")
  workouts_raw <- make_managed_paginated_request("/activity/workout")
  
  if (nrow(workouts_raw) > 0) {
    write_csv(workouts_raw, "data/workouts_raw.csv")
    write_rds(workouts_raw, "data/workouts_raw.rds")
  }
  
  return(workouts_raw)
}

# ------------------------------------------------------------------------------
# Data Transformation Functions (same as before)
# ------------------------------------------------------------------------------

replace_periods <- function(df) {
  names(df) <- gsub("\\.", "_", names(df))
  df
}

transform_sleep <- function(df) {
  if (nrow(df) == 0) return(df)
  
  df <- replace_periods(df)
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
     hrv_cv = 100 * rollapply(hrv, width = 7, FUN = function(x) {
       sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE)
     }, fill = NA, align = "right"),
     rhr_baseline = rollapply(resting_heart_rate, width = 7, FUN = mean, fill = NA, align = "right", na.rm = TRUE),
     rhr_cv = 100 * rollapply(resting_heart_rate, width = 7, FUN = function(x) {
       sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE)
     }, fill = NA, align = "right"),
     recovery_roll = rollapply(recovery_score, width = 7, FUN = median, fill = NA, align = "right")
   ) %>%
   select(order(names(.)))

 df
}

# ------------------------------------------------------------------------------
# Main Download Function with Managed OAuth
# ------------------------------------------------------------------------------

#' Download all Whoop data with managed OAuth authentication
#' @param check_token_first Check and display token status before starting
#' @return List containing all downloaded data
download_whoop_data_managed <- function(check_token_first = TRUE) {
  
  cat("=== Whoop Data Download with Managed OAuth ===\n")
  
  if (check_token_first) {
    print_token_status()
  }
  
  cat("Starting data download...\n")
  cat(paste("Timestamp:", Sys.time(), "\n\n"))
  
  # Download raw data - no delays between endpoints for speed
  cycles_raw <- download_cycles_managed()
  recovery_raw <- download_recovery_managed()
  sleep_raw <- download_sleep_managed()
  workouts_raw <- download_workouts_managed()
  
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
    method = "Managed OAuth 2.0",
    cycles_count = nrow(stg_cycles),
    recovery_count = nrow(stg_recovery),
    sleep_count = nrow(stg_sleep),
    workouts_count = nrow(workouts_raw),
    token_status = get_token_status()
  )
  
  write_json(summary_info, "data/download_summary.json", pretty = TRUE)
  
  cat("\n📊 === Download Summary ===\n")
  cat(paste("📈 Cycles:", summary_info$cycles_count, "\n"))
  cat(paste("💚 Recovery entries:", summary_info$recovery_count, "\n"))
  cat(paste("😴 Sleep entries:", summary_info$sleep_count, "\n"))
  cat(paste("💪 Workout entries:", summary_info$workouts_count, "\n"))
  cat(paste("💾 Data saved to: data/\n"))
  cat(paste("🔐 Token status:", summary_info$token_status$message, "\n"))
  
  # Show final rate limiting status
  cat("\n📊 Final Rate Limiting Status:\n")
  final_token <- get_valid_access_token()
  if (!is.null(final_token)) {
    # Make a quick test call to get current rate limits
    tryCatch({
      test_result <- make_managed_api_call("/user/profile/basic", show_rate_limits = FALSE)
      if (!is.null(test_result$rate_info)) {
        rate_info <- test_result$rate_info
        if (!is.na(rate_info$remaining)) {
          cat(paste("   Requests remaining:", rate_info$remaining, "\n"))
        }
        if (!is.na(rate_info$reset)) {
          cat(paste("   Rate limit resets in:", rate_info$reset, "seconds\n"))
        }
      }
    }, error = function(e) {
      cat("   Unable to check current rate limits\n")
    })
  }
  cat("========================\n")
  
  return(list(
    cycles = stg_cycles,
    recovery = stg_recovery,
    sleep = stg_sleep,
    workouts = workouts_raw,
    summary = summary_info
  ))
}

# ------------------------------------------------------------------------------
# Convenience Functions
# ------------------------------------------------------------------------------

#' Quick setup for first-time use
setup_whoop_oauth <- function() {
  cat("=== Whoop OAuth Setup ===\n")
  cat("This will guide you through setting up OAuth authentication.\n\n")
  
  # Check if tokens already exist
  status <- get_token_status()
  if (status$has_token && status$is_valid) {
    cat("You already have valid tokens!\n")
    print_token_status()
    
    response <- readline("Do you want to set up new tokens anyway? (y/N): ")
    if (tolower(response) != "y") {
      cat("Setup cancelled.\n")
      return()
    }
  }
  
  # Start OAuth flow
  result <- complete_oauth_flow()
  
  if (!is.null(result)) {
    cat("\n=== Setup Complete! ===\n")
    cat("You can now use download_whoop_data_managed() to download data.\n")
    print_token_status()
  } else {
    cat("\n=== Setup Failed ===\n")
    cat("Please try running setup_whoop_oauth() again.\n")
  }
}

# ------------------------------------------------------------------------------
# Example Usage
# ------------------------------------------------------------------------------

if (interactive()) {
  cat("Whoop Data Download with Managed OAuth loaded!\n\n")
  cat("Quick start:\n")
  cat("1. setup_whoop_oauth()           # First-time setup\n")
  cat("2. download_whoop_data_managed() # Download data\n")
  cat("3. print_token_status()          # Check token status\n\n")
  cat("Advanced functions:\n")
  cat("- get_valid_access_token()       # Get current valid token\n")
  cat("- complete_oauth_flow()          # Manual OAuth flow\n")
  cat("- clear_tokens()                 # Clear stored tokens\n\n")
}