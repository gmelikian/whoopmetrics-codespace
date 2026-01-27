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
library(DBI)
library(RPostgres)

# Load OAuth manager
source("whoop_oauth_manager.R")

# ------------------------------------------------------------------------------
# Configuration
# ------------------------------------------------------------------------------

BASE_URL <- "https://api.prod.whoop.com/developer/v2"

# PostgreSQL Database Configuration
DB_CONFIG <- list(
  host = "192.168.1.194",
  dbname = "whoop_data_shiny",
  user = "gmelikian",
  password = "6Radio12",
  port = 5432
)

# Create data directory if it doesn't exist (for local backups)
if (!dir.exists("data")) {
  dir.create("data", recursive = TRUE)
}

# ------------------------------------------------------------------------------
# PostgreSQL Database Functions
# ------------------------------------------------------------------------------

#' Get a connection to the PostgreSQL database
#' @param config Database configuration list (uses DB_CONFIG by default)
#' @return Database connection object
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
    cat("❌ Failed to connect to database:", e$message, "\n")
    return(NULL)
  })
}

#' Test database connection
#' @return TRUE if connection successful, FALSE otherwise
test_db_connection <- function() {
  conn <- get_db_connection()
  if (is.null(conn)) {
    return(FALSE)
  }
  dbDisconnect(conn)
  cat("✅ Database connection successful\n")
  return(TRUE)
}

#' Reset database tables (drop all whoop tables to allow recreation with correct schema)
#' @param confirm Set to TRUE to actually drop tables
#' @return TRUE if successful
reset_db_tables <- function(confirm = FALSE) {
  if (!confirm) {
    cat("⚠️  This will DROP all whoop data tables from the database!\n")
    cat("   Run reset_db_tables(confirm = TRUE) to proceed.\n")
    return(FALSE)
  }

  conn <- get_db_connection()
  if (is.null(conn)) {
    return(FALSE)
  }

  on.exit(dbDisconnect(conn))

  tables_to_drop <- c(
    "cycles_raw", "recovery_raw", "sleep_raw", "workouts_raw",
    "stg_cycles", "stg_recovery", "stg_sleep", "stg_workouts"
  )

  cat("🗑️  Dropping tables...\n")
  for (tbl in tables_to_drop) {
    tryCatch({
      if (dbExistsTable(conn, tbl)) {
        dbExecute(conn, sprintf("DROP TABLE %s CASCADE", tbl))
        cat(paste("   ✅ Dropped", tbl, "\n"))
      }
    }, error = function(e) {
      cat(paste("   ⚠️  Could not drop", tbl, ":", e$message, "\n"))
    })
  }

  cat("✅ Tables dropped. Run download_whoop_data_managed() to recreate.\n")
  return(TRUE)
}

#' Initialize the database tables (creates download_log only, other tables created dynamically)
#' @return TRUE if successful
init_db_tables <- function() {
  conn <- get_db_connection()
  if (is.null(conn)) {
    stop("Cannot initialize tables: database connection failed")
  }

  on.exit(dbDisconnect(conn))

  cat("🔧 Initializing database...\n")

  # Create download_log table (the only table with fixed schema)
  dbExecute(conn, "
    CREATE TABLE IF NOT EXISTS download_log (
      id SERIAL PRIMARY KEY,
      download_date TIMESTAMP WITH TIME ZONE DEFAULT NOW(),
      download_mode TEXT,
      cycles_count INTEGER,
      recovery_count INTEGER,
      sleep_count INTEGER,
      workouts_count INTEGER
    )
  ")
  cat("   ✅ download_log table ready\n")
  cat("   ℹ️  Data tables will be created dynamically based on API response\n")

  cat("✅ Database initialized\n")
  return(TRUE)
}

#' Prepare data frame for PostgreSQL by handling problematic column types
#' @param df Data frame to prepare
#' @return Cleaned data frame
prepare_df_for_db <- function(df) {
  # Convert column names to lowercase for PostgreSQL compatibility
  names(df) <- tolower(names(df))

  # Remove columns with difftime/interval types (convert to numeric hours)
  for (col in names(df)) {
    if (inherits(df[[col]], "difftime")) {
      df[[col]] <- as.numeric(df[[col]], units = "hours")
    }
    # Convert factors to character
    if (is.factor(df[[col]])) {
      df[[col]] <- as.character(df[[col]])
    }
    # Convert list columns to JSON strings
    if (is.list(df[[col]]) && !is.data.frame(df[[col]])) {
      df[[col]] <- sapply(df[[col]], function(x) {
        if (is.null(x) || length(x) == 0) NA_character_
        else jsonlite::toJSON(x, auto_unbox = TRUE)
      })
    }
  }

  return(df)
}

#' Write data frame to PostgreSQL table with upsert (dynamic table creation)
#' @param df Data frame to write
#' @param table_name Name of the table
#' @param id_col Primary key column name
#' @return Number of rows written
write_to_db <- function(df, table_name, id_col = "id") {
  if (nrow(df) == 0) {
    return(0)
  }

  conn <- get_db_connection()
  if (is.null(conn)) {
    cat("   ⚠️  Database connection failed, skipping DB write\n")
    return(0)
  }

  on.exit(dbDisconnect(conn))

  tryCatch({
    # Prepare data frame (handle problematic types, lowercase column names)
    df <- prepare_df_for_db(df)
    id_col <- tolower(id_col)

    # Check if table exists
    table_exists <- dbExistsTable(conn, table_name)

    if (!table_exists) {
      # Create table from data frame structure
      cat(paste("   📝 Creating table", table_name, "...\n"))
      dbWriteTable(conn, table_name, df, overwrite = FALSE, append = FALSE)

      # Add primary key constraint
      tryCatch({
        dbExecute(conn, sprintf("ALTER TABLE %s ADD PRIMARY KEY (\"%s\")", table_name, id_col))
      }, error = function(e) {
        cat("   ⚠️  Could not add primary key (may already exist)\n")
      })

      return(nrow(df))
    }

    # Table exists - use upsert via temp table
    temp_table <- paste0("temp_", table_name, "_", as.integer(Sys.time()))

    # Get existing table columns
    existing_cols <- dbListFields(conn, table_name)

    # Only keep columns that exist in the target table
    common_cols <- intersect(names(df), existing_cols)
    df_subset <- df[, common_cols, drop = FALSE]

    # Check for new columns and add them
    new_cols <- setdiff(names(df), existing_cols)
    if (length(new_cols) > 0) {
      cat(paste("   📝 Adding", length(new_cols), "new columns to", table_name, "\n"))
      for (new_col in new_cols) {
        col_type <- if (is.numeric(df[[new_col]])) "NUMERIC"
                    else if (is.logical(df[[new_col]])) "BOOLEAN"
                    else if (inherits(df[[new_col]], "POSIXct")) "TIMESTAMP WITH TIME ZONE"
                    else if (inherits(df[[new_col]], "Date")) "DATE"
                    else if (is.integer(df[[new_col]])) "BIGINT"
                    else "TEXT"
        tryCatch({
          dbExecute(conn, sprintf("ALTER TABLE %s ADD COLUMN \"%s\" %s", table_name, new_col, col_type))
        }, error = function(e) NULL)
      }
      # Re-fetch columns and use full df
      existing_cols <- dbListFields(conn, table_name)
      common_cols <- intersect(names(df), existing_cols)
      df_subset <- df[, common_cols, drop = FALSE]
    }

    # Write to temp table
    dbWriteTable(conn, temp_table, df_subset, temporary = TRUE, overwrite = TRUE)

    # Get column names (excluding the id for the update)
    cols <- names(df_subset)
    non_id_cols <- setdiff(cols, id_col)

    if (length(non_id_cols) == 0) {
      # Only ID column - just insert ignoring conflicts
      col_list <- paste(paste0("\"", cols, "\""), collapse = ", ")
      upsert_sql <- sprintf(
        "INSERT INTO %s (%s) SELECT %s FROM %s ON CONFLICT (%s) DO NOTHING",
        table_name, col_list, col_list, temp_table, id_col
      )
    } else {
      # Build upsert query
      col_list <- paste(paste0("\"", cols, "\""), collapse = ", ")
      update_set <- paste(sapply(non_id_cols, function(c) {
        paste0("\"", c, "\" = EXCLUDED.\"", c, "\"")
      }), collapse = ", ")

      upsert_sql <- sprintf(
        "INSERT INTO %s (%s) SELECT %s FROM %s ON CONFLICT (\"%s\") DO UPDATE SET %s",
        table_name, col_list, col_list, temp_table, id_col, update_set
      )
    }

    rows_affected <- dbExecute(conn, upsert_sql)

    # Clean up temp table
    dbExecute(conn, paste("DROP TABLE IF EXISTS", temp_table))

    return(rows_affected)
  }, error = function(e) {
    cat("   ⚠️  Error writing to database:", e$message, "\n")
    return(0)
  })
}

#' Read data from PostgreSQL table
#' @param table_name Name of the table
#' @return Data frame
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
    cat("   ⚠️  Error reading from database:", e$message, "\n")
    return(tibble())
  })
}

#' Get the latest timestamp from a database table
#' @param table_name Name of the table
#' @param timestamp_col Name of the timestamp column
#' @return ISO8601 timestamp string or NULL
get_latest_timestamp_db <- function(table_name, timestamp_col = "updated_at") {
  conn <- get_db_connection()
  if (is.null(conn)) {
    return(NULL)
  }

  on.exit(dbDisconnect(conn))

  tryCatch({
    if (!dbExistsTable(conn, table_name)) {
      return(NULL)
    }

    # Use lowercase column name for PostgreSQL
    timestamp_col_lower <- tolower(timestamp_col)
    query <- sprintf("SELECT MAX(\"%s\") as max_ts FROM %s", timestamp_col_lower, table_name)
    result <- dbGetQuery(conn, query)

    if (is.null(result$max_ts) || is.na(result$max_ts)) {
      return(NULL)
    }

    # Format as ISO8601
    return(format(result$max_ts, "%Y-%m-%dT%H:%M:%S.000Z"))
  }, error = function(e) {
    # Silently fail - will fall back to file
    return(NULL)
  })
}

# ------------------------------------------------------------------------------
# Helper Functions for Dynamic Rate Limiting
# ------------------------------------------------------------------------------

#' Get dynamic delay based on rate limit reset time
#' @param rate_info Rate limiting info containing reset time in seconds
#' @param threshold Threshold for remaining requests to trigger throttling
#' @param default_delay Default delay if reset time not available (seconds)
#' @param buffer_seconds Additional buffer to ensure rate limit has reset
#' @return Delay in seconds (0 if no delay needed)
get_dynamic_delay <- function(rate_info, threshold = 5, default_delay = 10, buffer_seconds = 2) {
  # Check if we should throttle based on remaining requests
  if (is.null(rate_info) || is.na(rate_info$remaining)) {
    return(0)
  }
  
  # Only throttle if below threshold
  if (rate_info$remaining > threshold) {
    return(0)
  }
  
  # Use actual reset time if available
  if (!is.null(rate_info$reset) && !is.na(rate_info$reset) && rate_info$reset > 0) {
    # Add small buffer to ensure rate limit has fully reset
    delay <- rate_info$reset + buffer_seconds
    
    # Cap maximum delay at 60 seconds to avoid excessive waiting
    delay <- min(delay, 60)
    
    # Ensure minimum delay of 1 second
    delay <- max(delay, 1)
    
    cat(paste("\n📊 Dynamic rate limit delay: waiting", round(delay, 1), "seconds (reset in", rate_info$reset, "seconds)\n"))
    return(delay)
  }
  
  # Fall back to default delay if reset time not available
  cat(paste("\n⚠️  Rate limit approaching: using default delay of", default_delay, "seconds\n"))
  return(default_delay)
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
#' @param start_time ISO8601 timestamp to filter records updated after this time
#' @return Combined data frame of all records
make_managed_paginated_request <- function(endpoint, limit = 25, show_rate_details = TRUE, start_time = NULL) {
  all_records <- tibble()
  next_token <- NULL
  page_count <- 0
  total_remaining <- NULL

  if (!is.null(start_time)) {
    cat(paste("🔄 Starting incremental download from", endpoint, "(after", start_time, ")\n"))
  } else {
    cat(paste("🔄 Starting full download from", endpoint, "\n"))
  }
  
  repeat {
    page_count <- page_count + 1
    cat(paste("   📄 Fetching page", page_count, "..."))
    
    params <- list(limit = limit)
    if (!is.null(next_token)) {
      params$nextToken <- next_token
    }
    if (!is.null(start_time)) {
      params$start <- start_time
    }
    
    # Smart rate limiting - only delay when approaching limits
    if (page_count > 1 && !is.null(total_remaining)) {
      # Use dynamic delay based on actual reset time
      smart_delay <- get_dynamic_delay(list(remaining = total_remaining), threshold = 5)
      if (smart_delay > 0) {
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
      smart_delay <- get_dynamic_delay(rate_info, threshold = 5)
      if (smart_delay > 0) {
        Sys.sleep(smart_delay)
      }
      
    }, error = function(e) {
      # Handle rate limiting with dynamic recovery time
      if (grepl("429", e$message)) {
        # Try to extract reset time from rate_info if available
        delay <- if (!is.null(rate_info) && !is.null(rate_info$reset) && !is.na(rate_info$reset) && rate_info$reset > 0) {
          min(rate_info$reset + 2, 60)  # Use reset time + buffer, max 60 seconds
        } else {
          10  # Default fallback
        }
        cat(paste("\n     🚫 Rate limit exceeded, waiting", delay, "seconds before retrying...\n"))
        Sys.sleep(delay)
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
# Data Download Functions (Incremental)
# ------------------------------------------------------------------------------

#' Get the latest timestamp from existing data (database first, then file)
#' @param table_name Database table name
#' @param file_path Path to the RDS file (fallback)
#' @param timestamp_col Name of the timestamp column to check
#' @return ISO8601 timestamp string or NULL if no existing data
get_latest_timestamp <- function(table_name, file_path = NULL, timestamp_col = "updated_at") {
  # Try database first
  db_timestamp <- get_latest_timestamp_db(table_name, timestamp_col)
  if (!is.null(db_timestamp)) {
    return(db_timestamp)
  }

  # Fall back to file if provided
  if (!is.null(file_path) && file.exists(file_path)) {
    tryCatch({
      existing_data <- read_rds(file_path)
      if (nrow(existing_data) == 0 || !timestamp_col %in% names(existing_data)) {
        return(NULL)
      }

      latest <- max(existing_data[[timestamp_col]], na.rm = TRUE)
      if (inherits(latest, "POSIXct")) {
        return(format(latest, "%Y-%m-%dT%H:%M:%S.000Z"))
      } else {
        return(as.character(latest))
      }
    }, error = function(e) {
      return(NULL)
    })
  }

  return(NULL)
}

#' Load existing raw data (database first, then file)
#' @param table_name Database table name
#' @param file_path Path to the RDS file (fallback)
#' @return Data frame or empty tibble
load_existing_data <- function(table_name, file_path = NULL) {
  # Try database first
  db_data <- read_from_db(table_name)
  if (nrow(db_data) > 0) {
    return(db_data)
  }

  # Fall back to file if provided
  if (!is.null(file_path) && file.exists(file_path)) {
    tryCatch({
      return(read_rds(file_path))
    }, error = function(e) {
      cat("   ⚠️  Could not load existing data:", e$message, "\n")
      return(tibble())
    })
  }

  return(tibble())
}

#' Merge new data with existing data, removing duplicates by ID
#' @param existing Existing data frame
#' @param new_data New data frame to append
#' @param id_col Column name to use for deduplication
#' @return Combined data frame with duplicates removed
merge_and_dedupe <- function(existing, new_data, id_col = "id") {
  if (nrow(new_data) == 0) {
    return(existing)
  }

  if (nrow(existing) == 0) {
    return(new_data)
  }

  # Combine and remove duplicates based on ID
  combined <- bind_rows(existing, new_data)

  if (id_col %in% names(combined)) {
    combined <- combined %>%
      distinct(across(all_of(id_col)), .keep_all = TRUE)
  }

  return(combined)
}

download_cycles_managed <- function(incremental = TRUE) {
  cat("Downloading cycles data...\n")

  existing_data <- tibble()
  start_time <- NULL

  if (incremental) {
    existing_data <- load_existing_data("cycles_raw", "data/cycles_raw.rds")
    if (nrow(existing_data) > 0) {
      start_time <- get_latest_timestamp("cycles_raw", "data/cycles_raw.rds", "updated_at")
      cat(paste("   📅 Existing data found:", nrow(existing_data), "records\n"))
      cat(paste("   📅 Fetching data updated after:", start_time, "\n"))
    }
  }

  # Build params with start filter if incremental
  cycles_raw <- make_managed_paginated_request("/cycle", start_time = start_time)

  # Merge with existing data
  if (incremental && nrow(existing_data) > 0) {
    cycles_raw <- merge_and_dedupe(existing_data, cycles_raw, "id")
    cat(paste("   📊 Merged total:", nrow(cycles_raw), "records\n"))
  }

  if (nrow(cycles_raw) > 0) {
    # Write to database
    rows_written <- write_to_db(cycles_raw, "cycles_raw", "id")
    cat(paste("   💾 Database:", rows_written, "rows written to cycles_raw\n"))

    # Also save local backup
    write_csv(cycles_raw, "data/cycles_raw.csv")
    write_rds(cycles_raw, "data/cycles_raw.rds")
  }

  return(cycles_raw)
}

download_recovery_managed <- function(incremental = TRUE) {
  cat("Downloading recovery data...\n")

  existing_data <- tibble()
  start_time <- NULL

  if (incremental) {
    existing_data <- load_existing_data("recovery_raw", "data/recovery_raw.rds")
    if (nrow(existing_data) > 0) {
      start_time <- get_latest_timestamp("recovery_raw", "data/recovery_raw.rds", "updated_at")
      cat(paste("   📅 Existing data found:", nrow(existing_data), "records\n"))
      cat(paste("   📅 Fetching data updated after:", start_time, "\n"))
    }
  }

  recovery_raw <- make_managed_paginated_request("/recovery", start_time = start_time)

  if (incremental && nrow(existing_data) > 0) {
    recovery_raw <- merge_and_dedupe(existing_data, recovery_raw, "cycle_id")
    cat(paste("   📊 Merged total:", nrow(recovery_raw), "records\n"))
  }

  if (nrow(recovery_raw) > 0) {
    # Write to database
    rows_written <- write_to_db(recovery_raw, "recovery_raw", "cycle_id")
    cat(paste("   💾 Database:", rows_written, "rows written to recovery_raw\n"))

    # Also save local backup
    write_csv(recovery_raw, "data/recovery_raw.csv")
    write_rds(recovery_raw, "data/recovery_raw.rds")
  }

  return(recovery_raw)
}

download_sleep_managed <- function(incremental = TRUE) {
  cat("Downloading sleep data...\n")

  existing_data <- tibble()
  start_time <- NULL

  if (incremental) {
    existing_data <- load_existing_data("sleep_raw", "data/sleep_raw.rds")
    if (nrow(existing_data) > 0) {
      start_time <- get_latest_timestamp("sleep_raw", "data/sleep_raw.rds", "updated_at")
      cat(paste("   📅 Existing data found:", nrow(existing_data), "records\n"))
      cat(paste("   📅 Fetching data updated after:", start_time, "\n"))
    }
  }

  sleep_raw <- make_managed_paginated_request("/activity/sleep", start_time = start_time)

  if (incremental && nrow(existing_data) > 0) {
    sleep_raw <- merge_and_dedupe(existing_data, sleep_raw, "id")
    cat(paste("   📊 Merged total:", nrow(sleep_raw), "records\n"))
  }

  if (nrow(sleep_raw) > 0) {
    # Write to database
    rows_written <- write_to_db(sleep_raw, "sleep_raw", "id")
    cat(paste("   💾 Database:", rows_written, "rows written to sleep_raw\n"))

    # Also save local backup
    write_csv(sleep_raw, "data/sleep_raw.csv")
    write_rds(sleep_raw, "data/sleep_raw.rds")
  }

  return(sleep_raw)
}

download_workouts_managed <- function(incremental = TRUE) {
  cat("Downloading workout data...\n")

  existing_data <- tibble()
  start_time <- NULL

  if (incremental) {
    existing_data <- load_existing_data("workouts_raw", "data/workouts_raw.rds")
    if (nrow(existing_data) > 0) {
      start_time <- get_latest_timestamp("workouts_raw", "data/workouts_raw.rds", "updated_at")
      cat(paste("   📅 Existing data found:", nrow(existing_data), "records\n"))
      cat(paste("   📅 Fetching data updated after:", start_time, "\n"))
    }
  }

  workouts_raw <- make_managed_paginated_request("/activity/workout", start_time = start_time)

  if (incremental && nrow(existing_data) > 0) {
    workouts_raw <- merge_and_dedupe(existing_data, workouts_raw, "id")
    cat(paste("   📊 Merged total:", nrow(workouts_raw), "records\n"))
  }

  if (nrow(workouts_raw) > 0) {
    # Write to database
    rows_written <- write_to_db(workouts_raw, "workouts_raw", "id")
    cat(paste("   💾 Database:", rows_written, "rows written to workouts_raw\n"))

    # Also save local backup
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

transform_workouts <- function(df) {
  if (nrow(df) == 0) return(df)
  
  df <- replace_periods(df)
  
  # Convert zone durations from milliseconds to minutes
  zone_cols <- grep("zone_duration_zone", names(df), value = TRUE)
  df[zone_cols] <- lapply(df[zone_cols], function(x) x / 60000)  # Convert milliseconds to minutes
  names(df) <- gsub("_milli$", "_min", names(df))
  
  df <- df %>%
    rename_with(~case_when(
      .x == "id" ~ "workout_id",
      .x == "created_at" ~ "created_ts",
      .x == "updated_at" ~ "updated_ts",
      .x == "start" ~ "workout_start_ts",
      .x == "end" ~ "workout_end_ts",
      .x == "score_strain" ~ "strain",
      .x == "score_average_heart_rate" ~ "average_heart_rate",
      .x == "score_max_heart_rate" ~ "max_heart_rate",
      .x == "score_kilojoule" ~ "kilojoule",
      .x == "score_percent_recorded" ~ "percent_recorded",
      .x == "score_distance_meter" ~ "distance_meter",
      .x == "score_altitude_gain_meter" ~ "altitude_gain_meter",
      .x == "score_altitude_change_meter" ~ "altitude_change_meter",
      TRUE ~ .x
    ))
  
  ts_cols <- grep("_ts$", names(df), value = TRUE)
  df[ts_cols] <- lapply(df[ts_cols], ymd_hms)
  
  df %>%
    mutate(
      date = as.Date(workout_start_ts),
      Period = if_else(date < as.Date("2024-06-15"), "Before", "After"),
      days_since = as.numeric(date - as.Date("2024-06-15")),
      ex_duration_min = as.numeric(difftime(workout_end_ts, workout_start_ts, units = "mins")),
      distance_miles = distance_meter * 0.000621371
    ) %>%
    {if("average_heart_rate" %in% names(.)) filter(., average_heart_rate > 0) else .} %>%
    select(order(names(.)))
}

# ------------------------------------------------------------------------------
# Main Download Function with Managed OAuth
# ------------------------------------------------------------------------------

#' Download all Whoop data with managed OAuth authentication
#' @param check_token_first Check and display token status before starting
#' @param incremental If TRUE, only download new data and append to existing. If FALSE, download all data.
#' @return List containing all downloaded data
download_whoop_data_managed <- function(check_token_first = TRUE, incremental = TRUE) {

  cat("=== Whoop Data Download with Managed OAuth ===\n")

  if (incremental) {
    cat("📥 Mode: INCREMENTAL (downloading new data only)\n")
  } else {
    cat("📥 Mode: FULL (downloading all data)\n")
  }

  # Initialize database tables
  cat("\n🔧 Checking database connection and tables...\n")
  tryCatch({
    init_db_tables()
  }, error = function(e) {
    cat("⚠️  Database initialization failed:", e$message, "\n")
    cat("   Continuing with local file storage only.\n")
  })

  if (check_token_first) {
    print_token_status()
  }

  cat("Starting data download...\n")
  cat(paste("Timestamp:", Sys.time(), "\n\n"))

  # Download raw data - no delays between endpoints for speed
  cycles_raw <- download_cycles_managed(incremental = incremental)
  recovery_raw <- download_recovery_managed(incremental = incremental)
  sleep_raw <- download_sleep_managed(incremental = incremental)
  workouts_raw <- download_workouts_managed(incremental = incremental)
  
  # Transform data
  cat("\nTransforming data...\n")
  stg_cycles <- transform_cycles(cycles_raw)
  stg_recovery <- transform_recovery(recovery_raw)
  
  if("user_calibrating" %in% names(stg_recovery)) {
    stg_recovery <- stg_recovery %>% filter(!user_calibrating)
  }
  
  stg_sleep <- transform_sleep(sleep_raw)
  stg_workouts <- transform_workouts(workouts_raw)
  
  # Add respiratory rate rolling median to sleep data
  if ("respiratory_rate" %in% names(stg_sleep)) {
    stg_sleep <- stg_sleep %>%
      arrange(date) %>%
      mutate(resp_roll = rollapply(respiratory_rate, width = 7, FUN = median, fill = NA, align = "right"))
  }
  
  # Save processed data to database
  cat("Saving processed data to database...\n")

  tryCatch({
    rows <- write_to_db(stg_cycles, "stg_cycles", "cycle_id")
    cat(paste("   💾 stg_cycles:", rows, "rows\n"))
  }, error = function(e) cat("   ⚠️  stg_cycles write failed\n"))

  tryCatch({
    rows <- write_to_db(stg_recovery, "stg_recovery", "cycle_id")
    cat(paste("   💾 stg_recovery:", rows, "rows\n"))
  }, error = function(e) cat("   ⚠️  stg_recovery write failed\n"))

  tryCatch({
    rows <- write_to_db(stg_sleep, "stg_sleep", "sleep_id")
    cat(paste("   💾 stg_sleep:", rows, "rows\n"))
  }, error = function(e) cat("   ⚠️  stg_sleep write failed\n"))

  tryCatch({
    rows <- write_to_db(stg_workouts, "stg_workouts", "workout_id")
    cat(paste("   💾 stg_workouts:", rows, "rows\n"))
  }, error = function(e) cat("   ⚠️  stg_workouts write failed\n"))

  # Save local backups
  cat("Saving local backup files...\n")
  write_rds(stg_recovery, "data/stg_recovery.rds")
  write_csv(stg_recovery, "data/stg_recovery.csv")
  write_rds(stg_cycles, "data/stg_cycles.rds")
  write_csv(stg_cycles, "data/stg_cycles.csv")
  write_rds(stg_sleep, "data/stg_sleep.rds")
  write_csv(stg_sleep, "data/stg_sleep.csv")
  write_rds(stg_workouts, "data/stg_workouts.rds")
  write_csv(stg_workouts, "data/stg_workouts.csv")

  # Save timestamp
  write_lines(as.character(Sys.time()), "data/last_update.txt")
  
  # Create summary
  summary_info <- list(
    download_date = Sys.time(),
    method = "Managed OAuth 2.0",
    download_mode = if(incremental) "incremental" else "full",
    cycles_count = nrow(stg_cycles),
    recovery_count = nrow(stg_recovery),
    sleep_count = nrow(stg_sleep),
    workouts_count = nrow(workouts_raw),
    token_status = get_token_status()
  )
  
  write_json(summary_info, "data/download_summary.json", pretty = TRUE)
  
  # Log download to database
  tryCatch({
    conn <- get_db_connection()
    if (!is.null(conn)) {
      dbExecute(conn, sprintf(
        "INSERT INTO download_log (download_mode, cycles_count, recovery_count, sleep_count, workouts_count) VALUES ('%s', %d, %d, %d, %d)",
        summary_info$download_mode,
        summary_info$cycles_count,
        summary_info$recovery_count,
        summary_info$sleep_count,
        summary_info$workouts_count
      ))
      dbDisconnect(conn)
    }
  }, error = function(e) NULL)

  cat("\n📊 === Download Summary ===\n")
  cat(paste("📈 Cycles:", summary_info$cycles_count, "\n"))
  cat(paste("💚 Recovery entries:", summary_info$recovery_count, "\n"))
  cat(paste("😴 Sleep entries:", summary_info$sleep_count, "\n"))
  cat(paste("💪 Workout entries:", summary_info$workouts_count, "\n"))
  cat(paste("💾 Data saved to: PostgreSQL + data/\n"))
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
    workouts = stg_workouts,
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
  cat("1. setup_whoop_oauth()                        # First-time setup\n")
  cat("2. test_db_connection()                       # Test PostgreSQL connection\n")
  cat("3. download_whoop_data_managed()              # Download new data (incremental)\n")
  cat("4. download_whoop_data_managed(incremental=FALSE) # Download all data (full refresh)\n")
  cat("5. print_token_status()                       # Check token status\n\n")
  cat("Database functions:\n")
  cat("- test_db_connection()           # Test database connection\n")
  cat("- init_db_tables()               # Initialize database tables\n")
  cat("- read_from_db('table_name')     # Read data from database\n")
  cat("- reset_db_tables(confirm=TRUE)  # Drop all tables to recreate\n\n")
  cat("Advanced functions:\n")
  cat("- get_valid_access_token()       # Get current valid token\n")
  cat("- complete_oauth_flow()          # Manual OAuth flow\n")
  cat("- clear_tokens()                 # Clear stored tokens\n\n")
}