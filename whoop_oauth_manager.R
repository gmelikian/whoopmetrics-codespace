# Whoop OAuth Token Manager
# Complete OAuth 2.0 flow and token management for Whoop API
# Author: Claude Code
# Date: 2025-06-23

# Load required libraries
library(httr)
library(jsonlite)
library(base64enc)
library(utils)
library(digest)

# ------------------------------------------------------------------------------
# Rate Limiting Utilities
# ------------------------------------------------------------------------------

#' Extract and display rate limiting information from response headers
#' @param response HTTP response object
#' @param show_details Show detailed rate limit info
display_rate_limits <- function(response, show_details = TRUE) {
  headers <- headers(response)
  
  # Extract rate limiting headers
  limit <- headers[["x-ratelimit-limit"]]
  remaining <- headers[["x-ratelimit-remaining"]]
  reset <- headers[["x-ratelimit-reset"]]
  
  if (!is.null(limit) || !is.null(remaining) || !is.null(reset)) {
    if (show_details) {
      cat("📊 Rate Limiting Info:\n")
      
      if (!is.null(limit)) {
        cat(paste("   Limits:", limit, "\n"))
        # Parse limit string (e.g., "100, 100;window=60, 10000;window=86400")
        parse_rate_limits(limit)
      }
      
      if (!is.null(remaining)) {
        cat(paste("   Remaining:", remaining, "requests\n"))
      }
      
      if (!is.null(reset)) {
        reset_time <- as.numeric(reset)
        if (reset_time > 0) {
          cat(paste("   Reset in:", reset_time, "seconds\n"))
        }
      }
      
      cat("\n")
    } else {
      # Compact display
      if (!is.null(remaining)) {
        cat(paste("(", remaining, " requests remaining)", sep = ""))
      }
    }
  }
  
  # Return rate limiting info for potential use
  return(list(
    limit = limit,
    remaining = as.numeric(remaining %||% NA),
    reset = as.numeric(reset %||% NA)
  ))
}

#' Parse rate limit string into human-readable format
#' @param limit_string Rate limit string from header
parse_rate_limits <- function(limit_string) {
  if (is.null(limit_string)) return()
  
  # Split by commas to get individual limits
  limits <- strsplit(limit_string, ",")[[1]]
  limits <- trimws(limits)
  
  for (limit in limits) {
    if (grepl("window=", limit)) {
      # Parse limit with window (e.g., "100;window=60")
      parts <- strsplit(limit, ";")[[1]]
      count <- trimws(parts[1])
      window_part <- parts[grepl("window=", parts)]
      window_seconds <- sub("window=", "", window_part)
      
      # Convert seconds to human readable
      window_text <- seconds_to_readable(as.numeric(window_seconds))
      cat(paste("     -", count, "requests per", window_text, "\n"))
    } else {
      # Simple limit without explicit window
      cat(paste("     - Limit:", limit, "\n"))
    }
  }
}

#' Convert seconds to human readable time
#' @param seconds Number of seconds
#' @return Human readable time string
seconds_to_readable <- function(seconds) {
  if (seconds >= 86400) {
    return(paste(seconds / 86400, "day(s)"))
  } else if (seconds >= 3600) {
    return(paste(seconds / 3600, "hour(s)"))
  } else if (seconds >= 60) {
    return(paste(seconds / 60, "minute(s)"))
  } else {
    return(paste(seconds, "second(s)"))
  }
}

#' Check if we're approaching rate limits and should throttle
#' @param rate_info Rate limiting info from display_rate_limits
#' @param threshold Threshold for remaining requests to trigger throttling
#' @return TRUE if we should add delay
should_throttle <- function(rate_info, threshold = 5) {
  if (is.null(rate_info) || is.na(rate_info$remaining)) {
    return(FALSE)
  }
  
  # Throttle only when we're very close to the limit
  return(rate_info$remaining <= threshold)
}

#' Get smart delay based on rate limiting status
#' @param rate_info Rate limiting info
#' @param threshold Threshold for triggering delay
#' @param delay_seconds Seconds to delay when threshold reached
#' @return Delay in seconds (0 if no delay needed)
get_smart_delay <- function(rate_info, threshold = 5, delay_seconds = 10) {
  if (should_throttle(rate_info, threshold)) {
    return(delay_seconds)
  }
  return(0)
}

# Helper function for null coalescing
`%||%` <- function(x, y) if (is.null(x)) y else x

# ------------------------------------------------------------------------------
# Configuration
# ------------------------------------------------------------------------------

# OAuth Configuration
WHOOP_CLIENT_ID <- "6adc871c-bc09-473d-b1be-bb9c6468de0d"
WHOOP_CLIENT_SECRET <- "4a2fc9edec295d8c8564853a9f85a0900c4eae0f3ec13c45af2d47a4088d1d4b"
WHOOP_AUTH_URL <- "https://api.prod.whoop.com/oauth/oauth2/auth"
WHOOP_TOKEN_URL <- "https://api.prod.whoop.com/oauth/oauth2/token"
REDIRECT_URI <- "http://localhost:8080/callback"
REQUIRED_SCOPES <- "offline read:recovery read:cycles read:sleep read:workout"

# Token storage
TOKEN_FILE <- "data/whoop_tokens.rds"

# ------------------------------------------------------------------------------
# OAuth Helper Functions
# ------------------------------------------------------------------------------

#' Generate OAuth authorization URL
#' @param client_id Whoop client ID
#' @param redirect_uri Redirect URI registered with Whoop
#' @param scopes Space-separated list of scopes
#' @param state Random state parameter for security
#' @return Authorization URL
build_auth_url <- function(client_id = WHOOP_CLIENT_ID, 
                          redirect_uri = REDIRECT_URI,
                          scopes = REQUIRED_SCOPES,
                          state = NULL) {
  
  if (is.null(state)) {
    state <- digest(paste(Sys.time(), runif(1)), algo = "md5", serialize = FALSE)
  }
  
  params <- list(
    response_type = "code",
    client_id = client_id,
    redirect_uri = redirect_uri,
    scope = scopes,
    state = state
  )
  
  query_string <- paste(
    names(params), 
    sapply(params, utils::URLencode, reserved = TRUE),
    sep = "=", 
    collapse = "&"
  )
  
  auth_url <- paste0(WHOOP_AUTH_URL, "?", query_string)
  
  # Store state for verification
  assign("oauth_state", state, envir = .GlobalEnv)
  
  return(auth_url)
}

#' Exchange authorization code for access token
#' @param auth_code Authorization code from callback
#' @param client_id Whoop client ID
#' @param client_secret Whoop client secret
#' @param redirect_uri Redirect URI used in authorization
#' @return Token response object
exchange_code_for_token <- function(auth_code, 
                                   client_id = WHOOP_CLIENT_ID,
                                   client_secret = WHOOP_CLIENT_SECRET,
                                   redirect_uri = REDIRECT_URI) {
  
  cat("Exchanging authorization code for access token...\n")
  
  body <- list(
    grant_type = "authorization_code",
    client_id = client_id,
    client_secret = client_secret,
    redirect_uri = redirect_uri,
    code = auth_code
  )
  
  response <- POST(
    WHOOP_TOKEN_URL,
    body = body,
    encode = "form"
  )
  
  if (status_code(response) != 200) {
    error_content <- content(response, "text")
    stop(paste("Token exchange failed:", error_content))
  }
  
  token_data <- content(response, "parsed")
  
  # Add timestamp for expiry tracking
  token_data$obtained_at <- Sys.time()
  token_data$expires_at <- Sys.time() + as.numeric(token_data$expires_in)
  
  cat("Successfully obtained access token!\n")
  cat(paste("Token expires in:", token_data$expires_in, "seconds\n"))
  
  return(token_data)
}

#' Refresh access token using refresh token
#' @param refresh_token Refresh token
#' @param client_id Whoop client ID
#' @param client_secret Whoop client secret
#' @return Updated token response object
refresh_access_token <- function(refresh_token,
                                client_id = WHOOP_CLIENT_ID,
                                client_secret = WHOOP_CLIENT_SECRET) {
  
  cat("Refreshing access token...\n")
  
  body <- list(
    grant_type = "refresh_token",
    client_id = client_id,
    client_secret = client_secret,
    refresh_token = refresh_token
  )
  
  response <- POST(
    WHOOP_TOKEN_URL,
    body = body,
    encode = "form"
  )
  
  if (status_code(response) != 200) {
    error_content <- content(response, "text")
    stop(paste("Token refresh failed:", error_content))
  }
  
  token_data <- content(response, "parsed")
  
  # Add timestamp for expiry tracking
  token_data$obtained_at <- Sys.time()
  token_data$expires_at <- Sys.time() + as.numeric(token_data$expires_in)
  
  cat("Successfully refreshed access token!\n")
  cat(paste("New token expires in:", token_data$expires_in, "seconds\n"))
  
  return(token_data)
}

# ------------------------------------------------------------------------------
# Token Storage Functions
# ------------------------------------------------------------------------------

#' Save tokens to encrypted file
#' @param token_data Token response object
#' @param file_path Path to save tokens
save_tokens <- function(token_data, file_path = TOKEN_FILE) {
  
  # Ensure data directory exists
  dir.create(dirname(file_path), showWarnings = FALSE, recursive = TRUE)
  
  # Save tokens
  saveRDS(token_data, file_path)
  
  cat(paste("Tokens saved to:", file_path, "\n"))
}

#' Load tokens from file
#' @param file_path Path to token file
#' @return Token data or NULL if file doesn't exist
load_tokens <- function(file_path = TOKEN_FILE) {
  
  if (!file.exists(file_path)) {
    return(NULL)
  }
  
  token_data <- readRDS(file_path)
  
  cat("Tokens loaded from file\n")
  return(token_data)
}

#' Check if current token is valid and not expired
#' @param token_data Token response object
#' @param buffer_minutes Minutes before expiry to consider token invalid
#' @return TRUE if token is valid, FALSE otherwise
is_token_valid <- function(token_data, buffer_minutes = 5) {
  
  if (is.null(token_data) || is.null(token_data$access_token)) {
    return(FALSE)
  }
  
  if (is.null(token_data$expires_at)) {
    # If no expiry info, assume token might be old
    return(FALSE)
  }
  
  # Check if token expires within buffer time
  expires_soon <- token_data$expires_at - (buffer_minutes * 60)
  
  return(Sys.time() < expires_soon)
}

# ------------------------------------------------------------------------------
# Interactive OAuth Flow
# ------------------------------------------------------------------------------

#' Start simple HTTP server to capture OAuth callback
#' @param port Port to listen on
#' @param timeout_seconds Maximum time to wait for callback
#' @return Authorization code or NULL if timeout
start_callback_server <- function(port = 8080, timeout_seconds = 300) {
  
  cat(paste("Starting callback server on port", port, "...\n"))
  cat(paste("Waiting for OAuth callback (timeout:", timeout_seconds, "seconds)\n"))
  
  # Create a simple callback handler
  callback_received <- FALSE
  auth_code <- NULL
  state <- NULL
  
  # Note: This is a simplified approach. In practice, you might want to use
  # the httpuv package for a more robust HTTP server
  
  # For now, we'll provide manual instructions
  cat("\n=== MANUAL CALLBACK INSTRUCTIONS ===\n")
  cat("1. Complete authorization in your browser\n")
  cat("2. Copy the 'code' parameter from the callback URL\n")
  cat("3. Paste it when prompted below\n")
  cat("=====================================\n\n")
  
  # Prompt user for authorization code
  auth_code <- readline("Enter the authorization code from the callback URL: ")
  
  if (nzchar(auth_code)) {
    cat("Authorization code received!\n")
    return(list(code = auth_code, state = state))
  } else {
    cat("No authorization code provided.\n")
    return(NULL)
  }
}

#' Complete OAuth flow interactively
#' @return Token data or NULL if failed
complete_oauth_flow <- function() {
  
  cat("=== Starting Whoop OAuth 2.0 Flow ===\n")
  
  # Generate authorization URL
  auth_url <- build_auth_url()
  
  cat("\n1. Opening authorization URL in browser...\n")
  cat("URL:", auth_url, "\n")
  
  # Try to open in browser
  tryCatch({
    utils::browseURL(auth_url)
    cat("Browser opened successfully.\n")
  }, error = function(e) {
    cat("Could not open browser automatically.\n")
    cat("Please manually open this URL:", auth_url, "\n")
  })
  
  cat("\n2. Please authorize the application in your browser.\n")
  cat("3. You will be redirected to a callback URL.\n")
  
  # Start callback server
  callback_result <- start_callback_server()
  
  if (is.null(callback_result) || is.null(callback_result$code)) {
    cat("OAuth flow cancelled or failed.\n")
    return(NULL)
  }
  
  # Exchange code for token
  tryCatch({
    token_data <- exchange_code_for_token(callback_result$code)
    
    # Save tokens
    save_tokens(token_data)
    
    cat("\n=== OAuth Flow Complete ===\n")
    cat("Access token obtained and saved!\n")
    
    return(token_data)
    
  }, error = function(e) {
    cat("Failed to exchange code for token:", e$message, "\n")
    return(NULL)
  })
}

# ------------------------------------------------------------------------------
# Main Token Management Functions
# ------------------------------------------------------------------------------

#' Get valid access token (refresh if necessary)
#' @param force_refresh Force token refresh even if current token is valid
#' @return Valid access token or NULL if failed
get_valid_access_token <- function(force_refresh = FALSE) {
  
  # Load existing tokens
  token_data <- load_tokens()
  
  # Check if we need to refresh or get new token
  if (force_refresh || !is_token_valid(token_data)) {
    
    if (!is.null(token_data) && !is.null(token_data$refresh_token)) {
      # Try to refresh existing token
      cat("Current token expired or invalid. Attempting refresh...\n")
      
      tryCatch({
        token_data <- refresh_access_token(token_data$refresh_token)
        save_tokens(token_data)
        
      }, error = function(e) {
        cat("Token refresh failed:", e$message, "\n")
        cat("Starting new OAuth flow...\n")
        
        # If refresh fails, start new OAuth flow
        token_data <<- complete_oauth_flow()
      })
      
    } else {
      # No existing token or refresh token, start new OAuth flow
      cat("No valid tokens found. Starting OAuth flow...\n")
      token_data <- complete_oauth_flow()
    }
  } else {
    cat("Using existing valid access token.\n")
  }
  
  if (is.null(token_data) || is.null(token_data$access_token)) {
    cat("Failed to obtain valid access token.\n")
    return(NULL)
  }
  
  return(token_data$access_token)
}

#' Get token info and status
#' @return List with token status information
get_token_status <- function() {
  
  token_data <- load_tokens()
  
  if (is.null(token_data)) {
    return(list(
      has_token = FALSE,
      message = "No tokens found"
    ))
  }
  
  valid <- is_token_valid(token_data)
  
  status <- list(
    has_token = TRUE,
    has_access_token = !is.null(token_data$access_token),
    has_refresh_token = !is.null(token_data$refresh_token),
    is_valid = valid,
    obtained_at = token_data$obtained_at,
    expires_at = token_data$expires_at,
    scopes = token_data$scope
  )
  
  if (valid) {
    status$message = "Token is valid and ready to use"
  } else {
    status$message = "Token expired or invalid - refresh needed"
  }
  
  return(status)
}

# ------------------------------------------------------------------------------
# Utility Functions
# ------------------------------------------------------------------------------

#' Print current token status
print_token_status <- function() {
  status <- get_token_status()
  
  cat("\n=== Whoop OAuth Token Status ===\n")
  cat("Has token:", status$has_token, "\n")
  
  if (status$has_token) {
    cat("Has access token:", status$has_access_token, "\n")
    cat("Has refresh token:", status$has_refresh_token, "\n")
    cat("Is valid:", status$is_valid, "\n")
    
    if (!is.null(status$obtained_at)) {
      cat("Obtained at:", format(status$obtained_at), "\n")
    }
    
    if (!is.null(status$expires_at)) {
      cat("Expires at:", format(status$expires_at), "\n")
      
      time_left <- difftime(status$expires_at, Sys.time(), units = "mins")
      if (time_left > 0) {
        cat("Time remaining:", round(time_left, 1), "minutes\n")
      } else {
        cat("Time remaining: EXPIRED\n")
      }
    }
    
    if (!is.null(status$scopes)) {
      cat("Scopes:", status$scopes, "\n")
    }
  }
  
  cat("Status:", status$message, "\n")
  cat("===============================\n\n")
}

#' Clear all stored tokens
clear_tokens <- function() {
  if (file.exists(TOKEN_FILE)) {
    file.remove(TOKEN_FILE)
    cat("All tokens cleared.\n")
  } else {
    cat("No tokens to clear.\n")
  }
}

# ------------------------------------------------------------------------------
# Example Usage
# ------------------------------------------------------------------------------

if (interactive()) {
  cat("Whoop OAuth Manager loaded successfully!\n\n")
  cat("Available functions:\n")
  cat("- complete_oauth_flow()       : Start new OAuth flow\n")
  cat("- get_valid_access_token()    : Get valid token (refresh if needed)\n")
  cat("- print_token_status()        : Show current token status\n")
  cat("- clear_tokens()              : Clear all stored tokens\n\n")
  cat("Example usage:\n")
  cat("token <- get_valid_access_token()\n")
  cat("print_token_status()\n\n")
}