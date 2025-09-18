# Load required packages
library(httr)
library(jsonlite)
library(dplyr)
library(purrr)
library(lubridate)
library(dotenv)
library(zoo)
library(readr)


cur_dir <- getwd()
setwd("/Users/gmelikian/Documents/r projects/whoop /")
# ------------------------------------------------------------------------------
# 1. Authentication ------------------------------------------------------------
# ------------------------------------------------------------------------------
whoop_authentication <- function(username, password) {
  url <- "https://api-7.whoop.com/oauth/token"
  body <- list(
    issueRefresh = FALSE,
    password     = password,
    username     = username,
    grant_type   = "password"
  )
  resp <- POST(url, body = body, encode = "json")
  if (resp$status_code != 200) {
    stop("Authentication failed: ", content(resp, "text"))
  }
  data <- content(resp, as = "parsed", simplifyVector = TRUE)
  message("User Authenticated")
  data$access_token
}

# ------------------------------------------------------------------------------
# 2. Pagination Helper ---------------------------------------------------------
# ------------------------------------------------------------------------------
# flatten_whoop_list <- function(lst) {
#   # load dplyr for bind_rows()
#   if (!requireNamespace("dplyr", quietly=TRUE)) stop("need dplyr")
#   # figure out how many fields per block
#   uniq_names    <- unique(names(lst))
#   group_size    <- length(uniq_names)      # e.g. 7: cycle_id, sleep_id, …, score
#   n_groups      <- length(lst) / group_size
#   if (n_groups != floor(n_groups)) stop("list length not a multiple of ", group_size)
#   
#   # atomic columns are everything except the data.frame element "score"
#   atomic_names  <- setdiff(uniq_names, "score")
#   
#   # split into sub‑lists of length `group_size`
#   chunks <- split(lst, rep(seq_len(n_groups), each = group_size))
#   
#   # for each chunk, bind the atomic vectors and the inner score table
#   df_list <- lapply(chunks, function(ch) {
#     # atomic piece → data.frame of 6 cols
#     df1 <- as.data.frame(ch[atomic_names], stringsAsFactors = FALSE)
#     # score piece → already a data.frame of 6 cols
#     df2 <- ch[["score"]]
#     # combine side by side
#     cbind(df1, df2)
#   })
#   
#   # stack them
#   dplyr::bind_rows(df_list)
# }
#https://api.myteslamate.com/api/1/vehicles?token=uucf1oj82l-tk7ty8zryl-dhtbuxtwrc-mwjuvftuvb&bypass=62a9c09e66e45d535afbcf15e18c2d10

make_paginated_request <- function(url, headers) {
  all_records <- dplyr::tibble()  
  #all_records <- list()
  params <- list()
  
  repeat {
    resp <- GET(url, add_headers(.headers = headers), query = params)
    # data <- content(resp, as = "parsed", simplifyVector = TRUE)
    data <- jsonlite::fromJSON(httr::content(resp, as = "text"), flatten = TRUE)
    
    # collect this page's records
    #all_records <- append(all_records, data$records)
    all_records <- dplyr::bind_rows(all_records, data$records)
    
    # check for next_token
    if (!is.null(data$next_token) && nzchar(data$next_token)) {
      params$nextToken <- data$next_token
      message("next_token: ", data$next_token)
    } else {
      break
    }
  }
  
  #df <- flatten_whoop_list(all_records)
  df <- all_records
  message("Returning ", nrow(df), " records")
  df
}

# make_paginated_request <- function(url, headers) {
#   all_records <- list()
#   params <- list()
#   
#   repeat {
#     resp <- GET(url, add_headers(.headers = headers), query = params)
#     data <- content(resp, as = "parsed", simplifyVector = TRUE)
#     
#     # collect this page's records
#     all_records <- append(all_records, data$records)
#     
#     # check for next_token
#     if (!is.null(data$next_token) && nzchar(data$next_token)) {
#       params$nextToken <- data$next_token
#       message("next_token: ", data$next_token)
#     } else {
#       break
#     }
#   }
#   
#   df <- flatten_whoop_list(all_records)
#   message("Returning ", nrow(df), " records")
#   df
# }

# ------------------------------------------------------------------------------
# 3. Column Renaming Helpers ---------------------------------------------------
# ------------------------------------------------------------------------------
replace_periods <- function(df) {
  names(df) <- gsub("\\.", "_", names(df))
  df
}

# ------------------------------------------------------------------------------
# 4. Transformation Functions -------------------------------------------------
# ------------------------------------------------------------------------------
transform_sleep <- function(df) {
  df <- replace_periods(df)
  # convert 'milli' columns to hours
  milli_cols <- grep("milli", names(df), value = TRUE)
  df[milli_cols] <- lapply(df[milli_cols], function(x) x / 36e3)
  names(df) <- gsub("milli", "hrs", names(df))
  
  df %>% 
    rename(
      sleep_id        = id,
      created_ts      = created_at,
      updated_ts      = updated_at,
      sleep_start_ts  = start,
      sleep_end_ts    = end
    ) %>% 
    mutate(across(ends_with("_ts"), lubridate::ymd_hms),
           date= as.Date(created_ts),
           Period = if_else(date < as.Date("2024-06-15"), "Before", "After")) %>%
    rename_with(~sub("^score_", "", .x)) %>% 
    select(order(names(.)))
}


transform_workouts <- function(df, lookup) {
  df <- replace_periods(df)
  # convert 'milli' columns to minutes
  milli_cols <- grep("milli", names(df), value = TRUE)
  df[milli_cols] <- lapply(df[milli_cols], function(x) x / 60e3)
  names(df) <- gsub("milli", "mins", names(df))
  
  df <- df %>% 
    rename(
      workout_id       = id,
      created_ts       = created_at,
      updated_ts       = updated_at,
      workout_start_ts = start,
      workout_end_ts   = end
    ) %>% 
    mutate(
      workout_sport_name = lookup[ as.character(sport_id) ],
      date = as.Date(ymd_hms(workout_start_ts)),
      Period = if_else(date < as.Date("2024-06-15"), "Before", "After"),
      across(ends_with("_ts"), lubridate::ymd_hms),
      ex_duration_min = as.numeric((workout_end_ts - workout_start_ts)/60)) %>% 
    #select(-score) %>% 
    rename_with(~sub("^score_", "", .x),
                ex_kj = kilojoule) %>% 
    select(order(names(.)))
  
  
  df
}

transform_cycles <- function(df) {
  df <- replace_periods(df)
  df <- df %>% 
    rename(
      cycle_id           = id,
      cycle_start_ts     = start,
      cycle_end_ts       = end,
      created_ts         = created_at,
      updated_ts         = updated_at,
      strain       =      score_strain,
      kilojoule    =  score_kilojoule,
      average_heart_rate = score_average_heart_rate,
      max_heart_rate = score_max_heart_rate
    )
  # parse timestamps
  ts_cols <- grep("_ts$", names(df), value = TRUE)
  df[ts_cols] <- lapply(df[ts_cols], ymd_hms)
  
  df %>% 
    mutate(
      date= as.Date(ymd_hms(cycle_start_ts)),
      Period = if_else(date < as.Date("2024-06-15"), "Before", "After"),
      cycle_length_timedelta = cycle_end_ts - cycle_start_ts,
      cycle_length_hours     = as.numeric(difftime(cycle_end_ts, cycle_start_ts, units = "hours"))
    ) %>% 
    filter(average_heart_rate > 0) %>% 
    select(order(names(.))) 
  
}

transform_recovery <- function(df) {
  df <- replace_periods(df)
  df <- df %>%
    rename(
      created_ts           = created_at,
      updated_ts           = updated_at,
      user_calibrating     = score_user_calibrating,
      recovery_score       = score_recovery_score,
      resting_heart_rate   = score_resting_heart_rate,
      hrv                  = score_hrv_rmssd_milli,
      spo2_percentage      = score_spo2_percentage,
      skin_temp_celsius    = score_skin_temp_celsius
    )
  df <- df %>%
    mutate(
      created_ts = ymd_hms(created_ts),
      updated_ts = ymd_hms(updated_ts),
      date = as.Date(ymd_hms(created_ts)),
      lnhrv = log(hrv),
      hrv_baseline = rollapply(
        hrv,
        width = 7,
        FUN = mean,
        fill = NA,
        align = "right",
        na.rm = TRUE
      ),
      lnhrv_baseline = rollapply(
        lnhrv,
        width = 7,
        FUN = mean,
        fill = NA,
        align = "right",
        na.rm = T
      ),
      Period = if_else(date < as.Date("2024-06-15"), "Before", "After"),
      hrv_ratio = hrv / hrv_baseline,
      hrv_cv = 100 * rollapply(
        hrv,
        width = 7,
        FUN = function(x)
          sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE),
        fill = NA,
        align = "right"
      ),
      hrv_cv_log = 100 * rollapply(
        lnhrv,
        width = 7,
        FUN = function(x)
          sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE),
        align = "left",
        fill = NA
      ),
      decoupling = (lnhrv / resting_heart_rate),
      rhr_baseline = rollapply(
        resting_heart_rate,
        width = 7,
        FUN = mean,
        fill = NA,
        align = "right",
        na.rm = TRUE
      ),
      rhr_cv = 100 * rollapply(
        resting_heart_rate,
        width = 7,
        FUN = function(x)
          sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE),
        fill = NA,
        align = "right"
      ),
      days_since = as.numeric(date - as.Date("2024-06-15"))
      
    ) %>%
    select(order(names(.)))
  df
}

# ------------------------------------------------------------------------------
# 5. Main Script ---------------------------------------------------------------
# ------------------------------------------------------------------------------
# 5.a. Load credentials & authenticate

username <- "gmelikian@gmail.com"
password <- "6radio12"
token    <- whoop_authentication(username, password)
headers  <- c(Authorization = paste("Bearer", token))

# 5.b. Define endpoints
url_sleep   <- "https://api.prod.whoop.com/developer/v1/activity/sleep/"
url_recovery<- "https://api.prod.whoop.com/developer/v1/recovery/"
url_cycle   <- "https://api.prod.whoop.com/developer/v1/cycle/"
url_workout <- "https://api.prod.whoop.com/developer/v1/activity/workout/"

# url_body <- "https://api.prod.whoop.com/developer/v1/user/measurement/body"
# url_body <- "https://api.prod.whoop.com/developer/v1/user/profile/basic"
# 5.c. Fetch raw data
sleep_raw    <- make_paginated_request(url_sleep,    headers)
recovery_raw <- make_paginated_request(url_recovery, headers)
cycle_raw    <- make_paginated_request(url_cycle,    headers)
workout_raw  <- make_paginated_request(url_workout,  headers)

# 5.d. Define workout sport lookup (id → name)



dim_workout_sports_id_lookup <- c(
  `-1`  = "Activity",
  `0`   = "Running",
  `1`   = "Cycling",
  `16`  = "Baseball",
  `17`  = "Basketball",
  `18`  = "Rowing",
  `19`  = "Fencing",
  `20`  = "Field Hockey",
  `21`  = "Football",
  `22`  = "Golf",
  `24`  = "Ice Hockey",
  `25`  = "Lacrosse",
  `27`  = "Rugby",
  `28`  = "Sailing",
  `29`  = "Skiing",
  `30`  = "Soccer",
  `31`  = "Softball",
  `32`  = "Squash",
  `33`  = "Swimming",
  `34`  = "Tennis",
  `35`  = "Track & Field",
  `36`  = "Volleyball",
  `37`  = "Water Polo",
  `38`  = "Wrestling",
  `39`  = "Boxing",
  `42`  = "Dance",
  `43`  = "Pilates",
  `44`  = "Yoga",
  `45`  = "Weightlifting",
  `47`  = "Cross Country Skiing",
  `48`  = "Functional Fitness",
  `49`  = "Duathlon",
  `51`  = "Gymnastics",
  `52`  = "Hiking/Rucking",
  `53`  = "Horseback Riding",
  `55`  = "Kayaking",
  `56`  = "Martial Arts",
  `57`  = "Mountain Biking",
  `59`  = "Powerlifting",
  `60`  = "Rock Climbing",
  `61`  = "Paddleboarding",
  `62`  = "Triathlon",
  `63`  = "Walking",
  `64`  = "Surfing",
  `65`  = "Elliptical",
  `66`  = "Stairmaster",
  `70`  = "Meditation",
  `71`  = "Other",
  `73`  = "Diving",
  `74`  = "Operations - Tactical",
  `75`  = "Operations - Medical",
  `76`  = "Operations - Flying",
  `77`  = "Operations - Water",
  `82`  = "Ultimate",
  `83`  = "Climber",
  `84`  = "Jumping Rope",
  `85`  = "Australian Football",
  `86`  = "Skateboarding",
  `87`  = "Coaching",
  `88`  = "Ice Bath",
  `89`  = "Commuting",
  `90`  = "Gaming",
  `91`  = "Snowboarding",
  `92`  = "Motocross",
  `93`  = "Caddying",
  `94`  = "Obstacle Course Racing",
  `95`  = "Motor Racing",
  `96`  = "HIIT",
  `97`  = "Spin",
  `98`  = "Jiu Jitsu",
  `99`  = "Manual Labor",
  `100` = "Cricket",
  `101` = "Pickleball",
  `102` = "Inline Skating",
  `103` = "Box Fitness",
  `104` = "Spikeball",
  `105` = "Wheelchair Pushing",
  `106` = "Paddle Tennis",
  `107` = "Barre",
  `108` = "Stage Performance",
  `109` = "High Stress Work",
  `110` = "Parkour",
  `111` = "Gaelic Football",
  `112` = "Hurling/Camogie",
  `113` = "Circus Arts",
  `121` = "Massage Therapy",
  `125` = "Watching Sports",
  `126` = "Assault Bike",
  `127` = "Kickboxing",
  `128` = "Stretching",
  `230` = "Table Tennis",
  `231` = "Badminton",
  `232` = "Netball",
  `233` = "Sauna",
  `234` = "Disc Golf",
  `235` = "Yard Work",
  `236` = "Air Compression",
  `237` = "Percussive Massage",
  `238` = "Paintball",
  `239` = "Ice Skating",
  `240` = "Handball"
)


# 5.e. Transform each table
stg_sleep     <- transform_sleep(sleep_raw)
stg_recovery  <- transform_recovery(recovery_raw) %>% filter(!user_calibrating)
stg_cycles    <- transform_cycles(cycle_raw)
stg_workouts  <- transform_workouts(workout_raw, dim_workout_sports_id_lookup)

# ------------------------------------------------------------------------------
# 6. Aggregation & Joining ----------------------------------------------------
# ------------------------------------------------------------------------------
# 6.a. Handle missing 'score_strain' in workouts
missing_strain <- sum(is.na(stg_workouts$strain))
message("Missing values in 'score_strain': ", missing_strain)
stg_workouts$strain[is.na(stg_workouts$strain)] <- 0


whoopdatadl <- list(stg_cycles,stg_recovery,stg_sleep,stg_workouts)
fpath <- "whoop_data/"

write_rds(whoopdatadl, "whoopQMD/data/whoopdatadl.rds")
write_rds(stg_recovery, "whoopQMD/data/stg_recovery.rds")
write_csv(stg_recovery, "whoopQMD/data/stg_recovery.csv")
write_rds(stg_cycles, "whoopQMD/data/stg_cycles.rds")
write_csv(stg_cycles, "whoopQMD/data/stg_cycles.csv")
write_csv(stg_sleep, "whoopQMD/data/stg_sleep.csv")
write_rds(stg_sleep, "whoopQMD/data/stg_sleep.rds")
write_csv(stg_workouts, "whoopQMD/data/stg_workouts.csv")
write_rds(stg_workouts, "whoopQMD/data/stg_workouts.rds")



write_csv(stg_recovery,paste0(fpath,"stg_recovery.csv"))
write_rds(whoopdatadl, "whoopdatadl.rds")
write_rds(stg_recovery,"stg_recovery.rds")
write_rds(stg_cycles,"stg_cycles.rds")
write_csv(stg_cycles,"stg_cycles.csv")
write_csv(stg_sleep,"stg_sleep.csv")
write_rds(stg_sleep,"stg_sleep.rds")
write_csv(stg_workouts,"stg_workouts.csv")
write_rds(stg_workouts,"stg_workouts.rds")



setwd(cur_dir)
