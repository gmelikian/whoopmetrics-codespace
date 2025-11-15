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

source("modules.R")

ensure_packages <- function(pkgs) {
  for (pkg in pkgs) {
    if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

required_packages <- c("shiny", "ggplot2", "plotly", "dplyr", "quantreg", "tidyverse", "lubridate", "zoo", "shinycssloaders", "shinyWidgets", "promises", "future", "shinydashboard")
ensure_packages(required_packages)

# Load and prepare data
in_cycles <- read_rds("data/stg_cycles.rds")
in_cycles <- in_cycles %>%
  mutate(days_since = as.numeric(as.Date(date) - as.Date("2024-06-15")))

indat <- read_rds("data/stg_recovery.rds") %>%
  mutate(
    decoupling = lnhrv / resting_heart_rate,
    days_since = as.numeric(as.Date(date) - as.Date("2024-06-15"))
  )
sleep_df <- read_rds("data/stg_sleep.rds") %>%
  mutate(days_since = as.numeric(as.Date(date) - as.Date("2024-06-15")))

workout_df <- read_rds("data/stg_workouts.rds") %>%
  mutate(days_since = as.numeric(as.Date(date) - as.Date("2024-06-15")))

# Load intervals.icu data
intervals_df <- read_csv("data/intervals/i80232_activities.csv") %>%
  mutate(
    Date = as.Date(Date),
    days_since = as.numeric(Date - as.Date("2024-06-15")),
    Period = if_else(Date < as.Date("2024-06-15"), "Before", "After")
  ) %>%
  filter(!is.na(.data[["Norm Power"]])) %>%  # Filter out activities without power data
  arrange(Date)

# Precompute rolling medians for sleep metrics
sleep_df <- sleep_df %>%
  arrange(date) %>%
  mutate(
    resp_roll = rollapply(respiratory_rate, width = 7, FUN = median, fill = NA, align = "right"),
    efficiency_roll = rollapply(sleep_efficiency_percentage, width = 7, FUN = median, fill = NA, align = "right"),
    performance_roll = rollapply(sleep_performance_percentage, width = 7, FUN = median, fill = NA, align = "right"),
    total_sleep_roll = rollapply(stage_summary_total_in_bed_time_hrs, width = 7, FUN = median, fill = NA, align = "right"),
    rem_sleep_roll = rollapply(stage_summary_total_rem_sleep_time_hrs, width = 7, FUN = median, fill = NA, align = "right"),
    deep_sleep_roll = rollapply(stage_summary_total_slow_wave_sleep_time_hrs, width = 7, FUN = median, fill = NA, align = "right"),
    light_sleep_roll = rollapply(stage_summary_total_light_sleep_time_hrs, width = 7, FUN = median, fill = NA, align = "right"),
    awake_time_roll = rollapply(stage_summary_total_awake_time_hrs, width = 7, FUN = median, fill = NA, align = "right")
  )

indat <- indat %>%
  arrange(date) %>%
  mutate(recovery_roll = rollapply(
    recovery_score,
    width = 7,
    FUN   = median,
    fill  = NA,
    align = "right"
  ))

# Precompute rolling medians for workout metrics
workout_df <- workout_df %>%
  arrange(date) %>%
  mutate(
    strain_roll = rollapply(strain, width = 7, FUN = median, fill = NA, align = "right"),
    avg_hr_roll = rollapply(average_heart_rate, width = 7, FUN = median, fill = NA, align = "right"),
    max_hr_roll = rollapply(max_heart_rate, width = 7, FUN = median, fill = NA, align = "right"),
    kilojoule_roll = rollapply(kilojoule, width = 7, FUN = median, fill = NA, align = "right"),
    duration_roll = rollapply(ex_duration_min, width = 7, FUN = median, fill = NA, align = "right")
  )

# Precompute rolling medians for intervals metrics
intervals_df <- intervals_df %>%
  arrange(Date) %>%
  mutate(
    norm_power_roll = rollapply(.data[["Norm Power"]], width = 7, FUN = median, fill = NA, align = "right"),
    intensity_roll = rollapply(Intensity, width = 7, FUN = median, fill = NA, align = "right"),
    load_roll = rollapply(Load, width = 7, FUN = median, fill = NA, align = "right"),
    fitness_roll = rollapply(Fitness, width = 7, FUN = median, fill = NA, align = "right"),
    fatigue_roll = rollapply(Fatigue, width = 7, FUN = median, fill = NA, align = "right"),
    form_roll = rollapply(Form, width = 7, FUN = median, fill = NA, align = "right"),
    avg_hr_intervals_roll = rollapply(.data[["Avg HR"]], width = 7, FUN = median, fill = NA, align = "right"),
    efficiency_intervals_roll = rollapply(Efficiency, width = 7, FUN = median, fill = NA, align = "right"),
    power_hr_roll = rollapply(.data[["Power/HR"]], width = 7, FUN = median, fill = NA, align = "right")
  )

# UI
ui <- dashboardPage(
  dashboardHeader(title = "Whoop Metrics Dashboard"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("HRV Metrics", tabName = "hrv", icon = icon("heartbeat")),
      menuItem("Heart Rate", tabName = "hr", icon = icon("heart")),
      menuItem("Sleep & Recovery", tabName = "sleep", icon = icon("bed")),
      menuItem("Sleep Analysis", tabName = "sleep_analysis", icon = icon("moon")),
      menuItem("Workout Analysis", tabName = "workout_analysis", icon = icon("dumbbell")),
      menuItem("Intervals Analysis", tabName = "intervals_analysis", icon = icon("bicycle")),
      menuItem("Other Metrics", tabName = "other", icon = icon("chart-line"))
    ),

    # Controls sidebar
    div(
      style = "padding: 15px;",
      controls_ui("ctrl")
    )
  ),
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side {
          background-color: #f4f4f4;
        }
        .box {
          margin-bottom: 20px;
        }
      "))
    ),
    tabItems(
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
            width = 12, title = "HRV 5d Baseline", status = "primary", solidHeader = TRUE,
            plot_module_ui("hrv", "HRV (ms)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Respiratory Rate", status = "primary", solidHeader = TRUE,
            plot_module_ui("resprate", "Respiratory Rate (7d median)")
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
            plot_module_ui("resprate2", "Respiratory Rate (7d median)")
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
        ),
        fluidRow(
          box(
            width = 12, title = "Total Sleep Time", status = "success", solidHeader = TRUE,
            plot_module_ui("total_sleep", "Total Time in Bed (hrs)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Sleep Consistency", status = "success", solidHeader = TRUE,
            plot_module_ui("sleep_consistency", "Sleep Consistency (%)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "REM Sleep", status = "info", solidHeader = TRUE,
            plot_module_ui("rem_sleep", "REM Sleep Time (hrs)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Deep Sleep", status = "info", solidHeader = TRUE,
            plot_module_ui("deep_sleep", "Deep Sleep Time (hrs)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Light Sleep", status = "info", solidHeader = TRUE,
            plot_module_ui("light_sleep", "Light Sleep Time (hrs)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Awake Time", status = "warning", solidHeader = TRUE,
            plot_module_ui("awake_time", "Awake Time (hrs)")
          )
        )
      ),

      # Workout Analysis Tab
      tabItem(
        tabName = "workout_analysis",
        fluidRow(
          box(
            width = 12, title = "Workout Strain", status = "danger", solidHeader = TRUE,
            plot_module_ui("workout_strain", "Workout Strain")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Workout Duration", status = "danger", solidHeader = TRUE,
            plot_module_ui("workout_duration", "Workout Duration (min)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Average Heart Rate", status = "danger", solidHeader = TRUE,
            plot_module_ui("workout_avg_hr", "Average Heart Rate (bpm)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Max Heart Rate", status = "danger", solidHeader = TRUE,
            plot_module_ui("workout_max_hr", "Max Heart Rate (bpm)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Energy Burned", status = "warning", solidHeader = TRUE,
            plot_module_ui("workout_kilojoule", "Energy Burned (kJ)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Distance", status = "warning", solidHeader = TRUE,
            plot_module_ui("workout_distance", "Distance (m)")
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
            width = 12, title = "Training Intensity", status = "primary", solidHeader = TRUE,
            plot_module_ui("intensity", "Intensity Factor")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Training Load", status = "info", solidHeader = TRUE,
            plot_module_ui("training_load", "Training Load (TSS)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Fitness (CTL)", status = "info", solidHeader = TRUE,
            plot_module_ui("fitness", "Chronic Training Load")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Fatigue (ATL)", status = "warning", solidHeader = TRUE,
            plot_module_ui("fatigue", "Acute Training Load")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Form (TSB)", status = "success", solidHeader = TRUE,
            plot_module_ui("form", "Training Stress Balance")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Efficiency", status = "info", solidHeader = TRUE,
            plot_module_ui("intervals_efficiency", "Power Efficiency")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Average Heart Rate", status = "danger", solidHeader = TRUE,
            plot_module_ui("intervals_avg_hr", "Average HR (bpm)")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Power/HR Ratio", status = "warning", solidHeader = TRUE,
            plot_module_ui("power_hr", "Power/HR Ratio")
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
            plot_module_ui("skin_temp", "Skin Temperature")
          )
        )
      )
    )
  )
)

# Server
server <- function(input, output, session) {
  # Instantiate controls
  ctrl <- controls_server("ctrl")

  # Reactive datasets
  df_rec <- reactive(indat)
  df_sleep <- reactive(sleep_df)
  df_cycles <- reactive(in_cycles)
  df_workout <- reactive(workout_df)
  df_intervals <- reactive(intervals_df)

  # Launch each plot module
  plot_module_server("lnhrv",
    data    = df_rec,
    x       = "days_since",
    y       = "lnhrv",
    title   = "Log HRV (ms)",
    ctrl    = ctrl
  )

  plot_module_server("lnhrvcv",
    data    = df_rec,
    x       = "days_since",
    y       = "hrv_cv",
    title   = "HRV CV",
    ctrl    = ctrl
  )

  plot_module_server("rhr",
    data    = df_rec,
    x       = "days_since",
    y       = "resting_heart_rate",
    title   = "Resting Heart Rate (bpm)",
    ctrl    = ctrl
  )

  plot_module_server("hrv",
    data    = df_rec,
    x       = "days_since",
    y       = "hrv",
    title   = "HRV (ms)",
    ctrl    = ctrl
  )

  plot_module_server("ave_hr",
    data    = df_cycles,
    x       = "days_since",
    y       = "average_heart_rate",
    title   = "Average Heart Rate (bpm)",
    ctrl    = ctrl
  )
  plot_module_server("resprate",
    data    = df_sleep,
    x       = "days_since",
    y       = "respiratory_rate",
    title   = "Respiratory Rate (7d median)",
    ctrl    = ctrl
  )
  plot_module_server("resprate2",
    data    = df_sleep,
    x       = "days_since",
    y       = "respiratory_rate",
    title   = "Respiratory Rate (7d median)",
    ctrl    = ctrl
  )

  plot_module_server("decoupling",
    data    = df_rec,
    x       = "days_since",
    y       = "decoupling",
    title   = "Decoupling Rate",
    ctrl    = ctrl
  )

  plot_module_server("recovery_score",
    data    = df_rec,
    x       = "days_since",
    y       = "recovery_score",
    title   = "Recovery Score",
    ctrl    = ctrl
  )

  plot_module_server("skin_temp",
    data    = df_rec,
    x       = "days_since",
    y       = "skin_temp_celsius",
    title   = "Skin Temperature",
    ctrl    = ctrl
  )

  # Sleep analysis plot modules
  plot_module_server("sleep_efficiency",
    data    = df_sleep,
    x       = "days_since",
    y       = "sleep_efficiency_percentage",
    title   = "Sleep Efficiency (%)",
    ctrl    = ctrl
  )

  plot_module_server("sleep_performance",
    data    = df_sleep,
    x       = "days_since",
    y       = "sleep_performance_percentage",
    title   = "Sleep Performance (%)",
    ctrl    = ctrl
  )

  plot_module_server("total_sleep",
    data    = df_sleep,
    x       = "days_since",
    y       = "stage_summary_total_in_bed_time_hrs",
    title   = "Total Time in Bed (hrs)",
    ctrl    = ctrl
  )

  plot_module_server("sleep_consistency",
    data    = df_sleep,
    x       = "days_since",
    y       = "sleep_consistency_percentage",
    title   = "Sleep Consistency (%)",
    ctrl    = ctrl
  )

  plot_module_server("rem_sleep",
    data    = df_sleep,
    x       = "days_since",
    y       = "stage_summary_total_rem_sleep_time_hrs",
    title   = "REM Sleep Time (hrs)",
    ctrl    = ctrl
  )

  plot_module_server("deep_sleep",
    data    = df_sleep,
    x       = "days_since",
    y       = "stage_summary_total_slow_wave_sleep_time_hrs",
    title   = "Deep Sleep Time (hrs)",
    ctrl    = ctrl
  )

  plot_module_server("light_sleep",
    data    = df_sleep,
    x       = "days_since",
    y       = "stage_summary_total_light_sleep_time_hrs",
    title   = "Light Sleep Time (hrs)",
    ctrl    = ctrl
  )

  plot_module_server("awake_time",
    data    = df_sleep,
    x       = "days_since",
    y       = "stage_summary_total_awake_time_hrs",
    title   = "Awake Time (hrs)",
    ctrl    = ctrl
  )

  # Workout analysis plot modules
  plot_module_server("workout_strain",
    data    = df_workout,
    x       = "days_since",
    y       = "strain",
    title   = "Workout Strain",
    ctrl    = ctrl
  )

  plot_module_server("workout_duration",
    data    = df_workout,
    x       = "days_since",
    y       = "ex_duration_min",
    title   = "Workout Duration (min)",
    ctrl    = ctrl
  )

  plot_module_server("workout_avg_hr",
    data    = df_workout,
    x       = "days_since",
    y       = "average_heart_rate",
    title   = "Average Heart Rate (bpm)",
    ctrl    = ctrl
  )

  plot_module_server("workout_max_hr",
    data    = df_workout,
    x       = "days_since",
    y       = "max_heart_rate",
    title   = "Max Heart Rate (bpm)",
    ctrl    = ctrl
  )

  plot_module_server("workout_kilojoule",
    data    = df_workout,
    x       = "days_since",
    y       = "kilojoule",
    title   = "Energy Burned (kJ)",
    ctrl    = ctrl
  )

  plot_module_server("workout_distance",
    data    = df_workout,
    x       = "days_since",
    y       = "distance_meter",
    title   = "Distance (m)",
    ctrl    = ctrl
  )

  # Intervals analysis plot modules
  plot_module_server("norm_power",
    data    = df_intervals,
    x       = "days_since",
    y       = "Norm Power",
    title   = "Normalized Power (W)",
    ctrl    = ctrl
  )

  plot_module_server("intensity",
    data    = df_intervals,
    x       = "days_since",
    y       = "Intensity",
    title   = "Intensity Factor",
    ctrl    = ctrl
  )

  plot_module_server("training_load",
    data    = df_intervals,
    x       = "days_since",
    y       = "Load",
    title   = "Training Load (TSS)",
    ctrl    = ctrl
  )

  plot_module_server("fitness",
    data    = df_intervals,
    x       = "days_since",
    y       = "Fitness",
    title   = "Chronic Training Load",
    ctrl    = ctrl
  )

  plot_module_server("fatigue",
    data    = df_intervals,
    x       = "days_since",
    y       = "Fatigue",
    title   = "Acute Training Load",
    ctrl    = ctrl
  )

  plot_module_server("form",
    data    = df_intervals,
    x       = "days_since",
    y       = "Form",
    title   = "Training Stress Balance",
    ctrl    = ctrl
  )

  plot_module_server("intervals_efficiency",
    data    = df_intervals,
    x       = "days_since",
    y       = "Efficiency",
    title   = "Power Efficiency",
    ctrl    = ctrl
  )

  plot_module_server("intervals_avg_hr",
    data    = df_intervals,
    x       = "days_since",
    y       = "Avg HR",
    title   = "Average HR (bpm)",
    ctrl    = ctrl
  )

  plot_module_server("power_hr",
    data    = df_intervals,
    x       = "days_since",
    y       = "Power/HR",
    title   = "Power/HR Ratio",
    ctrl    = ctrl
  )
}

# Run the application
shinyApp(ui = ui, server = server)
