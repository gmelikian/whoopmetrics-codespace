# Enhanced modules.R with performance optimizations and new features
# Author: Claude Code
# Version: 1.1.0

library(shiny)
library(ggplot2)
library(plotly)
library(quantreg)
library(dplyr)
library(zoo)
library(shinycssloaders)
library(shinyWidgets)
library(promises)
library(future)
library(DT)
library(corrplot)
library(htmltools)

# Load configuration
source("config_loader.R")
config <- load_config()

#-- Enhanced Data Refresh Module ---------------------------
data_refresh_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h4("Data Management"),
    div(
      style = "margin-bottom: 15px;",
      p("Data loaded from local files"),
      div(
        style = "display: flex; gap: 10px; flex-wrap: wrap;",
        if (file.exists("data_refresh.R")) {
          actionButton(
            ns("refresh_btn"), 
            "Refresh Data", 
            icon = icon("refresh"),
            class = "btn-primary btn-sm"
          )
        },
        if (config$features$enable_export) {
          downloadButton(
            ns("export_data_btn"),
            "Export Data",
            icon = icon("download"),
            class = "btn-success btn-sm"
          )
        },
        actionButton(
          ns("cache_clear_btn"),
          "Clear Cache",
          icon = icon("trash"),
          class = "btn-warning btn-sm"
        )
      ),
      br(),
      verbatimTextOutput(ns("data_status"), placeholder = TRUE)
    ),
    hr()
  )
}

data_refresh_server <- function(id, data_cache) {
  moduleServer(id, function(input, output, session) {
    
    refresh_state <- reactiveValues(
      in_progress = FALSE,
      last_result = NULL,
      last_update = Sys.time()
    )
    
    # Data status output
    output$data_status <- renderText({
      paste(
        "Last update:", format(refresh_state$last_update, "%H:%M:%S"),
        "\nCache status:", if(config$data$cache_enabled) "Enabled" else "Disabled",
        "\nRecords loaded:", nrow(data_cache$recovery %||% data.frame())
      )
    })
    
    # Clear cache functionality
    observeEvent(input$cache_clear_btn, {
      if (exists("clear_cache", mode = "function")) {
        clear_cache()
        showNotification("Cache cleared successfully", type = "message")
      }
    })
    
    # Export functionality
    output$export_data_btn <- downloadHandler(
      filename = function() {
        paste0("whoop_data_", Sys.Date(), ".csv")
      },
      content = function(file) {
        # Combine all data for export
        if (!is.null(data_cache$recovery)) {
          write.csv(data_cache$recovery, file, row.names = FALSE)
        }
      }
    )
    
    # Data refresh functionality
    if (file.exists("data_refresh.R")) {
      source("data_refresh.R", local = TRUE)
      
      observeEvent(input$refresh_btn, {
        if (!refresh_state$in_progress) {
          refresh_state$in_progress <- TRUE
          
          future({
            if (exists("refresh_whoop_data")) {
              refresh_whoop_data()
            }
          }) %...>% (function(result) {
            refresh_state$last_result <- result
            refresh_state$in_progress <- FALSE
            refresh_state$last_update <- Sys.time()
            
            showNotification(
              "Data refresh completed!",
              type = "success",
              duration = 5
            )
          }) %...!% (function(error) {
            refresh_state$in_progress <- FALSE
            showNotification(
              paste("Refresh error:", error$message),
              type = "error",
              duration = 10
            )
          })
        }
      })
    }
    
    return(reactive(refresh_state$in_progress))
  })
}

#-- Enhanced Controls Module --------------------------------
controls_ui <- function(id) {
  ns <- NS(id)
  tagList(
    data_refresh_ui(ns("refresh")),
    
    # Date range filter
    if (config$features$enable_date_filtering) {
      tagList(
        h5("Date Range Filter"),
        dateRangeInput(
          ns("date_range"),
          "Select Date Range:",
          start = as.Date("2022-06-01"),  # Start from beginning of available data
          end = Sys.Date(),
          max = Sys.Date()
        ),
        hr()
      )
    },
    
    # Analysis parameters
    h5("Analysis Parameters"),
    sliderInput(ns("lambda_value"), "Smoothing Lambda (rqss):", 0, 200, config$analytics$default_lambda, 1),
    sliderInput(ns("percentile"), "Quantile:", 0, 1, config$analytics$default_quantile, 0.1),
    sliderInput(ns("span"), "Loess Span:", 0.1, 1, config$analytics$default_loess_span, 0.1),
    
    # Display options
    h5("Display Options"),
    checkboxInput(ns("Points"), "Show Points/Lines", value = TRUE),
    checkboxGroupInput(
      ns("period_filter"),
      "Select period(s):",
      choices = c("Before", "After"),
      selected = c("Before", "After")
    ),
    checkboxInput(ns("quantile"), "Show Quantile Regression", value = FALSE),
    checkboxInput(ns("loess"), "Show Loess", value = TRUE),
    checkboxInput(ns("rollapply"), "Apply rolling median", value = FALSE),
    sliderInput(ns("daysroll"), "Rolling window (days):", 1, 30, config$analytics$rolling_window_days, 1),
    checkboxInput(ns("show_30day_lines"), "Show 30-day markers", value = FALSE),
    
    # Theme toggle
    if (config$features$enable_dark_mode) {
      tagList(
        hr(),
        h5("Theme"),
        radioButtons(
          ns("theme"),
          "Color Theme:",
          choices = c("Light" = "light", "Dark" = "dark"),
          selected = config$ui$theme,
          inline = TRUE
        )
      )
    }
  )
}

controls_server <- function(id, data_cache = NULL) {
  moduleServer(id, function(input, output, session) {
    
    # Initialize data refresh module
    refresh_status <- data_refresh_server("refresh", data_cache)
    
    list(
      lambda      = reactive(input$lambda_value %||% config$analytics$default_lambda),
      percentile  = reactive(input$percentile %||% config$analytics$default_quantile),
      span        = reactive(input$span %||% config$analytics$default_loess_span),
      show_points = reactive(input$Points %||% TRUE),
      period_filter = reactive(input$period_filter %||% c("Before", "After")),
      show_quant  = reactive(input$quantile %||% FALSE),
      show_loess  = reactive(input$loess %||% TRUE),
      show_roll   = reactive(input$rollapply %||% FALSE),
      daystoroll  = reactive(input$daysroll %||% config$analytics$rolling_window_days),
      show_30day  = reactive(input$show_30day_lines %||% FALSE),
      date_range  = reactive({
        if (config$features$enable_date_filtering && !is.null(input$date_range)) {
          input$date_range
        } else {
          c(as.Date("2022-06-01"), Sys.Date())  # Default to full data range
        }
      }),
      theme       = reactive(input$theme %||% config$ui$theme),
      refreshing  = refresh_status
    )
  })
}

#-- Enhanced Plot Module ------------------------------------
plot_module_ui <- function(id, title) {
  ns <- NS(id)
  tagList(
    div(
      style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 10px;",
      h4(title, style = "margin: 0;"),
      div(
        style = "display: flex; gap: 5px;",
        if (config$features$enable_export) {
          tagList(
            downloadButton(
              ns("download_png"), 
              "", 
              icon = icon("image"),
              class = "btn-sm btn-outline-secondary",
              title = "Download PNG"
            ),
            downloadButton(
              ns("download_csv"), 
              "", 
              icon = icon("table"),
              class = "btn-sm btn-outline-secondary", 
              title = "Download Data"
            )
          )
        }
      )
    ),
    withSpinner(
      plotlyOutput(ns("plot"), height = config$ui$chart_height),
      type = 4,
      color = "#0dc5c1"
    )
  )
}

plot_module_server <- function(id, data, x, y, title, ctrl, vline = NULL) {
  moduleServer(id, function(input, output, session) {
    
    # Reactive data processing with caching
    processed_data <- reactive({
      df <- data()
      if (is.null(df) || nrow(df) == 0) return(data.frame())
      
      # Apply date filtering
      if (config$features$enable_date_filtering) {
        date_col <- if ("date" %in% names(df)) "date" else 
          if ("Date" %in% names(df)) "Date" else NULL
        
        if (!is.null(date_col)) {
          date_range <- ctrl$date_range()
          df <- df %>%
            filter(.data[[date_col]] >= date_range[1] & .data[[date_col]] <= date_range[2])
        }
      }
      
      # Apply rolling median to y-variable if selected
      if (ctrl$show_roll()) {
        df <- df %>%
          arrange(.data[[x]]) %>%
          mutate(
            !!y := rollapply(
              .data[[y]],
              width = ctrl$daystoroll(),
              FUN   = median,
              fill  = NA,
              align = "right",
              na.rm = TRUE
            )
          )
      }
      
      df %>%
        arrange(.data[[x]]) %>%
        filter(period %in% ctrl$period_filter()) %>%
        filter(!is.na(.data[[y]]))  # Remove NA values
    })
    
    # Main plot rendering
    output$plot <- renderPlotly({
      df <- processed_data()
      if (nrow(df) == 0) {
        return(plotly_empty("No data available for selected filters"))
      }
      
      # Color scheme based on theme
      colors <- if (ctrl$theme() == "dark") {
        c("Before" = "#64b5f6", "After" = "#ffb74d")
      } else {
        c("Before" = config$ui$default_colors$before, "After" = config$ui$default_colors$after)
      }
      
      p <- ggplot(df, aes(x = .data[[x]], y = .data[[y]], color = period)) +
        #geom_vline(xintercept = 0, color = "gray50", linetype = "solid", alpha = 0.7) +
        scale_color_manual(values = colors) +
        labs(
          title = paste0(title, " (τ=", ctrl$percentile(), ", λ=", ctrl$lambda(), ")"),
          x = "Days Since Baseline",
          y = title
        )
      
      # Add 30-day vertical lines if enabled
      if (ctrl$show_30day()) {
        x_range <- range(df[[x]], na.rm = TRUE)
        day_markers <- seq(from = floor(x_range[1]/30)*30, to = ceiling(x_range[2]/30)*30, by = 30)
        day_markers <- day_markers[day_markers != 0]
        p <- p + geom_vline(xintercept = day_markers, color = "lightgray", linetype = "dashed", alpha = 0.6)
      }

      # Add custom vertical line if specified
      if (!is.null(vline)) {
        p <- p + geom_vline(xintercept = vline, color = "red", linetype = "dashed", alpha = 0.8)
      }

      # Add analysis layers
      if (ctrl$show_quant()) {
        p <- p + geom_quantile(method='rqss', quantiles=ctrl$percentile(), lambda=ctrl$lambda(), size=1)
      }
      if (ctrl$show_points()) {
        p <- p + geom_line(alpha=0.5) + geom_point(alpha=0.3, size = 0.8)
      }
      if (ctrl$show_loess()) {
        p <- p + geom_smooth(method='loess', span=ctrl$span(), se=FALSE, linewidth = 1.2)
      }
      
      # Apply theme
      if (ctrl$theme() == "dark") {
        p <- p + theme_dark() +
          theme(
            plot.background = element_rect(fill = "black"),
            panel.background = element_rect(fill = "black")
          )
      } else {
        p <- p + theme_minimal()
      }
      
      ggplotly(p, tooltip = c("x", "y", "colour")) %>%
        layout(
          hovermode = "x unified",
          xaxis = list(showspikes=TRUE, spikemode='across'),
          yaxis = list(showspikes=TRUE, spikemode='across')
        )
    })
    
    # Export handlers
    if (config$features$enable_export) {
      output$download_png <- downloadHandler(
        filename = function() {
          paste0(gsub("[^A-Za-z0-9]", "_", title), "_", Sys.Date(), ".png")
        },
        content = function(file) {
          df <- processed_data()
          if (nrow(df) > 0) {
            p <- ggplot(df, aes(x = .data[[x]], y = .data[[y]], color = period)) +
              geom_point() +
              labs(title = title, x = "Days Since Baseline", y = title)
            ggsave(file, plot = p, width = 12, height = 8, dpi = config$export$default_dpi)
          }
        }
      )
      
      output$download_csv <- downloadHandler(
        filename = function() {
          paste0(gsub("[^A-Za-z0-9]", "_", title), "_", Sys.Date(), ".csv")
        },
        content = function(file) {
          df <- processed_data()
          if (nrow(df) > 0) {
            write.csv(df, file, row.names = FALSE)
          }
        }
      )
    }
  })
}

#-- Summary Dashboard Module --------------------------------
summary_dashboard_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        width = 12, title = "Key Metrics Overview", status = "primary", solidHeader = TRUE,
        div(
          style = "display: grid; grid-template-columns: repeat(auto-fit, minmax(200px, 1fr)); gap: 20px; margin: 20px 0;",
          uiOutput(ns("metric_cards"))
        )
      )
    ),
    fluidRow(
      box(
        width = 8, title = "Trend Analysis", status = "info", solidHeader = TRUE,
        withSpinner(plotlyOutput(ns("trend_plot"), height = "400px"), type = 4, color = "#0dc5c1")
      ),
      box(
        width = 4, title = "Recent Changes", status = "success", solidHeader = TRUE,
        DT::dataTableOutput(ns("recent_changes"))
      )
    ),
    if (config$features$enable_correlation_matrix) {
      fluidRow(
        box(
          width = 12, title = "Correlation Matrix", status = "warning", solidHeader = TRUE,
          withSpinner(plotOutput(ns("correlation_plot"), height = "500px"), type = 4, color = "#0dc5c1")
        )
      )
    }
  )
}

summary_dashboard_server <- function(id, data_list) {
  moduleServer(id, function(input, output, session) {
    
    # Metric cards
    output$metric_cards <- renderUI({
      if (is.null(data_list$recovery)) return(div("Loading..."))
      
      recovery_data <- data_list$recovery()
      recent_data <- recovery_data %>% 
        filter(date >= Sys.Date() - 7) %>%
        summarise(
          avg_hrv = mean(hrv, na.rm = TRUE),
          avg_recovery = mean(recovery_score, na.rm = TRUE),
          avg_rhr = mean(resting_heart_rate, na.rm = TRUE)
        )
      
      tagList(
        metric_card("Average HRV", round(recent_data$avg_hrv, 1), "ms", "heartbeat"),
        metric_card("Recovery Score", round(recent_data$avg_recovery, 1), "%", "battery-three-quarters"),
        metric_card("Resting HR", round(recent_data$avg_rhr, 1), "bpm", "heart"),
        metric_card("Data Points", nrow(recovery_data), "records", "database")
      )
    })
    
    # Trend analysis plot
    output$trend_plot <- renderPlotly({
      if (is.null(data_list$recovery)) return(plotly_empty())
      
      df <- data_list$recovery() %>%
        select(date, hrv, recovery_score, resting_heart_rate) %>%
        filter(date >= Sys.Date() - 30) %>%
        pivot_longer(cols = -date, names_to = "metric", values_to = "value")
      
      p <- ggplot(df, aes(x = date, y = value, color = metric)) +
        geom_line(alpha=0.3) +
        geom_smooth(method = "loess", se = FALSE, span = 0.4) +
        facet_wrap(~metric, scales = "free_y") +
        theme_minimal() +
        labs(title = "30-Day Trend Analysis", x = "Date", y = "Value")
      
      ggplotly(p)
    })
    
    # Recent changes table
    output$recent_changes <- DT::renderDataTable({
      if (is.null(data_list$recovery)) return(data.frame())
      
      data_list$recovery() %>%
        tail(10) %>%
        select(date, hrv, recovery_score, resting_heart_rate) %>%
        arrange(desc(date))
    }, options = list(pageLength = 10, searching = FALSE, lengthChange = FALSE))
    
    # Correlation matrix
    if (config$features$enable_correlation_matrix) {
      output$correlation_plot <- renderPlot({
        if (is.null(data_list$recovery)) return(plot.new())
        
        numeric_data <- data_list$recovery() %>%
          select_if(is.numeric) %>%
          select(hrv, recovery_score, resting_heart_rate, hrv_cv) %>%
          na.omit()
        
        if (ncol(numeric_data) > 1) {
          cor_matrix <- cor(numeric_data)
          corrplot(cor_matrix, method = "color", type = "upper", 
                   order = "hclust", tl.cex = 0.8, tl.col = "black")
        }
      })
    }
  })
}

#-- Helper Functions ----------------------------------------
metric_card <- function(title, value, unit = "", icon_name = "info") {
  div(
    class = "metric-card",
    style = "background: white; border: 1px solid #ddd; border-radius: 8px; padding: 20px; text-align: center; box-shadow: 0 2px 4px rgba(0,0,0,0.1);",
    div(
      icon(icon_name, style = "font-size: 24px; color: #3498db; margin-bottom: 10px;")
    ),
    div(
      style = "font-size: 24px; font-weight: bold; color: #2c3e50; margin-bottom: 5px;",
      paste0(value, " ", unit)
    ),
    div(
      style = "font-size: 14px; color: #7f8c8d;",
      title
    )
  )
}

# Cache management functions
init_cache <- function() {
  if (!exists(".dashboard_cache", envir = .GlobalEnv)) {
    .GlobalEnv$.dashboard_cache <- list()
  }
}

get_cache <- function(key) {
  init_cache()
  .GlobalEnv$.dashboard_cache[[key]]
}

set_cache <- function(key, value) {
  init_cache()
  .GlobalEnv$.dashboard_cache[[key]] <- value
}

clear_cache <- function() {
  if (exists(".dashboard_cache", envir = .GlobalEnv)) {
    rm(.dashboard_cache, envir = .GlobalEnv)
  }
}