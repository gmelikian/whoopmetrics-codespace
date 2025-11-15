# modules.R (place in same folder)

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

#-- Data Refresh Module ---------------------------
data_refresh_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h4("Data Management"),
    div(
      style = "margin-bottom: 15px;",
      # Simplified for standalone app - just show static text
      p("Data loaded from local files"),
      # Optional: Add refresh button if data_refresh.R exists
      if (file.exists("data_refresh.R")) {
        actionButton(
          ns("refresh_btn"), 
          "Refresh Data", 
          icon = icon("refresh"),
          class = "btn-primary"
        )
      }
    ),
    hr()
  )
}

data_refresh_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # Simplified for standalone app
    refresh_state <- reactiveValues(
      in_progress = FALSE,
      last_result = NULL
    )
    
    # Only include refresh functionality if data_refresh.R exists
    if (file.exists("data_refresh.R")) {
      source("data_refresh.R", local = TRUE)
      
      observeEvent(input$refresh_btn, {
        if (!refresh_state$in_progress) {
          refresh_state$in_progress <- TRUE
          
          tryCatch({
            if (exists("refresh_whoop_data")) {
              result <- refresh_whoop_data()
              refresh_state$last_result <- result
              refresh_state$in_progress <- FALSE
              
              if (result$success) {
                showNotification(
                  "Data refresh completed!",
                  type = "success",
                  duration = 5
                )
              } else {
                showNotification(
                  paste("Data refresh failed:", result$message),
                  type = "error",
                  duration = 10
                )
              }
            }
          }, error = function(e) {
            refresh_state$in_progress <- FALSE
            showNotification(
              paste("Refresh error:", e$message),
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

#-- Controls Module --------------------------------
controls_ui <- function(id) {
  ns <- NS(id)
  tagList(
    data_refresh_ui(ns("refresh")),
    sliderInput(ns("lambda_value"), "Select Smoothing Lambda (rqss):", 0, 200, 11, 1),
    sliderInput(ns("percentile"), "Select Quantile:", 0, 1, 0.5, 0.1),
    sliderInput(ns("span"), "Select Span (Loess):", 0.1, 1, 0.2, 0.1),
    checkboxInput(ns("Points"), "Show Points/Lines", value = TRUE),
    checkboxGroupInput(
      ns("period_filter"),
      "Select Period(s):",
      choices = c("Before", "After"),
      selected = c("Before", "After")
    ),
    checkboxInput(ns("quantile"), "Show Quantile Regression", value = FALSE),
    checkboxInput(ns("loess"), "Show Loess", value = TRUE),
    checkboxInput(ns("rollapply"), "Apply 7-day rolling median", value = FALSE),
    sliderInput(ns("daysroll"), "Select days to roll :", 1, 365, 7, 1),
    checkboxInput(ns("show_30day_lines"), "Show 30-day markers", value = FALSE)
  )
}

controls_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # Initialize data refresh module
    refresh_status <- data_refresh_server("refresh")
    
    list(
      lambda      = reactive(input$lambda_value),
      percentile  = reactive(input$percentile),
      span        = reactive(input$span),
      show_points = reactive(input$Points),
      period_filter = reactive(input$period_filter),
      show_quant  = reactive(input$quantile),
      show_loess  = reactive(input$loess),
      show_roll   = reactive(input$rollapply),
      daystoroll  = reactive(input$daysroll),
      show_30day  = reactive(input$show_30day_lines),
      refreshing  = refresh_status  # Add refresh status to control outputs
    )
  })
}

#-- Plot Module ------------------------------------
plot_module_ui <- function(id, title) {
  ns <- NS(id)
  tagList(
    h4(title),
    withSpinner(
      plotlyOutput(ns("plot"), height = "350px"),
      type = 4,
      color = "#0dc5c1"
    )
  )
}

plot_module_server <- function(id, data, x, y, title, ctrl) {
  moduleServer(id, function(input, output, session) {
    output$plot <- renderPlotly({
      df <- data()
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
              align = "right"
            )
          )
      }
      df <- df %>%
        arrange(.data[[x]]) %>%
        filter(Period %in% ctrl$period_filter())
      
      p <- ggplot(df, aes(x = .data[[x]], y = .data[[y]], color = Period)) +
        geom_vline(xintercept = 0)+
        labs(
          title = paste0(title, " (tau=", ctrl$percentile(), ") λ=", ctrl$lambda()),
          x     = "Days Since Measurement",
          y     = title
        )
      
      # Add 30-day vertical lines if enabled
      if (ctrl$show_30day()) {
        x_range <- range(df[[x]], na.rm = TRUE)
        day_markers <- seq(from = floor(x_range[1]/30)*30, to = ceiling(x_range[2]/30)*30, by = 30)
        day_markers <- day_markers[day_markers != 0]  # Remove the baseline (already shown)
        p <- p + geom_vline(xintercept = day_markers, color = "lightgray", linetype = "dashed", alpha = 0.6)
      }
      
      if (ctrl$show_quant()) p <- p + geom_quantile(method='rqss', quantiles=ctrl$percentile(), lambda=ctrl$lambda(), size=1)
      if (ctrl$show_points()) p <- p + geom_point(alpha=0.5, size=1.5)
      if (ctrl$show_loess())  p <- p + geom_smooth(method='loess', span=ctrl$span(), se=TRUE, alpha=0.2)
      
      ggplotly(p) %>%
        layout(
          hovermode = "x unified",
          xaxis = list(showspikes=TRUE, spikemode='across'),
          yaxis = list(showspikes=TRUE, spikemode='across')
        )
    })
  })
}





