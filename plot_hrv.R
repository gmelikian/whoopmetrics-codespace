#!/usr/bin/env Rscript
# Plot HRV over time with points and LOESS smoother
# Author: Claude Code
# Date: 2025-11-15

# Load required libraries
library(ggplot2)
library(dplyr)
library(readr)

# Load the data
data_file <- "data/stg_recovery.csv"
if (!file.exists(data_file)) {
  stop("Data file not found: ", data_file)
}

# Read recovery data
recovery_data <- read_csv(data_file, show_col_types = FALSE)

# Create the plot
p <- ggplot(recovery_data, aes(x = date, y = hrv)) +
  # Add points
  geom_point(alpha = 0.5, color = "#0066CC", size = 2) +
  # Add LOESS smoother
  geom_smooth(
    method = "loess",
    span = 0.2,
    se = TRUE,
    color = "#CC0000",
    fill = "#CC0000",
    alpha = 0.2,
    linewidth = 1
  ) +
  # Styling
  labs(
    title = "Heart Rate Variability (HRV) Over Time",
    subtitle = "LOESS smoother with 95% confidence interval",
    x = "Date",
    y = "HRV (ms)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(color = "gray40"),
    panel.grid.minor = element_blank(),
    axis.text = element_text(color = "gray20"),
    axis.title = element_text(face = "bold")
  )

# Display the plot
print(p)

# Optional: Save the plot
ggsave(
  filename = "output/hrv_plot.png",
  plot = p,
  width = 12,
  height = 6,
  dpi = 300,
  bg = "white"
)

cat("Plot saved to output/hrv_plot.png\n")
