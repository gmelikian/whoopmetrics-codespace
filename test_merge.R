library(readr)
library(tidyverse)


sleep_raw <- read_rds(file = 'data/sleep_raw.rds')
cycles_raw <- read_rds(file = 'data/cycles_raw.rds')
recovery_raw <- read_rds(file = 'data/recovery_raw.rds')

# Match recovery_raw rows where cycle_id matches cycles_raw id
recovery_matched <- recovery_raw %>%
  filter(cycle_id %in% cycles_raw$id)

# Select specific columns and join cycles_raw with recovery_raw
cycles_selected <- cycles_raw %>%
  select(1, 6, 7, 9:12)

recovery_selected <- recovery_raw %>%
  select(1, 2, 4, 5, 8:12)

# Join where cycles_raw$id == recovery_raw$cycle_id
merged_df <- cycles_selected %>%
  inner_join(recovery_selected, by = c("id" = "cycle_id")) %>%
  mutate(end = ymd_hms(end)) %>%
  arrange(end)

# Plot HRV over time
ggplot(merged_df, aes(x = end, y = score.hrv_rmssd_milli)) +
  geom_point(alpha = 0.1) +
  geom_line(alpha = 0.1) +
  geom_smooth(method = "loess", se = FALSE,span=0.2) +
  geom_vline(xintercept = as.POSIXct("2025-03-24"), linetype = "dashed", color = "black") +
  labs(x = "Date", y = "HRV (ms)") +
  theme_minimal()
