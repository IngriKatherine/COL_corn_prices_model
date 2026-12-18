############################################################
# Author:  Ingri Katherine Quevedo Rocha
# Created: 2026-03-06
############################################################

############################
# Environment Setup
############################

# Clear workspace
rm(list = ls())

# Set options
set.seed(123)

#Working Directory
setwd("C:/Users/k_the/main/01_timeseries/midterm")

#Libraries
#install.packages("code/gtrendsR_1.5.2.tar.gz", repos = NULL, type = "source")
pacman::p_load(dplyr,tidyverse, ggplot2, gtrendsR, scales, lubridate)

############################
# Bring series
############################

results <- gtrends(
  keyword = c("protesta", "paro", "bloqueo vía"),
  geo = "CO",
  time = "2004-01-01 2026-03-03"
)

protesta_combined <- results$interest_over_time |>
  mutate(hits = as.numeric(hits)) |>
  group_by(date) |>
  summarise(hits = sum(hits, na.rm = TRUE))

protesta_m <- protesta_combined |>
  group_by(month = floor_date(date, "month")) |>
  summarise(hits = max(hits, na.rm = TRUE), .groups = "drop")

ggplot(protesta_m, aes(x = month, y = hits)) +
  geom_line(linewidth = 1, color = "steelblue") +
  scale_x_date(date_labels = "%b %Y", date_breaks = "12 months") +
  labs(title = "Combined Search Interest Over Time",
       x = NULL, y = "Average Relative Interest (0–300)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


### Not so intuitive, moving on to Topic Protest

results <- gtrends(
  keyword = c("%2Fm%2F01nd_n"),
  geo = "CO",
  time = "2004-01-01 2019-12-31"
)

protesta_m <- results$interest_over_time |>
  mutate(hits = ifelse(hits == "<1", 0, hits),
    hits = as.numeric(hits)) |>
  group_by(month = floor_date(date, "month")) |>
  summarise(hits = max(hits, na.rm = TRUE), .groups = "drop")

ggplot(protesta_m, aes(x = month, y = hits)) +
  geom_line(linewidth = 1) +
  labs(title = "Google Search Interest Over Time",
       x = "Date", y = "Relative Interest (0–100)") +
  theme_minimal()

# Keeping this one! :D
