############################################################
# Project: Midterm: Colombia corn prices, weather, google 
#           trends and imports
# File:    midterm_IQ.R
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
pacman::p_load(dplyr,tidyverse, ggplot2, urca, zoo, 
               forecast, tsibble, tidyr, stringr, 
               knitr, kableExtra, lubridate, scales)

# Clear workspace
rm(list = ls())

# Set options
set.seed(123)

#Working Directory
setwd("C:/Users/k_the/main/01_timeseries/midterm")

#Libraries
pacman::p_load(dplyr,tidyverse, ggplot2, urca, zoo, 
               forecast, tsibble, tidyr, stringr, 
               knitr, kableExtra, lubridate, scales)

############################
# LOAD DATA
############################
load("data/work_data.RData")

############################
# Colombia Corn Prices
############################

corn = readxl::read_xls("data/IPC.xls", sheet="corn", col_names = TRUE)
corn_ts <- ts(corn$`Número Índice`, start = c(1999, 1), frequency = 12)
end(corn_ts) #Correct

infcorn_ts <- 100 * diff(log(corn_ts), lag = 1)

y <- window(infcorn_ts, start = c(2004, 1), end = c(2019, 12))

dates <- seq(as.Date("2004-01-01"), as.Date("2019-12-01"), by = "month")

df <- data.frame(date = dates, y = as.numeric(y))

pacman::p_load(showtext, sysfonts)
font_add("cmunsi", "C:/Users/k_the/Downloads/computer-modern/cmunss.ttf")
showtext_auto()

ggplot(df, aes(date, y)) +
  geom_line(linewidth = 0.7, color = "black") +
  scale_x_date(breaks = seq(as.Date("2004-01-01"), as.Date("2019-01-01"), by = "1 year"),
               date_labels = "%Y-%m",
               expand = expansion(mult = c(0.01, 0.01))) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.02))) +
  labs(x = "", y = "Month to month inflation (%)") +
  theme_minimal(base_size = 14, base_family = "cmunsi") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text = element_text(color = "black"),
        axis.line = element_line(color = "black"))

mean(y)


############################
# Google Search Trends Protest
############################

y<- protesta_ts

dates <- seq(as.Date("2004-01-01"), as.Date("2019-12-01"), by = "month")
df <- data.frame(date = dates, y = as.numeric(y))

ggplot(df, aes(date, y)) +
  geom_line(linewidth = 0.7, color = "black") +
  scale_x_date(breaks = seq(as.Date("2004-01-01"), as.Date("2019-01-01"), by = "1 year"),
               date_labels = "%Y-%m",
               expand = expansion(mult = c(0.01, 0.01))) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.02))) +
  labs(x = "", y = "Relative Search Volume Index") +
  theme_minimal(base_size = 14, base_family = "cmunsi") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text = element_text(color = "black"),
        axis.line = element_line(color = "black"))

############################
# Weather
############################
y<- weather_ts

dates <- seq(as.Date("2004-01-01"), as.Date("2019-12-01"), by = "month")
df <- data.frame(date = dates, y = as.numeric(y))

ggplot(df, aes(date, y)) +
  geom_line(linewidth = 0.7, color = "black") +
  scale_x_date(breaks = seq(as.Date("2004-01-01"), as.Date("2019-01-01"), by = "1 year"),
               date_labels = "%Y-%m",
               expand = expansion(mult = c(0.01, 0.01))) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.02))) +
  labs(x = "", y = "Maximum Air Temperature Celcius") +
  theme_minimal(base_size = 14, base_family = "cmunsi") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text = element_text(color = "black"),
        axis.line = element_line(color = "black"))


############################
# Imports of corn from the U.S.
############################
y <- corn_impus / 1e6

dates <- seq(as.Date("2004-01-01"), as.Date("2019-12-01"), by = "month")
df <- data.frame(date = dates, y = as.numeric(y))

ggplot(df, aes(date, y)) +
  geom_line(linewidth = 0.7, color = "black") +
  scale_x_date(breaks = seq(as.Date("2004-01-01"), as.Date("2019-01-01"), by = "1 year"),
               date_labels = "%Y-%m",
               expand = expansion(mult = c(0.01, 0.01))) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.02))) +
  labs(x = "", y = "Millions of U.S. Dollars") +
  theme_minimal(base_size = 14, base_family = "cmunsi") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text = element_text(color = "black"),
        axis.line = element_line(color = "black"))

############################
# Imports of corn from the U.S.
############################
y <- corn_impus / 1e6
dy <- diff(y)
infy <- 100 * diff(log(y), lag = 1)

dates <- seq(as.Date("2004-02-01"), as.Date("2019-12-01"), by = "month")
df <- data.frame(date = dates, y = as.numeric(infy))

ggplot(df, aes(date, y)) +
  geom_line(linewidth = 0.7, color = "black") +
  scale_x_date(breaks = seq(as.Date("2004-01-01"), as.Date("2019-01-01"), by = "1 year"),
               date_labels = "%Y-%m",
               expand = expansion(mult = c(0.01, 0.01))) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.02))) +
  labs(x = "", y = "Monthly growth (%)") +
  theme_minimal(base_size = 14, base_family = "cmunsi") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text = element_text(color = "black"),
        axis.line = element_line(color = "black"))
