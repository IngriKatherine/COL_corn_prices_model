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
pacman::p_load(dplyr,tidyverse, ggplot2, urca, remotes, 
               rsdmx, AzureAuth, zoo, forecast, tsibble,
               tidyr, stringr, knitr, kableExtra, fredr,
               lubridate, ncdf4, terra, )

############################
# Import Excel
############################

corn = readxl::read_xls("data/IPC.xls", sheet="corn", col_names = TRUE)
corn_ts <- ts(corn$`Número Índice`, start = c(1999, 1), frequency = 12)
end(corn_ts) #Correct

