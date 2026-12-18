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

#####################################
# Stationarity Evaluation Function
#####################################
stationarity_evaluation<-function(y,remove_na=TRUE,plot_file="stationarity_evaluation_y.png",lag_max=24,...){
  if(!requireNamespace("urca",quietly=TRUE))stop("Package 'urca' is required. Install it with: install.packages('urca')")
  # NA handling
  if(any(is.na(y))){
    if(remove_na){
      warning("Input y contains NA values; they have been removed.")
      y<-y[!is.na(y)]
    }else stop("Input y contains NA values. Set remove_na = TRUE.")
  }
  # ---- ADF test (urca::ur.df) ----
  adf_obj<-urca::ur.df(y,selectlags="AIC",...)
  cat("\n--- ADF test (urca::ur.df) ---\n")
  print(summary(adf_obj))
  #Extract ADF test statistic
  teststat<-adf_obj@teststat
  # ---- Standard Deviation heuristic test ----
  sd_level<-sd(y)
  sd_diff<-sd(diff(y))
  sd_diff2<-sd(diff(diff(y)))
  ratio_sd<-sd_diff/sd_level
  ratio_sd2<-sd_diff2/sd_diff
  cat("\nStandard Deviation (level):",sd_level,
      "\nStandard Deviation (first difference):",sd_diff,
      "\nStandard Deviation (second difference):",sd_diff2,"\n",
      "\nStandard Deviation ratio:",ratio_sd,"\n",
      "\nStandard Deviation ratio second difference:",ratio_sd2,"\n")
  # ---- Bottom annotation text ----
  adf_txt<-if(is.finite(teststat))sprintf("ADF test-statistic: %.3f",teststat)else"ADF test statistic: NA"
  ratio_txt<-if(is.finite(ratio_sd))sprintf("SD(Δy)/SD(y): %.3f",ratio_sd)else"SD(Δy)/SD(y): NA"
  ratio2_txt<-if(is.finite(ratio_sd2))sprintf("SD(Δ2y)/SD(Δy): %.3f",ratio_sd2)else"SD(Δ2y)/SD(Δy): NA"
  bottom_note<-paste(adf_txt,ratio_txt,ratio2_txt,sep="   |   ")
  # ---- Plots ----
  n<-length(y)
  x<-time(y)
  # Define breakpoints for three periods
  b1<-floor(n/3)
  b2<-floor(2*n/3)
  # Compute means for each segment
  m1<-mean(y[1:b1],na.rm=TRUE)
  m2<-mean(y[(b1+1):b2],na.rm=TRUE)
  m3<-mean(y[(b2+1):n],na.rm=TRUE)
  grDevices::png(plot_file, width = 2200, height = 1400, res = 300)
  op<-par(no.readonly=TRUE)
  on.exit({par(op);grDevices::dev.off()},add=TRUE)
  par(
    mfrow = c(1, 1),
    mar = c(2.2, 2.6, 0.5, 0.2),
    oma = c(1.2, 0, 0, 0),
    cex.lab  = 1.8,  # axis labels
    cex.axis = 1.8   # axis numbers
  )
  # ACF
  stats::acf(y, lag.max = 48, main = "")
  # ---- Bottom annotation ADF and heuristic test ----
  mtext(bottom_note, side = 1, outer = TRUE, line = 0.1, cex = 2.5)
  invisible(list(adf=adf_obj,adf_tau=teststat,sd_ratio=ratio_sd,sd_ratio2=ratio_sd2))
}

############################
# LOAD DATA
############################
load("data/work_data.RData")

############################
# Colombia Corn Prices
############################
y<- corn_ts
### Stationarity evaluation
y1 <- stationarity_evaluation(y, plot_file = "output/stev_cornp.png")

############################
# Google Search Trends Protest
############################

y<- protesta_ts
### Stationarity evaluation
y2 <- stationarity_evaluation(y, plot_file = "output/stev_gog_protest_ind.png")

############################
# Weather
############################
y<- weather_ts
### Stationarity evaluation
y3 <- stationarity_evaluation(y, plot_file = "output/stev_weather.png")

############################
# Imports of corn from the U.S.
############################
y <- corn_impus
### Stationarity evaluation
y4 <- stationarity_evaluation(y, plot_file = "output/stev_trade.png")
dy <- diff(y)
dy1 <- stationarity_evaluation(dy, plot_file = "output/stev_trade_d.png")
infy <- 100 * diff(log(y), lag = 1)
infy1 <- stationarity_evaluation(infy, plot_file = "output/stev_trade_g.png")
