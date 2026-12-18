############################################################
# Project: Final: Model of Colombia corn prices, weather, google
#           trends and imports
# File:    01_final_IQ.R
# Author:  Ingri Katherine Quevedo Rocha
# Created: 2026-04-18
############################################################

############################
# Environment Setup
############################

rm(list = ls())
set.seed(123)

setwd("C:/Users/k_the/main/01_timeseries/midterm_final")

pacman::p_load(
  dplyr, tidyverse, ggplot2, urca, zoo, forecast, tsibble,
  tidyr, stringr, knitr, kableExtra, lubridate, scales,
  gtrendsR, terra, sf, ncdf4, comtradr, httr, jsonlite,
  showtext, sysfonts, vars
)

# Custom font for plots
#font_add("cmunsi", "C:/Users/k_the/Downloads/computer-modern/cmunss.ttf")
#showtext_auto()

############################
# Helper Functions
############################
stationarity_evaluationfull<-function(y,remove_na=TRUE,plot_file="stationarity_evaluation_y.png",lag_max=24,...){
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
  grDevices::png(plot_file,width=2400,height=1200,res=300)
  op<-par(no.readonly=TRUE)
  on.exit({par(op);grDevices::dev.off()},add=TRUE)
  par(mfrow=c(1,2),las=1,mar=c(6.2,4.5,2,1),oma=c(0,0,0,0))
  # Visual Inspection
  plot(y,type="l",lwd=2,col="black",xlab="Period",ylab="Value",main="Visual Inspection")
  # Mean lines over each segment (match x to each segment)
  segments(x[1],m1,x[b1],m1,col="red",lwd=2,lty=2)
  segments(x[b1+1],m2,x[b2],m2,col="red",lwd=2,lty=2)
  segments(x[b2+1],m3,x[n],m3,col="red",lwd=2,lty=2)
  # ---- Bottom annotation ADF and heuristic test ----
  mtext(bottom_note,side=1,line=4.2,adj=0,cex=0.9)
  # ACF
  stats::acf(y,lag.max=lag_max,col="black",lwd=2,xlab="Lag",ylab="Autocorrelation",main="",plot=TRUE)
  title("ACF",line=1)
  box(bty="l")
  invisible(list(adf=adf_obj,adf_tau=teststat,sd_ratio=ratio_sd,sd_ratio2=ratio_sd2,plot_file=plot_file))
}

# -- Reusable ggplot theme -------------------------------------------------
ts_theme <- function() {
  list(
    scale_x_date(
      breaks = seq(as.Date("2004-01-01"), as.Date("2019-01-01"), by = "1 year"),
      date_labels = "%Y-%m",
      expand = expansion(mult = c(0.01, 0.01))
    ),
    scale_y_continuous(expand = expansion(mult = c(0.02, 0.02))),
    theme_minimal(base_size = 14, base_family = "cmunsi"),
    theme(
      axis.text.x  = element_text(angle = 45, hjust = 1),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      axis.text  = element_text(color = "black"),
      axis.line  = element_line(color = "black")
    )
  )
}

# -- Train / test split for ts objects -------------------------------------
split_ts <- function(data, test_periods) {
  n     <- length(data)
  train <- window(data, end   = time(data)[n - test_periods])
  test  <- window(data, start = time(data)[n - test_periods + 1])
  list(train = train, test = test)
}

############################################################
# SECTION 0: BRING DATA  - SPLIT
############################################################

load("data/work_data.RData")

dates <- seq(as.Date("2004-01-01"), as.Date("2019-12-01"), by = "month")

cornsplit <- split_ts(corn_ts, test_periods = 6)
tradesplit <- split_ts(corn_impus, test_periods = 6)
weathersplit <- split_ts(weather_ts, test_periods = 6)
protestssplit <- split_ts(protesta_ts, test_periods = 6)
cornslplit <- split_ts(cornpriceind, test_periods = 6)
tradeslplit <- split_ts(corn_impus_levels, test_periods = 6)

############################################################
# SECTION 1: CO-INTEGRATION
############################################################

prices_lev <- cornslplit$train
trade_lev <- tradeslplit$train

uhat<-resid(lm(prices_lev~trade_lev))

st1 <- stationarity_evaluationfull(uhat, plot_file = "latex/st_uhatpctc.png", lag_max = 48)

# No cointegrated in levels

############################################################
# SECTION 2: VAR MODEL
############################################################
prices <- cornsplit$train
trade <- tradesplit$train
weather <- weathersplit$train
protests <- protestssplit$train

series_train <-cbind(prices, trade, weather, protests)

mod <- VAR(series_train, lag.max = 6, 
           type = "const", ic = "AIC")
AIC(mod) # 4758.387

## WEATHER AS EXOGENOUS
weather_lag1 <- stats::lag(weather, -1)
weather_lag2 <- stats::lag(weather, -2)
weather_lag3 <- stats::lag(weather, -3)
weather_lag4 <- stats::lag(weather, -4)
weather_lag5 <- stats::lag(weather, -5)
weather_lag6 <- stats::lag(weather, -6)

data_all <- na.omit(cbind(prices, trade, protests, weather_lag6, weather_lag5, weather_lag4, weather_lag3, weather_lag2, weather_lag1, weather))
mod <- VAR(data_all[, 1:3], lag.max = 6, 
           type = "const", ic = "AIC", exogen=data_all[, -(1:3)])
AIC(mod) # 4272.217

# Removing the contemporaneous
data_all <- na.omit(cbind(prices, trade, protests, weather_lag6, weather_lag5, weather_lag4, weather_lag3, weather_lag2, weather_lag1))
mod <- VAR(data_all[, 1:3], lag.max = 6, 
           type = "const", ic = "AIC", exogen=data_all[, -(1:3)])
AIC(mod) # 4269.357

# Reducing one lag
data_all <- na.omit(cbind(prices, trade, protests, weather_lag5, weather_lag4, weather_lag3, weather_lag2, weather_lag1))
mod <- VAR(data_all[, 1:3], lag.max = 6, 
           type = "const", ic = "AIC", exogen=data_all[, -(1:3)])
AIC(mod) # 4286.027 IT GOES UP!!

### SELECTED MODEL: 3 lags of each endogenous and 6 lags of weather:
data_all <- na.omit(cbind(prices, trade, protests, weather_lag6, weather_lag5, weather_lag4, weather_lag3, weather_lag2, weather_lag1))
mod <- VAR(data_all[, 1:3], lag.max = 6, 
           type = "const", ic = "AIC", exogen=data_all[, -(1:3)])

# --- Significance stars ---
sig_stars <- function(pval) {
  ifelse(pval < 0.01, "***",
         ifelse(pval < 0.05, "**",
                ifelse(pval < 0.1, "*", "")))
}

# --- Extract equations ---
eq_names <- names(mod$varresult)

# Get all coefficient names safely (union across equations)
coef_names <- unique(unlist(lapply(mod$varresult, function(eq) {
  rownames(summary(eq)$coefficients)
})))

# Initialize LaTeX rows
latex_rows <- c()

for (coef in coef_names) {
  
  coef_line <- coef
  se_line   <- ""
  
  for (eq_name in eq_names) {
    eq <- mod$varresult[[eq_name]]
    coefs <- summary(eq)$coefficients
    
    if (coef %in% rownames(coefs)) {
      est <- coefs[coef, "Estimate"]
      se  <- coefs[coef, "Std. Error"]
      p   <- coefs[coef, "Pr(>|t|)"]
      
      stars <- sig_stars(p)
      
      coef_line <- paste0(coef_line, " & ",
                          sprintf("%.4f%s", est, stars))
      se_line   <- paste0(se_line, " & (",
                          sprintf("%.4f", se), ")")
    } else {
      coef_line <- paste0(coef_line, " & ")
      se_line   <- paste0(se_line, " & ")
    }
  }
  
  coef_line <- paste0(coef_line, " \\\\")
  se_line   <- paste0(" ", se_line, " \\\\")
  
  latex_rows <- c(latex_rows, coef_line, se_line)
}

# --- Build full LaTeX table ---
latex_table <- c(
  "\\begin{table}[htbp]",
  "\\centering",
  "\\caption{VAR Estimation Results}",
  "\\begin{tabular}{l", paste(rep("c", length(eq_names)), collapse=""), "}",
  "\\toprule",
  paste(" &", paste(eq_names, collapse=" & "), "\\\\"),
  "\\midrule",
  latex_rows,
  "\\bottomrule",
  "\\end{tabular}",
  "\\end{table}"
)

writeLines(latex_table, "latex/VAR_results.tex")

############################################################
# SECTION 3: INNOVATION ACCOUNTING
############################################################
irf(mod)
plot(irf(mod))

###################
## Changing ordering: CHOLESKY EXGONEOUS TO ENDOGENOUS: Trade, Protests, Prices
###################

data_all <- na.omit(cbind(trade, protests, prices, weather_lag6, weather_lag5, weather_lag4, weather_lag3, weather_lag2, weather_lag1))
mod <- VAR(data_all[, 1:3], lag.max = 6, 
           type = "const", ic = "AIC", exogen=data_all[, -(1:3)])

###################
## IFR
###################

n_ahead   <- 6
n_boot    <- 1000
irf_obj   <- irf(mod,
                 n.ahead    = n_ahead,
                 boot       = TRUE,
                 ci         = 0.95,
                 runs       = n_boot,
                 ortho      = TRUE)   # Cholesky orthogonalisation


###################
## Extract for plot
###################
var_names   <- c("trade", "protests", "prices")          # c("Y1","Y2","Y3")
shock_names <- var_names                   # one shock per variable
periods     <- 0:n_ahead

extract_irf_df <- function(shock) {
  irf_mat   <- as.data.frame(irf_obj$irf[[shock]])
  lower_mat <- as.data.frame(irf_obj$Lower[[shock]])
  upper_mat <- as.data.frame(irf_obj$Upper[[shock]])
  
  colnames(irf_mat) <- colnames(lower_mat) <- colnames(upper_mat) <- var_names
  
  irf_mat$period   <- periods
  lower_mat$period <- periods
  upper_mat$period <- periods
  
  irf_long   <- pivot_longer(irf_mat,   -period, names_to = "variable", values_to = "irf")
  lower_long <- pivot_longer(lower_mat, -period, names_to = "variable", values_to = "lower")
  upper_long <- pivot_longer(upper_mat, -period, names_to = "variable", values_to = "upper")
  
  df <- irf_long |>
    left_join(lower_long, by = c("period", "variable")) |>
    left_join(upper_long, by = c("period", "variable")) |>
    mutate(
      shock = shock,
      title = paste0("Response of ", variable, " to ", shock)
    )
  df
}

df_irf_all <- bind_rows(lapply(shock_names, extract_irf_df))


var_labels <- c(
  prices   = "Delta~italic(pc)[t]",
  trade    = "Delta~italic(ec)[t]",
  protests = "italic(si)[t]"
)

df_irf_all <- df_irf_all |>
  mutate(
    var_label   = var_labels[variable],
    shock_label = var_labels[shock],
    title = paste0(
      "'Response of'~", var_label,
      "~'to 1'~sigma~'shock to'~", shock_label
    )
  )

for (shock in shock_names) {
  
  df_irf <- df_irf_all |> 
    filter(shock == !!shock) |>
    mutate(title = factor(title, levels = unique(title)))  # <- key fix
  
  p <- ggplot(df_irf, aes(x = period)) +
    geom_ribbon(aes(ymin = lower, ymax = upper),
                fill = "#378ADD", alpha = 0.15) +
    geom_line(aes(y = irf),
              colour = "#378ADD", linewidth = 0.9) +
    geom_hline(yintercept = 0,
               linetype = "dashed", colour = "#888780", linewidth = 0.5) +
    facet_wrap(~ title, ncol = 2, scales = "free_y",
               labeller = label_parsed) +           # <- back to label_parsed
    scale_x_continuous(breaks = seq(0, 12, by = 3)) +
    labs(
      x = "", y = ""
    ) +
    theme_minimal(base_size = 12) +
    theme(
      strip.text       = element_text(size = 10, face = "bold"),
      panel.grid.minor = element_blank()
    )
  
  filename <- paste0("latex/irf_shock_", shock, ".png")
  ggsave(filename, plot = p, width = 8, height = 4, dpi = 150)
  message("Saved: ", filename)
}


###### One standard deviation shock
sd(data_all[,1])
sd(data_all[,2])
sd(data_all[,3])

##########################################################
## forecast error variance decompositions
##########################################################

fevd_obj <- fevd(mod, n.ahead = n_ahead)
print(fevd_obj)
plot(fevd_obj)

df_fevd_all <- bind_rows(
  
  lapply(names(fevd_obj), function(resp) {
    
    as.data.frame(fevd_obj[[resp]]) |>
      mutate(
        period   = 1:n(),
        variable = resp
      ) |>
      pivot_longer(
        cols = -c(period, variable),
        names_to = "shock",
        values_to = "fevd"
      )
  })
)

############################
## Labels
############################

var_labels <- c(
  prices   = "Delta~italic(pc)[t]",
  trade    = "Delta~italic(ec)[t]",
  protests = "italic(si)[t]"
)

shock_labels <- c(
  prices   = "Delta~italic(pc)[t]",
  trade    = "Delta~italic(ec)[t]",
  protests = "italic(si)[t]"
)

df_fevd_all <- df_fevd_all |>
  mutate(
    variable_f = factor(
      variable,
      levels = c("trade", "protests", "prices")
    ),
    
    shock_f = factor(
      shock,
      levels = c("trade", "protests", "prices"),
      labels = unname(shock_labels)
    ),
    
    facet_label = var_labels[variable]
  )

############################
## Stacked bar FEVD plot
############################

p <- ggplot(
  df_fevd_all,
  aes(
    x = factor(period),
    y = fevd,
    fill = shock_f
  )
) +
  
  geom_col(width = 0.8) +
  
  facet_wrap(
    ~ facet_label,
    ncol = 1,
    scales = "fixed",
    labeller = label_parsed
  ) +
  
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  scale_fill_manual(
    values = c(
      "#001CC7",
      "#C7BFBF",
      "#FF0000"
    ),
    
    labels = parse(text = c(
      "Delta~italic(ec)[t]",
      "italic(si)[t]",
      "Delta~italic(pc)[t]"
    )),
    
    name = NULL
  ) +
  
  labs(
    x = "Horizon",
    y = "Forecast Error Variance Share"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    strip.text       = element_text(size = 10, face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position  = "bottom"
  )

print(p)

ggsave("latex/fevd_stacked.png", plot = p, width = 7, height = 7, dpi = 150)

############################################################
# SECTION 4: FORECAST VAR vs AR(3)
############################################################
data_all <- na.omit(cbind(trade, protests, prices, weather_lag6, weather_lag5, weather_lag4, weather_lag3, weather_lag2, weather_lag1))
mod <- VAR(data_all[, 1:3], lag.max = 6, 
           type = "const", ic = "AIC", exogen=data_all[, -(1:3)])

## WEATHER AS EXOGENOUS (EXOGENOUS FUTURE VALUES)
weather_raw <- as.numeric(weather_ts)
n            <- length(weather_raw)
test_idx     <- (n - n_ahead + 1):n
exog_future <- sapply(6:1, function(k) {
  weather_raw[test_idx - k]
})
colnames(exog_future) <- paste0("weather_lag", 6:1)

# ── VAR Forecast ─────────────────────────────────────────────────────────────
forecast_var    <- predict(mod, n.ahead = n_ahead, dumvar = exog_future)
prices_forecast <- forecast_var$fcst$prices

# ── ARMA Forecast ─────────────────────────────────────────────────────────────
m1 <- Arima(prices, order = c(3, 0, 0)); summary(m1)   # ARMA(3,0,0)
fc <- lapply(list(m1), forecast, h = 6)

# ── Actual Value ─────────────────────────────────────────────────────────────
prices_t <- cornsplit$test

############################################################
# Plot
############################################################
forecast_dates <- seq(as.Date("2019-07-01"), by = "1 month", length.out = 6)

check_df <- data.frame(
  date   = forecast_dates,
  actual = as.numeric(prices_t),
  # VAR forecast
  var_fc = prices_forecast[, "fcst"],
  var_lo = prices_forecast[, "lower"],
  var_up = prices_forecast[, "upper"],
  # ARMA forecast
  arma_fc = as.numeric(fc[[1]]$mean),
  arma_lo = as.numeric(fc[[1]]$lower[, "95%"]),
  arma_up = as.numeric(fc[[1]]$upper[, "95%"])
)

plot_df <- check_df %>%
  pivot_longer(cols      = c(actual, var_fc, arma_fc),
               names_to  = "series",
               values_to = "value") %>%
  mutate(series = factor(series,
                         levels = c("actual", "var_fc", "arma_fc"),
                         labels = c("Actual", "VAR Forecast", "ARMA(3,0,0) Forecast")))

# ── 3. Palettes ───────────────────────────────────────────────────────────────
series_colors <- c("Actual"               = "#1a1a2e",
                   "VAR Forecast"         = "#e94560",
                   "ARMA(3,0,0) Forecast" = "#0f7173")

series_lty    <- c("Actual"               = "solid",
                   "VAR Forecast"         = "dashed",
                   "ARMA(3,0,0) Forecast" = "dotdash")

series_size   <- c("Actual"               = 1.0,
                   "VAR Forecast"         = 0.8,
                   "ARMA(3,0,0) Forecast" = 0.8)

ts_theme <- function() {
  list(
    scale_x_date(
      breaks      = forecast_dates,
      date_labels = "%b %Y",
      expand      = expansion(mult = c(0.01, 0.01))
    ),
    scale_y_continuous(expand = expansion(mult = c(0.02, 0.02))),
    theme_minimal(base_size = 12),
    theme(
      axis.text.x        = element_text(angle = 45, hjust = 1, size = 10),
      axis.text          = element_text(color = "black", size = 12),
      axis.title         = element_text(size = 12),
      axis.line          = element_line(color = "black", linewidth = 0.5),
      panel.border       = element_rect(color = "black", fill = NA, linewidth = 0.5),
      legend.position    = "bottom",
      legend.title       = element_blank(),
      legend.text        = element_text(size = 12),
      plot.title         = element_text(size = 16, face = "bold", hjust = 0.5),
      plot.subtitle      = element_text(size = 12, hjust = 0.5, color = "grey40"),
      plot.caption       = element_text(size = 10, color = "grey50", hjust = 1)
    ),
    guides(                                        # ← added here
      colour    = guide_legend(nrow = 2),
      linetype  = guide_legend(nrow = 2),
      linewidth = guide_legend(nrow = 2),
      fill      = guide_legend(nrow = 2)
    )
  )
}

p <- ggplot(plot_df, aes(x = date, y = value,
                         colour    = series,
                         linetype  = series,
                         linewidth = series)) +
  # VAR CI ribbon
  geom_ribbon(data        = check_df,
              aes(x = date, ymin = var_lo, ymax = var_up,
                  fill = "CI 95% VAR"),
              inherit.aes = FALSE,
              alpha       = 0.15) +
  # ARMA CI ribbon
  geom_ribbon(data        = check_df,
              aes(x = date, ymin = arma_lo, ymax = arma_up,
                  fill = "CI 95% ARMA(3,0,0)"),
              inherit.aes = FALSE,
              alpha       = 0.15) +
  geom_line() +
  geom_point(data = filter(plot_df, series == "Actual"),
             aes(colour = series), size = 2.5, show.legend = FALSE) +
  scale_colour_manual(values = series_colors) +
  scale_linetype_manual(values = series_lty) +
  scale_linewidth_manual(values = series_size) +
  scale_fill_manual(
    name   = NULL,
    values = c("CI 95% VAR"          = "#e94560",
               "CI 95% ARMA(3,0,0)"  = "#0f7173")
  ) +
  labs(
    title    = "Out-of-Sample Forecast Comparison",
    subtitle = "VAR and ARMA(3,0,0) against actual values",
    x        = NULL,
    y        = "Monthly growth corn prices %",
    caption  = "Note: forecasts generated from models estimated on pre-test data."
  ) +
  ts_theme()
p

ggsave("latex/forecast_var_arma.png", plot = p, width = 8, height = 4, dpi = 150)

############################################################
# MSE
############################################################
# ── Actual test values ────────────────────────────────────────────────────────
actual <- as.numeric(prices_t)

# ── ARMA MSE ─────────────────────────────────────────────────────────────────
arma_pred <- as.numeric(fc[[1]]$mean)
mse_arma  <- mean((actual - arma_pred)^2)

# ── VAR MSE ──────────────────────────────────────────────────────────────────
var_pred <- prices_forecast[, "fcst"]
mse_var  <- mean((actual - var_pred)^2)

cat(sprintf("ARMA(3,0,0) MSE: %.4f\n", mse_arma))
cat(sprintf("VAR         MSE: %.4f\n", mse_var))

#### End of script
rm(list = ls()); gc()
