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

rm(list = ls())
set.seed(123)

setwd("C:/Users/k_the/main/01_timeseries/midterm")

pacman::p_load(
  dplyr, tidyverse, ggplot2, urca, zoo, forecast, tsibble,
  tidyr, stringr, knitr, kableExtra, lubridate, scales,
  gtrendsR, terra, sf, ncdf4, comtradr, httr, jsonlite,
  showtext, sysfonts
)

# Custom font for plots
font_add("cmunsi", "C:/Users/k_the/Downloads/computer-modern/cmunss.ttf")
showtext_auto()


############################
# Helper Functions
############################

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

# -- Stationarity evaluation: ADF + SD heuristic + ACF plot ---------------
stationarity_evaluation <- function(y, remove_na = TRUE,
                                    plot_file = "stationarity_evaluation_y.png",
                                    lag_max = 24, ...) {
  if (!requireNamespace("urca", quietly = TRUE))
    stop("Package 'urca' required. Install with install.packages('urca').")

  if (any(is.na(y))) {
    if (remove_na) { warning("NA values removed."); y <- y[!is.na(y)] }
    else stop("NA values in y. Set remove_na = TRUE.")
  }

  # ADF test
  adf_obj  <- urca::ur.df(y, selectlags = "AIC", ...)
  cat("\n--- ADF test (urca::ur.df) ---\n"); print(summary(adf_obj))
  teststat <- adf_obj@teststat

  # SD heuristic
  sd_level <- sd(y); sd_diff <- sd(diff(y)); sd_diff2 <- sd(diff(diff(y)))
  ratio_sd  <- sd_diff / sd_level; ratio_sd2 <- sd_diff2 / sd_diff
  cat(sprintf(
    "\nSD level: %.4f | SD(Δy): %.4f | SD(Δ2y): %.4f\nSD ratio: %.4f | SD ratio2: %.4f\n",
    sd_level, sd_diff, sd_diff2, ratio_sd, ratio_sd2
  ))

  # ACF plot with annotation
  bottom_note <- paste(
    sprintf("ADF: %.3f", teststat),
    sprintf("SD(Δy)/SD(y): %.3f", ratio_sd),
    sprintf("SD(Δ2y)/SD(Δy): %.3f", ratio_sd2),
    sep = "   |   "
  )
  grDevices::png(plot_file, width = 2200, height = 1400, res = 300)
  op <- par(no.readonly = TRUE)
  on.exit({ par(op); grDevices::dev.off() }, add = TRUE)
  par(mfrow = c(1, 1), mar = c(2.2, 2.6, 0.5, 0.2),
      oma = c(1.2, 0, 0, 0), cex.lab = 1.8, cex.axis = 1.8)
  stats::acf(y, lag.max = 48, main = "")
  mtext(bottom_note, side = 1, outer = TRUE, line = 0.1, cex = 2.5)

  invisible(list(adf = adf_obj, adf_tau = teststat,
                 sd_ratio = ratio_sd, sd_ratio2 = ratio_sd2))
}

# -- Export ARIMA results as LaTeX table -----------------------------------
arima_to_latex_table <- function(models,
                                 model_names = paste0("Model ", seq_along(models)),
                                 file = "table_arima.tex",
                                 ic   = c("AIC", "BIC"),
                                 digits = 3) {
  ic <- match.arg(ic, choices = c("AIC", "BIC", "AICc"), several.ok = TRUE)

  # Canonical coefficient name mapping
  canon_term <- function(x) {
    if (x %in% c("intercept", "mean")) return("alpha")
    if (x == "drift")                  return("delta")
    if (str_detect(x, "^ar\\d+$"))    return(paste0("phi",   str_extract(x, "\\d+")))
    if (str_detect(x, "^ma\\d+$"))    return(paste0("theta", str_extract(x, "\\d+")))
    if (str_detect(x, "^sar\\d+$"))   return(paste0("Phi",   str_extract(x, "\\d+")))
    if (str_detect(x, "^sma\\d+$"))   return(paste0("Theta", str_extract(x, "\\d+")))
    x
  }

  # LaTeX label and section per canonical term
  label_section <- function(term) {
    if (term == "alpha") return(list(section = "Deterministic Parameters", label = "$\\alpha$",  order = 1L))
    if (term == "delta") return(list(section = "Deterministic Parameters", label = "$\\delta$",  order = 2L))
    if (str_detect(term, "^phi\\d+$")) {
      k <- as.integer(str_extract(term, "\\d+"))
      return(list(section = "ARMA Parameters",     label = paste0("$\\phi_{",   k, "}$"), order = 10L + k))
    }
    if (str_detect(term, "^theta\\d+$")) {
      k <- as.integer(str_extract(term, "\\d+"))
      return(list(section = "ARMA Parameters",     label = paste0("$\\theta_{", k, "}$"), order = 20L + k))
    }
    if (str_detect(term, "^Phi\\d+$")) {
      k <- as.integer(str_extract(term, "\\d+"))
      return(list(section = "Seasonal Parameters", label = paste0("$\\Phi_{",   k, "}$"), order = 30L + k))
    }
    if (str_detect(term, "^Theta\\d+$")) {
      k <- as.integer(str_extract(term, "\\d+"))
      return(list(section = "Seasonal Parameters", label = paste0("$\\Theta_{", k, "}$"), order = 40L + k))
    }
    list(section = "Other Parameters", label = term, order = 90L)
  }

  # Extract coefficients + SEs from a model
  extract_coef <- function(m) {
    cf <- stats::coef(m)
    V  <- tryCatch(stats::vcov(m), error = function(e) NULL)
    se <- rep(NA_real_, length(cf)); names(se) <- names(cf)
    if (!is.null(V)) {
      vn <- colnames(V)
      if (!is.null(vn)) {
        common <- intersect(names(cf), vn)
        if (length(common)) se[common] <- sqrt(diag(V[common, common, drop = FALSE]))
      } else if (nrow(V) == length(cf)) {
        se <- sqrt(diag(V)); names(se) <- names(cf)
      }
    }
    tibble::tibble(term_raw = names(cf),
                   term     = vapply(names(cf), canon_term, character(1)),
                   estimate = as.numeric(cf), se = as.numeric(se)) |>
      group_by(term) |>
      summarise(estimate = first(estimate), se = first(se), .groups = "drop")
  }

  fmt_est <- function(x) if (is.na(x)) "" else formatC(x, digits = digits, format = "f")
  fmt_se  <- function(x) if (is.na(x)) "" else paste0("(", formatC(x, digits = digits, format = "f"), ")")

  get_order_val <- function(m, component) {
    if (!inherits(m, "Arima")) return(NA_real_)
    ord <- tryCatch(forecast::arimaorder(m), error = function(e) NULL)
    if (!is.null(ord) && component %in% names(ord)) return(ord[[component]])
    idx <- switch(component, d = 6L, D = 7L, NA_integer_)
    if (!is.na(idx) && !is.null(m$arma) && length(m$arma) >= idx) m$arma[idx] else NA_real_
  }
  get_ic <- function(m, cr) switch(cr, AIC = AIC(m), BIC = BIC(m), AICc = forecast::AICc(m), NA_real_)

  coef_all <- lapply(models, extract_coef)

  max_lag <- function(prefix) {
    hits <- unlist(lapply(coef_all, `[[`, "term"))
    hits <- hits[str_detect(hits, paste0("^", prefix, "\\d+$"))]
    if (!length(hits)) 0L else max(as.integer(str_extract(hits, "\\d+")))
  }
  max_phi <- max_lag("phi"); max_theta <- max_lag("theta")
  max_Phi <- max(max_lag("Phi"), 1L); max_Theta <- max(max_lag("Theta"), 1L)

  forced_terms <- c(
    "alpha", "delta",
    if (max_phi   > 0) paste0("phi",   seq_len(max_phi))   else character(0),
    if (max_theta > 0) paste0("theta", seq_len(max_theta)) else character(0),
    paste0("Phi", seq_len(max_Phi)), paste0("Theta", seq_len(max_Theta))
  )

  template <- tibble::tibble(term = forced_terms) |>
    rowwise() |>
    mutate(tmp = list(label_section(term)), section = tmp$section,
           Parameter = tmp$label, term_order = tmp$order) |>
    ungroup() |>
    select(term, section, Parameter, term_order)

  base_rows <- bind_rows(
    template |> mutate(row_type = "est", row_order = 1L),
    template |> mutate(row_type = "se",  row_order = 2L, Parameter = "")
  ) |> arrange(section, term_order, term, row_order) |> select(-row_order)

  wide <- base_rows
  for (j in seq_along(models)) {
    cj <- coef_all[[j]] |>
      mutate(cell_est = vapply(estimate, fmt_est, character(1)),
             cell_se  = vapply(se,  fmt_se,  character(1))) |>
      select(term, cell_est, cell_se)
    wide <- wide |>
      left_join(cj, by = "term") |>
      mutate(cell = if_else(row_type == "est", cell_est, cell_se)) |>
      select(-cell_est, -cell_se) |>
      rename(!!model_names[j] := cell) |>
      mutate(!!model_names[j] := if_else(
        is.na(.data[[model_names[j]]]) | .data[[model_names[j]]] == "",
        "-", .data[[model_names[j]]]
      ))
  }

  # Diagnostics rows (d, D, IC)
  make_diag_row <- function(section, param, vals, order) {
    r <- tibble::tibble(section = section, Parameter = param, term_order = order)
    for (j in seq_along(models)) r[[model_names[j]]] <- vals[[j]]
    r
  }
  d_row  <- make_diag_row("ARMA Parameters",     "Order of Integration $d$",         lapply(models, \(m) formatC(get_order_val(m, "d"), digits = 0, format = "f")), 1e6)
  D_row  <- make_diag_row("Seasonal Parameters",  "Seasonal Order of Integration $D$", lapply(models, \(m) formatC(get_order_val(m, "D"), digits = 0, format = "f")), 1e6)
  ic_rows <- lapply(seq_along(ic), \(i)
    make_diag_row("Diagnostic Test Statistics", ic[i],
                  lapply(models, \(m) formatC(get_ic(m, ic[i]), digits = digits, format = "f")),
                  1e6 + i)) |> bind_rows()

  out <- wide |>
    select(section, term_order, Parameter, all_of(model_names)) |>
    bind_rows(d_row, D_row, ic_rows) |>
    mutate(across(all_of(model_names), ~ if_else(is.na(.x) | .x == "", "-", .x)))

  section_order <- c("Deterministic Parameters", "ARMA Parameters",
                     "Seasonal Parameters", "Other Parameters", "Diagnostic Test Statistics")
  out$section <- factor(out$section, levels = section_order)
  out <- arrange(out, section, term_order) |> select(-term_order)

  add_section_block <- function(df, sec, hline = FALSE) {
    df_sec <- filter(df, section == sec) |> select(-section)
    if (!nrow(df_sec)) return(NULL)
    header <- tibble::tibble(Parameter = paste0("\\textbf{", sec, "}"))
    for (nm in model_names) header[[nm]] <- ""
    if (hline) {
      hr <- tibble::tibble(Parameter = "\\hline")
      for (nm in model_names) hr[[nm]] <- ""
      return(bind_rows(hr, header, hr, df_sec))
    }
    bind_rows(header, df_sec)
  }

  out_render <- bind_rows(
    add_section_block(out, "Deterministic Parameters",     hline = TRUE),
    add_section_block(out, "ARMA Parameters",             hline = TRUE),
    add_section_block(out, "Seasonal Parameters",         hline = TRUE),
    add_section_block(out, "Other Parameters"),
    add_section_block(out, "Diagnostic Test Statistics",  hline = TRUE)
  )

  kbl <- out_render |>
    knitr::kable(format = "latex", booktabs = TRUE, escape = FALSE,
                 align = c("l", rep("c", length(model_names))),
                 col.names = c("\\textbf{Parameter}", paste0("\\textbf{", model_names, "}")),
                 caption = "Model estimation results", label = "tab:model_results") |>
    kableExtra::kable_styling(latex_options = "hold_position") |>
    kableExtra::row_spec(0, bold = TRUE)

  latex <- gsub("(?m)^\\s*\\\\hline\\s*&.*\\\\\\\\\\s*$", "\\\\hline",
                as.character(kbl), perl = TRUE)
  writeLines(latex, con = file)
  invisible(out)
}


############################################################
# SECTION 1: Data Collection & Cleaning
############################################################

############################
# Colombia Corn Prices
############################

corn       <- readxl::read_xls("data/IPC.xls", sheet = "corn", col_names = TRUE)
corn_ts    <- ts(corn$`Número Índice`, start = c(1999, 1), frequency = 12)
cornpriceind <- window(corn_ts, start = c(2004, 1), end = c(2019, 12))   # analysis window

############################
# Google Search Trends: Protests
############################

results <- gtrends(keyword = "%2Fm%2F01nd_n", geo = "CO",
                   time = "2004-01-01 2019-12-31")

protesta_m  <- results$interest_over_time |>
  mutate(hits = as.numeric(ifelse(hits == "<1", 0, hits))) |>
  group_by(month = floor_date(date, "month")) |>
  summarise(hits = max(hits, na.rm = TRUE), .groups = "drop")
protesta_ts <- ts(protesta_m$hits, start = c(2004, 1), frequency = 12)

############################
# Weather: Max Temperature by Department
############################

# Extracts average max temperature for corn-producing departments from NetCDF files
get_avg_tmax_by_dept <- function(yearmonth) {
  nc_path  <- paste0("data/tmax_mes_prom_1981_2023/tmax_", yearmonth, ".nc")
  shp_path <- "data/SHP_MGN2018_INTGRD_DEPTO/MGN_ANM_DPTOS.shp"
  if (!file.exists(nc_path)) stop("NetCDF not found: ", nc_path)

  nc   <- nc_open(nc_path)
  lon  <- ncvar_get(nc, "Lon"); lat <- ncvar_get(nc, "Lat"); tmpr <- ncvar_get(nc, "tmpr")
  nc_close(nc)
  tmpr[tmpr == -99] <- NA

  r         <- rast(t(tmpr), extent = ext(min(lon), max(lon), min(lat), max(lat)), crs = "EPSG:4326")
  dept      <- st_transform(st_read(shp_path, quiet = TRUE), crs = "EPSG:4326")
  zonal     <- extract(r, vect(dept), fun = mean, na.rm = TRUE)
  dept$avg_tmax <- zonal[, 2]

  dept |> st_drop_geometry() |>
    select(code = any_of(c("DPTO_CCDGO", "COD_DPTO", "CODIGO")),
           name = any_of(c("DPTO_CNMBR", "NOM_DPTO",  "NOMBRE"))) |>
    mutate(avg_tmax = dept$avg_tmax, yearmonth = yearmonth) |>
    arrange(desc(avg_tmax))
}

yearmonths  <- format(seq(as.Date("2004-01-01"), as.Date("2019-12-01"), by = "month"), "%Y%m")
all_results <- lapply(yearmonths, get_avg_tmax_by_dept)

# Filter to main corn-producing departments
weather_m  <- bind_rows(all_results) |>
  filter(code %in% c("05", "23", "41", "50", "70", "73", "76")) |>
  group_by(yearmonth) |>
  summarise(monthly_max = max(avg_tmax, na.rm = TRUE))
weather_ts <- ts(weather_m$monthly_max, start = c(2004, 1), frequency = 12)

############################
# U.S. Exports of Corn to Colombia (Census Bureau)
############################
# Note: Census API only covers from 2013; manual download used for full period

corn_usexportscol <- read.csv("data/us_census_exports_corn_COL.csv",
                              skip = 2, sep = ",", stringsAsFactors = FALSE) |>
  mutate(Time = trimws(as.character(Time))) |>
  filter(!grepl("^\\d{4}$", Time))  # drop annual totals

corn_usexportscol_ts <- ts(as.numeric(gsub(",", "", corn_usexportscol$Value...US.)),
                           start = c(2002, 1), frequency = 12)
corn_impus <- window(corn_usexportscol_ts, start = c(2004, 1), end = c(2019, 12))

############################
# Save Time Series
############################
save(corn_ts, protesta_ts, weather_ts, corn_impus, file = "data/work_data.RData")


############################################################
# SECTION 2: Descriptive Plots
############################################################

load("data/work_data.RData")

dates <- seq(as.Date("2004-01-01"), as.Date("2019-12-01"), by = "month")

# -- Corn price inflation (month-on-month log change) --
infcorn_ts <- 100 * diff(log(corn_ts), lag = 1)
y          <- window(infcorn_ts, start = c(2004, 1), end = c(2019, 12))

ggplot(data.frame(date = dates, y = as.numeric(y)), aes(date, y)) +
  geom_line(linewidth = 0.7, color = "black") +
  labs(x = "", y = "Month to month inflation (%)") +
  ts_theme()

cat("Mean corn inflation:", mean(y), "\n")

# -- Google Trends: protests --
ggplot(data.frame(date = dates, y = as.numeric(protesta_ts)), aes(date, y)) +
  geom_line(linewidth = 0.7, color = "black") +
  labs(x = "", y = "Relative Search Volume Index") +
  ts_theme()

# -- Weather: max temperature --
ggplot(data.frame(date = dates, y = as.numeric(weather_ts)), aes(date, y)) +
  geom_line(linewidth = 0.7, color = "black") +
  labs(x = "", y = "Maximum Air Temperature Celsius") +
  ts_theme()

# -- U.S. corn exports to Colombia (levels) --
ggplot(data.frame(date = dates, y = as.numeric(corn_impus / 1e6)), aes(date, y)) +
  geom_line(linewidth = 0.7, color = "black") +
  labs(x = "", y = "Millions of U.S. Dollars") +
  ts_theme()

# -- U.S. corn exports to Colombia (monthly growth rate) --
infy <- 100 * diff(log(corn_impus), lag = 1)
ggplot(data.frame(date = dates[-1], y = as.numeric(infy)), aes(date, y)) +
  geom_line(linewidth = 0.7, color = "black") +
  labs(x = "", y = "Monthly growth (%)") +
  ts_theme()


############################################################
# SECTION 3: Stationarity Evaluation
############################################################

load("data/work_data.RData")

stationarity_evaluation(corn_ts,    plot_file = "output/stev_cornp.png")
stationarity_evaluation(protesta_ts, plot_file = "output/stev_gog_protest_ind.png")
stationarity_evaluation(weather_ts,  plot_file = "output/stev_weather.png")
stationarity_evaluation(corn_impus,  plot_file = "output/stev_trade.png")
stationarity_evaluation(diff(corn_impus),                        plot_file = "output/stev_trade_d.png")
stationarity_evaluation(100 * diff(log(corn_impus), lag = 1),    plot_file = "output/stev_trade_g.png")


############################################################
# SECTION 4: ARIMA Modeling & Forecasting
############################################################

load("data/work_data.RData")

############################
# Colombia Corn Price: Train/Test Split
############################

data_split <- split_ts(corn_ts, test_periods = 6)
y     <- data_split$train
ytest <- data_split$test

# ACF / PACF for model identification
par(mfrow = c(1, 2), mar = c(4.1, 4.1, 1.5, 1))
stats::acf(y,  lag.max = 48, main = ""); title("ACF",  line = 0.5, cex.main = 1)
stats::pacf(y, lag.max = 48, main = ""); title("PACF", line = 0.5, cex.main = 1)

############################
# Model Estimation
############################

m1 <- Arima(y, order = c(3, 0, 0));           summary(m1)   # ARMA(3,0,0)
m2 <- Arima(y, order = c(2, 0, 0));           summary(m2)   # ARMA(2,0,0)
m3 <- Arima(y, order = c(3, 0, 1));           summary(m3)   # ARMA(3,0,1)
m4 <- Arima(y, order = c(3, 0, 0),
            seasonal = c(1, 0, 0));            summary(m4)   # SARMA(3,0,0)(1,0,0)

# Export coefficient table to LaTeX
arima_to_latex_table(
  models      = list(m1, m2, m3, m4),
  model_names = c("(1)", "(2)", "(3)", "(4)"),
  file        = "output/table_arima_cornprices.tex",
  ic          = c("AIC", "BIC")
)

############################
# Residual Diagnostics (best model: m1)
############################

par(mfrow = c(1, 1), mar = c(4.1, 4.1, 0.5, 1))
stats::acf(residuals(m1), lag.max = 48, main = "")

Box.test(residuals(m1), lag =  6, type = "Ljung-Box", fitdf = 3)
Box.test(residuals(m1), lag =  9, type = "Ljung-Box", fitdf = 3)
Box.test(residuals(m1), lag = 12, type = "Ljung-Box", fitdf = 3)

############################
# Forecast & Out-of-Sample MSE
############################

fc <- lapply(list(m1, m2, m3, m4), forecast, h = 6)
mse <- sapply(fc, function(f) mean((f$mean - ytest)^2))

cat(sprintf(
  "\nMSE ARMA(3,0,0):              %.4f\nMSE ARMA(2,0,0):              %.4f\nMSE ARMA(3,0,1):              %.4f\nMSE SARMA(3,0,0)(1,0,0):      %.4f\n",
  mse[1], mse[2], mse[3], mse[4]
))

# Forecast plot for best model (m1)
autoplot(fc[[1]]) +
  labs(x = "", y = "Month to month inflation (%)") +
  ts_theme()

#### End of script
rm(list = ls()); gc()
