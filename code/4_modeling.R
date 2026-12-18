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
# Export Model results in Latex function
#####################################
#####################################
# Export Model results in Latex function
#####################################
#####################################
# Export Model results in Latex function
#####################################
arima_to_latex_table <- function(
    models,
    model_names = paste0("Model ", seq_along(models)),
    file = "table_arima.tex",
    ic = c("AIC", "BIC"),
    digits = 3
) {
  
  # allow multiple information criteria
  ic <- match.arg(ic, choices = c("AIC", "BIC", "AICc"), several.ok = TRUE)
  
  # --- helpers ---
  extract_coef <- function(m) {
    cf <- stats::coef(m)
    V  <- tryCatch(stats::vcov(m), error = function(e) NULL)
    
    se <- rep(NA_real_, length(cf))
    names(se) <- names(cf)
    
    if (!is.null(V)) {
      vn <- colnames(V)
      if (!is.null(vn)) {
        common <- intersect(names(cf), vn)
        if (length(common) > 0) {
          se[common] <- sqrt(diag(V[common, common, drop = FALSE]))
        }
      } else if (nrow(V) == length(cf)) {
        se <- sqrt(diag(V))
        names(se) <- names(cf)
      }
    }
    
    # --- canonical term IDs used in the table ---
    canon_term <- function(x) {
      if (x %in% c("intercept", "mean")) return("alpha")
      if (x == "drift") return("delta")
      if (stringr::str_detect(x, "^ar\\d+$")) return(paste0("phi", stringr::str_extract(x, "\\d+")))
      if (stringr::str_detect(x, "^ma\\d+$")) return(paste0("theta", stringr::str_extract(x, "\\d+")))
      if (stringr::str_detect(x, "^sar\\d+$")) return(paste0("Phi", stringr::str_extract(x, "\\d+")))
      if (stringr::str_detect(x, "^sma\\d+$")) return(paste0("Theta", stringr::str_extract(x, "\\d+")))
      x
    }
    
    tibble::tibble(
      term_raw = names(cf),
      term     = vapply(names(cf), canon_term, character(1)),
      estimate = as.numeric(cf),
      se       = as.numeric(se)
    ) |>
      dplyr::group_by(term) |>
      dplyr::summarise(
        estimate = dplyr::first(estimate),
        se       = dplyr::first(se),
        .groups  = "drop"
      )
  }
  
  fmt_est <- function(est) {
    if (is.na(est)) return("")
    formatC(est, digits = digits, format = "f")
  }
  
  fmt_se <- function(se) {
    if (is.na(se)) return("")
    paste0("(", formatC(se, digits = digits, format = "f"), ")")
  }
  
  # Map coefficient names -> (section, LaTeX label, explicit within-section order)
  label_section <- function(term) {
    # Deterministic
    if (term == "alpha") return(list(section = "Deterministic Parameters", label = "$\\alpha$", order = 1L))
    if (term == "delta") return(list(section = "Deterministic Parameters", label = "$\\delta$", order = 2L))
    
    # Non-seasonal ARMA
    if (stringr::str_detect(term, "^phi\\d+$")) {
      k <- as.integer(stringr::str_extract(term, "\\d+"))
      return(list(section = "ARMA Parameters", label = paste0("$\\phi_{", k, "}$"), order = 10L + k))
    }
    if (stringr::str_detect(term, "^theta\\d+$")) {
      k <- as.integer(stringr::str_extract(term, "\\d+"))
      return(list(section = "ARMA Parameters", label = paste0("$\\theta_{", k, "}$"), order = 20L + k))
    }
    
    # Seasonal
    if (stringr::str_detect(term, "^Phi\\d+$")) {
      k <- as.integer(stringr::str_extract(term, "\\d+"))
      return(list(section = "Seasonal Parameters", label = paste0("$\\Phi_{", k, "}$"), order = 30L + k))
    }
    if (stringr::str_detect(term, "^Theta\\d+$")) {
      k <- as.integer(stringr::str_extract(term, "\\d+"))
      return(list(section = "Seasonal Parameters", label = paste0("$\\Theta_{", k, "}$"), order = 40L + k))
    }
    
    list(section = "Other Parameters", label = term, order = 90L)
  }
  
  get_d <- function(m) {
    if (inherits(m, "Arima")) {
      ord <- tryCatch(forecast::arimaorder(m), error = function(e) NULL)
      if (!is.null(ord) && "d" %in% names(ord)) return(ord[["d"]])
      if (!is.null(m$arma) && length(m$arma) >= 6) return(m$arma[6])
    }
    NA_real_
  }
  
  get_D <- function(m) {
    if (inherits(m, "Arima")) {
      ord <- tryCatch(forecast::arimaorder(m), error = function(e) NULL)
      if (!is.null(ord) && "D" %in% names(ord)) return(ord[["D"]])
      if (!is.null(m$arma) && length(m$arma) >= 7) return(m$arma[7])
    }
    NA_real_
  }
  
  get_ic_value <- function(m, criterion) {
    if (criterion == "AIC")  return(stats::AIC(m))
    if (criterion == "BIC")  return(stats::BIC(m))
    if (criterion == "AICc") return(forecast::AICc(m))
    NA_real_
  }
  
  # --- coefficient block ---
  coef_all <- lapply(models, extract_coef)
  
  # detect max lags present across all models (canonical IDs)
  get_max_lag <- function(prefix) {
    vals <- unlist(lapply(coef_all, function(df) df$term))
    hits <- vals[stringr::str_detect(vals, paste0("^", prefix, "\\d+$"))]
    if (length(hits) == 0) return(0L)
    max(as.integer(stringr::str_extract(hits, "\\d+")), na.rm = TRUE)
  }
  
  max_phi   <- get_max_lag("phi")
  max_theta <- get_max_lag("theta")
  max_Phi   <- get_max_lag("Phi")
  max_Theta <- get_max_lag("Theta")
  
  # --- force inclusion rules ---
  max_Phi   <- max(max_Phi, 1L)
  max_Theta <- max(max_Theta, 1L)
  
  forced_terms <- c(
    "alpha",
    "delta",
    if (max_phi > 0)   paste0("phi", seq_len(max_phi)) else character(0),
    if (max_theta > 0) paste0("theta", seq_len(max_theta)) else character(0),
    paste0("Phi", seq_len(max_Phi)),
    paste0("Theta", seq_len(max_Theta))
  )
  
  template <- tibble::tibble(term = forced_terms) |>
    dplyr::rowwise() |>
    dplyr::mutate(
      tmp       = list(label_section(term)),
      section   = tmp$section,
      Parameter = tmp$label,
      term_order = tmp$order
    ) |>
    dplyr::ungroup() |>
    dplyr::select(term, section, Parameter, term_order)
  
  # two rows per parameter: coef row then se row
  base_rows <- template |>
    dplyr::mutate(row_type = "est", row_order = 1L) |>
    dplyr::bind_rows(
      template |>
        dplyr::mutate(row_type = "se", row_order = 2L, Parameter = "")
    ) |>
    dplyr::arrange(section, term_order, term, row_order) |>
    dplyr::select(-row_order)
  
  wide <- base_rows
  
  for (j in seq_along(models)) {
    cj <- coef_all[[j]] |>
      dplyr::mutate(
        cell_est = vapply(estimate, fmt_est, character(1)),
        cell_se  = vapply(se, fmt_se, character(1))
      ) |>
      dplyr::select(term, cell_est, cell_se)
    
    wide <- wide |>
      dplyr::left_join(cj, by = "term") |>
      dplyr::mutate(cell = dplyr::if_else(row_type == "est", cell_est, cell_se)) |>
      dplyr::select(-cell_est, -cell_se) |>
      dplyr::rename(!!model_names[j] := cell) |>
      dplyr::mutate(
        !!model_names[j] := dplyr::if_else(
          is.na(.data[[model_names[j]]]) | .data[[model_names[j]]] == "",
          "-",
          .data[[model_names[j]]]
        )
      )
  }
  
  # --- diagnostics / summary rows ---
  arma_diag <- tibble::tibble(
    section   = "ARMA Parameters",
    Parameter = "Order of Integration $d$",
    term_order = 1e6
  )
  
  seasonal_diag <- tibble::tibble(
    section   = "Seasonal Parameters",
    Parameter = "Seasonal Order of Integration $D$",
    term_order = 1e6
  )
  
  for (j in seq_along(models)) {
    m <- models[[j]]
    arma_diag[[model_names[j]]]     <- formatC(get_d(m), digits = 0, format = "f")
    seasonal_diag[[model_names[j]]] <- formatC(get_D(m), digits = 0, format = "f")
  }
  
  # build one diagnostic row per requested information criterion
  diag_stats <- lapply(seq_along(ic), function(i) {
    crit <- ic[i]
    row <- tibble::tibble(
      section   = "Diagnostic Test Statistics",
      Parameter = crit,
      term_order = 1e6 + i
    )
    for (j in seq_along(models)) {
      row[[model_names[j]]] <- formatC(get_ic_value(models[[j]], crit), digits = digits, format = "f")
    }
    row
  }) |>
    dplyr::bind_rows()
  
  out <- wide |>
    dplyr::select(section, term_order, Parameter, dplyr::all_of(model_names)) |>
    dplyr::bind_rows(arma_diag, seasonal_diag, diag_stats)
  
  # final safety: ensure no NA/"" remains
  out <- out |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(model_names),
        ~ dplyr::if_else(is.na(.x) | .x == "", "-", .x)
      )
    )
  
  section_order <- c(
    "Deterministic Parameters",
    "ARMA Parameters",
    "Seasonal Parameters",
    "Other Parameters",
    "Diagnostic Test Statistics"
  )
  
  out$section <- factor(out$section, levels = section_order)
  
  out <- out |>
    dplyr::arrange(section, term_order) |>
    dplyr::select(-term_order)
  
  # --- \hline before/after ---
  add_section_header_rows <- function(df, section_name, add_hline = FALSE) {
    df_sec <- df |>
      dplyr::filter(.data$section == section_name) |>
      dplyr::select(-section)
    
    if (nrow(df_sec) == 0) return(NULL)
    
    header <- tibble::tibble(Parameter = paste0("\\textbf{", section_name, "}"))
    for (nm in model_names) header[[nm]] <- ""
    
    if (add_hline) {
      hline_row <- tibble::tibble(Parameter = "\\hline")
      for (nm in model_names) hline_row[[nm]] <- ""
      return(dplyr::bind_rows(hline_row, header, hline_row, df_sec))
    }
    
    dplyr::bind_rows(header, df_sec)
  }
  
  out_render <- dplyr::bind_rows(
    add_section_header_rows(out, "Deterministic Parameters", add_hline = TRUE),
    add_section_header_rows(out, "ARMA Parameters", add_hline = TRUE),
    add_section_header_rows(out, "Seasonal Parameters", add_hline = TRUE),
    add_section_header_rows(out, "Other Parameters"),
    add_section_header_rows(out, "Diagnostic Test Statistics", add_hline = TRUE)
  )
  
  # --- LaTeX output ---
  kbl <- out_render |>
    knitr::kable(
      format   = "latex",
      booktabs = TRUE,
      align    = c("l", rep("c", length(model_names))),
      col.names = c("\\textbf{Parameter}", paste0("\\textbf{", model_names, "}")),
      escape   = FALSE,
      caption  = "Model estimation results",
      label    = "tab:model_results"
    ) |>
    kableExtra::kable_styling(latex_options = "hold_position") |>
    kableExtra::row_spec(0, bold = TRUE)
  
  latex <- as.character(kbl)
  latex <- gsub(
    pattern = "(?m)^\\s*\\\\hline\\s*&.*\\\\\\\\\\s*$",
    replacement = "\\\\hline",
    x = latex,
    perl = TRUE
  )
  
  writeLines(latex, con = file)
  invisible(out)
}

#####################################
# Split data function
#####################################

split <- function(data, test_periods) {
  train_length <- length(data)- test_periods
  train <- window(data, end = time(data)[train_length])
  test <- window(data, start = time(data)[train_length + 1])
  return(list(train = train, test = test))
}

############################
# LOAD DATA
############################
load("data/work_data.RData")

############################
# Colombia Corn Prices
############################
data_split<-split(corn_ts, test_periods = 6)

y <- data_split$train
yttest <- data_split$test

par(mfrow = c(1, 2), mar = c(4.1, 4.1, 1.5, 1))
stats::acf(y, lag.max = 48, main = "")
title("ACF", line = 0.5, cex.main = 1)
stats::pacf(y, lag.max = 48, main = "")
title("PACF", line = 0.5, cex.main = 1)

## MODEL
m1 <- Arima(y, order = c(3,0,0))
summary(m1)
m2 <- Arima(y, order = c(2,0,0))
summary(m2)
m3 <- Arima(y, order = c(3,0,1))
summary(m3)
m4 <- Arima(y, order = c(3,0,0), seasonal = c(1,0,0))
summary(m4)

arima_to_latex_table(models = list(m1, m2, m3, m4),
  model_names = c("(1)", "(2)", "(3)", "(4)"),
  file = "output/table_arima_cornprices.tex",
  ic = c("AIC", "BIC"))

# ACF Residuals
par(mfrow = c(1, 1), mar = c(4.1, 4.1, 0.5, 1))
stats::acf(residuals(m1),  lag.max = 48, main="")

## 
Box.test(residuals(m1), lag = 6, type = 'Ljung-Box', fitdf = 3)
Box.test(residuals(m1), lag = 9, type = 'Ljung-Box', fitdf = 3)
Box.test(residuals(m1), lag = 12, type = 'Ljung-Box', fitdf = 3)

## FORECAST
forecast_m1 <- forecast(m1, h = 6)
forecast_m2 <- forecast(m2, h = 6)
forecast_m3 <- forecast(m3, h = 6)
forecast_m4 <- forecast(m4, h = 6)

mse_m1 <- mean((forecast_m1$mean - data_split$test)^2)
mse_m2 <- mean((forecast_m2$mean - data_split$test)^2)
mse_m3 <- mean((forecast_m3$mean - data_split$test)^2)
mse_m4 <- mean((forecast_m4$mean - data_split$test)^2)


cat("\nMSE ARMA(3,0,0) non-zero mean:",mse_m1,"\n",
    "\nMSE ARMA(2,0,0) non-zero mean:",mse_m2,"\n",
    "\nMSE ARMA(3,0,1) non-zero mean:",mse_m3,"\n",
    "\nMSE SARMA(3,0,0)(1,0,0) non-zero mean:",mse_m2,"\n")

# Plot best one
autoplot(forecast_m1) +
  scale_x_date(
    breaks = seq(as.Date("2004-01-01"), as.Date("2019-01-01"), by = "1 year"),
    date_labels = "%Y-%m",
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  labs(
    x = "",
    y = "Month to month inflation (%)"
  ) +
  theme_minimal(base_size = 14, base_family = "cmunsi") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    axis.text = element_text(color = "black"),
    axis.line = element_line(color = "black")
  )
