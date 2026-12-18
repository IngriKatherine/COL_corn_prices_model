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
               knitr, kableExtra, lubridate, scales,
               gtrendsR, terra, sf, ncdf4, comtradr, 
               httr, jsonlite)


############################
# Colombia Corn Prices
############################

corn = readxl::read_xls("data/IPC.xls", sheet="corn", col_names = TRUE)
corn_ts <- ts(corn$`Número Índice`, start = c(1999, 1), frequency = 12)
end(corn_ts) #Correct

#Filter to period:
cornpriceind <- window(corn_ts, start = c(2004, 1), end = c(2019, 12))


############################
# Google Search Trends Protest
############################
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

protesta_ts <- ts(protesta_m$hits, start = c(2004, 1), frequency = 12)
end(protesta_ts)

############################
# Weather
############################

get_avg_tmax_by_dept <- function(yearmonth) {
  
  # ── Paths ────────────────────────────────────────────────
  nc_path  <- paste0("data/tmax_mes_prom_1981_2023/tmax_", yearmonth, ".nc")
  shp_path <- "data/SHP_MGN2018_INTGRD_DEPTO/MGN_ANM_DPTOS.shp"
  
  # ── Validate input file exists ───────────────────────────
  if (!file.exists(nc_path)) {
    stop("NetCDF file not found: ", nc_path)
  }
  
  # ── 1. Read NetCDF ───────────────────────────────────────
  nc   <- nc_open(nc_path)
  lon  <- ncvar_get(nc, "Lon")
  lat  <- ncvar_get(nc, "Lat")
  tmpr <- ncvar_get(nc, "tmpr")
  nc_close(nc)
  
  tmpr[tmpr == -99] <- NA
  
  # ── 2. Build raster ──────────────────────────────────────
  r <- rast(
    t(tmpr),
    extent = ext(min(lon), max(lon), min(lat), max(lat)),
    crs    = "EPSG:4326"
  )
  
  # ── 3. Load & reproject departments ─────────────────────
  dept      <- st_read(shp_path, quiet = TRUE)
  dept      <- st_transform(dept, crs = "EPSG:4326")
  dept_vect <- vect(dept)
  
  # ── 4. Zonal statistics ──────────────────────────────────
  zonal_stats           <- extract(r, dept_vect, fun = mean, na.rm = TRUE)
  colnames(zonal_stats) <- c("ID", "avg_tmax")
  dept$avg_tmax         <- zonal_stats$avg_tmax
  
  # ── 5. Build results dataframe ───────────────────────────
  results <- dept |>
    st_drop_geometry() |>
    select(
      code = any_of(c("DPTO_CCDGO", "COD_DPTO", "CODIGO")),
      name = any_of(c("DPTO_CNMBR", "NOM_DPTO",  "NOMBRE"))
    ) |>
    mutate(
      avg_tmax  = dept$avg_tmax,
      yearmonth = yearmonth
    ) |>
    arrange(desc(avg_tmax))
  
  cat("Finished:", yearmonth, "\n")
  
  return(results)
}

# Generate all yearmonth strings from 200401 to 201912
dates      <- seq(as.Date("2004-01-01"), as.Date("2019-12-01"), by = "month")
yearmonths <- format(dates, "%Y%m")

# Run the loop
all_results <- lapply(yearmonths, get_avg_tmax_by_dept)
combined    <- bind_rows(all_results)

weather_m <- combined |>
  filter(code %in% c("05", "23", "41", "50", "70", "73", "76")) |>
  group_by(yearmonth) |>
  summarise(monthly_max = max(avg_tmax, na.rm = TRUE))

weather_ts <- ts(weather_m$monthly_max, start = c(2004, 1), frequency = 12)
end(weather_ts)


############################
# Colombia imports
############################
set_primary_comtrade_key("aae25044f3f34de086eb05ef6a768fd7")

years <- 2004:2019

fetch_year <- function(year) {
  message(paste("Fetching year:", year))
  
  tryCatch({
    df <- ct_get_data(
      reporter    = "COL",        # Colombia
      partner     = "World",      # All partners aggregated
      flow_direction = "import",
      commodity_code = "1005",    # HS: Maize (corn)
      start_date  = paste0(year, "-01"),
      end_date    = paste0(year, "-12"),
      frequency   = "M"           # Monthly
    )
    Sys.sleep(1.5)  # Respect free-tier rate limit (~1 req/sec)
    df
  }, error = function(e) {
    warning(paste("Error for year", year, ":", e$message))
    NULL
  })
}


############################
# Colombia imports from the U.S.
############################

api_key <- "693513c728d67cccc13e3a8d3672fa3d140375f6"

base_url <- "https://api.census.gov/data/timeseries/intltrade/exports/hs"

params <- list(
  get = "CTY_CODE,CTY_NAME,COMM_LVL,I_COMMODITY,I_COMMODITY_LDESC,ALL_VAL_MO,ALL_VAL_YR,MONTH",
  COMM_LVL = "HS6",
  I_COMMODITY = "100500",  # HS code 1005 (Corn) - 6-digit: 100500
  CTY_CODE = "2050",       # Colombia country code
  time = "from+2020-01+to+2024-12",  # Adjust date range as needed
  key = api_key
)

response <- GET(base_url, query = params)
response

### THE API ONLY ALLOWS TO DOWNLOAD MONTHLY FROM 2013!! Not useful.
## I do manual download instead

corn_usexportscol <- read.csv("data/us_census_exports_corn_COL.csv", 
                              skip = 2,sep = ",", stringsAsFactors = FALSE)
corn_usexportscol <- corn_usexportscol |>
  mutate(Time = trimws(as.character(Time))) |>
  filter(!grepl("^\\d{4}$", Time))

corn_usexportscol <- gsub(",", "", corn_usexportscol$Value...US.)
corn_usexportscol <- as.numeric(corn_usexportscol)
corn_usexportscol_ts <- ts(corn_usexportscol, start = c(2002, 1), frequency = 12)
end(corn_usexportscol_ts) #Correct

#Filter to period:
corn_impus <- window(corn_usexportscol_ts, start = c(2004, 1), end = c(2019, 12))

############################
# Save only time series
############################
save(corn_ts, protesta_ts, weather_ts, corn_impus, file = "data/work_data.RData")

#### End of R-script
rm(list = ls())
gc()
