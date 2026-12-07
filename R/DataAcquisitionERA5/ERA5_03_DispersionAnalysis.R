# ERA5 atmospheric dispersion analysis - IHSC -----------------------------
# Run from the IHSC project root after all annual downloads are complete.
# Regional ventilation proxies, not source-to-receptor dispersion factors.
# Method developed and tested in ERA5_01_MethodValidation.R.
# No API requests or credentials are required by this script.

# Packages (install only once) --------------------------------------------
# install.packages(c("ncdf4", "tidyverse", "lubridate"))
library(ncdf4)
library(tidyverse)
library(lubridate)

# Study period and grid point ---------------------------------------------
start_date <- as.Date("2001-12-03")
end_date <- as.Date("2024-11-18")
local_tz <- "America/Chicago"
selected_lat <- 41.75
selected_lon <- -87.50
era5_dir <- "Data/ERA5"
era5_years <- 2001:2024

# Input files -------------------------------------------------------------
# Annual ZIP files, if any, must first be extracted by the download script.
zust_files <- file.path(era5_dir, paste0("ERA5_IHSC_zust_", era5_years, ".nc"))
if (any(!file.exists(zust_files))) {
  stop("Missing annual friction velocity files: ",
       paste(era5_years[!file.exists(zust_files)], collapse = ", "))
}
timeseries_zip <- file.path(era5_dir, "ERA5_IHSC_2001_2024_timeseries.zip")
stopifnot(file.exists(timeseries_zip))
members <- unzip(timeseries_zip, list = TRUE)$Name
members <- members[grepl("\\.nc$", members)]
stopifnot(length(members) == 1L)
timeseries_nc <- file.path(era5_dir, members)
if (!file.exists(timeseries_nc)) {
  unzip(timeseries_zip, files = members, exdir = era5_dir)
}

# NetCDF extraction and quality control -----------------------------------
# Check the actual grid, units, timestamps and finite values in every file.
read_era5 <- function(path, variables, expected_units, expected_time) {
  nc <- nc_open(path)
  on.exit(nc_close(nc))
  stopifnot(
    all(variables %in% names(nc$var)),
    length(ncvar_get(nc, "latitude")) == 1L,
    length(ncvar_get(nc, "longitude")) == 1L,
    all(ncvar_get(nc, "latitude") == selected_lat),
    all(ncvar_get(nc, "longitude") == selected_lon),
    ncatt_get(nc, "valid_time", "units")$value == "seconds since 1970-01-01"
  )
  time <- as.numeric(ncvar_get(nc, "valid_time"))
  stopifnot(identical(time, as.numeric(expected_time)))
  result <- tibble(datetime_utc = as.POSIXct(time, origin = "1970-01-01", tz = "UTC"))
  for (v in variables) {
    stopifnot(ncatt_get(nc, v, "units")$value == expected_units[[v]])
    x <- as.numeric(ncvar_get(nc, v))
    stopifnot(length(x) == length(time), all(is.finite(x)))
    result[[v]] <- x
  }
  result
}

# Historical point time series -------------------------------------------
units_full <- c(u10 = "m s**-1", v10 = "m s**-1", t2m = "K", d2m = "K",
                blh = "m", sp = "Pa", sshf = "J m**-2", ssrd = "J m**-2",
                tcc = "(0 - 1)", tp = "m")
expected_time <- seq(as.POSIXct(paste(start_date, "00:00:00"), tz = "UTC"),
                     as.POSIXct(paste(end_date + 2, "00:00:00"), tz = "UTC") - 3600,
                     by = "hour")
era5_hourly_full <- read_era5(timeseries_nc, names(units_full), units_full, expected_time)
stopifnot(nrow(era5_hourly_full) == 201312L)

# Annual friction velocity ------------------------------------------------
era5_zust_full <- map2_dfr(zust_files, era5_years, function(path, yr) {
  message("Reading friction velocity: ", yr)
  time <- seq(as.POSIXct(sprintf("%d-01-01 00:00:00", yr), tz = "UTC"),
              as.POSIXct(sprintf("%d-01-01 00:00:00", yr + 1), tz = "UTC") - 3600,
              by = "hour")
  read_era5(path, "zust", c(zust = "m s**-1"), time)
})
stopifnot(!anyDuplicated(era5_zust_full$datetime_utc), all(era5_zust_full$zust >= 0))

# Merge by UTC timestamp, never by row position ---------------------------
era5_hourly_full <- era5_hourly_full %>%
  left_join(era5_zust_full, by = "datetime_utc") %>%
  arrange(datetime_utc)
stopifnot(nrow(era5_hourly_full) == 201312L,
          !anyDuplicated(era5_hourly_full$datetime_utc),
          all(is.finite(era5_hourly_full$zust)),
          all(era5_hourly_full$blh > 0), all(era5_hourly_full$t2m > 0),
          all(era5_hourly_full$sp > 0))

# Hourly meteorological variables ----------------------------------------
# ERA5 accumulated quantities represent the preceding hour. For consistency
# with the October test, fluxes are paired with instantaneous values at the
# valid timestamp. This is an approximation for stability calculations.
# No daily precipitation totals are calculated here.
era5_hourly_full <- era5_hourly_full %>%
  mutate(
    datetime_local = with_tz(datetime_utc, local_tz),
    date = as.Date(datetime_local, tz = local_tz),
    wind_speed = sqrt(u10^2 + v10^2),
    wind_direction = if_else(wind_speed > 0,
                             (atan2(-u10, -v10) * 180 / pi) %% 360, NA_real_),
    air_temp_C = t2m - 273.15,
    dewpoint_temp_C = d2m - 273.15,
    air_pressure_hPa = sp / 100,
    sensible_heat_flux = -sshf / 3600,
    solar_radiation = ssrd / 3600,
    precipitation_mm = tp * 1000
  ) %>%
  filter(date >= start_date, date <= end_date)

# Hourly atmospheric ventilation -----------------------------------------
# VC = U10 * BLH (m2/s); IVC = 1/VC (s/m2).
# U10 is a proxy for boundary-layer mean wind, not its actual value.
# Retain positive extreme values; undefined inverse values remain NA.
era5_hourly_full <- era5_hourly_full %>%
  mutate(
    ventilation_coefficient_m2s = wind_speed * blh,
    inverse_ventilation_sm2 = if_else(ventilation_coefficient_m2s > 0,
                                      1 / ventilation_coefficient_m2s, NA_real_)
  )

# Hourly atmospheric stability -------------------------------------------
# Preserve the dry-air approximation used in the method validation.
# Dewpoint is retained but not used to modify the validated calculation.
# Very weak turbulence and shallow boundary layers limit similarity theory.
Rd <- 287.05
cp <- 1004
kappa <- 0.4
g <- 9.81
z_ref <- 10
stability_threshold <- 0.1

era5_hourly_full <- era5_hourly_full %>%
  mutate(
    air_density_kgm3 = sp / (Rd * t2m),
    inverse_monin_obukhov_m1 = if_else(zust > 0,
      -(kappa * g * sensible_heat_flux) / (air_density_kgm3 * cp * t2m * zust^3),
      NA_real_),
    monin_obukhov_length_m = if_else(is.finite(inverse_monin_obukhov_m1) &
                                      inverse_monin_obukhov_m1 != 0,
                                    1 / inverse_monin_obukhov_m1, NA_real_),
    stability_zL = z_ref * inverse_monin_obukhov_m1,
    atmospheric_stability = factor(case_when(
      !is.finite(stability_zL) ~ NA_character_,
      stability_zL < -stability_threshold ~ "Unstable",
      stability_zL > stability_threshold ~ "Stable",
      TRUE ~ "Neutral"), levels = c("Unstable", "Neutral", "Stable"))
  )

# Daily aggregation -------------------------------------------------------
# Summarize hourly products and reciprocals, not products of daily means.
# Safe summaries return NA rather than NaN or Inf for all-missing groups.
safe_stat <- function(x, fun) {
  x <- x[is.finite(x)]
  if (length(x)) fun(x) else NA_real_
}
stability_fraction <- function(x, category) {
  if (all(is.na(x))) NA_real_ else mean(x == category, na.rm = TRUE)
}
era5_daily <- era5_hourly_full %>%
  group_by(date) %>%
  summarize(
    n_hours = n(),
    n_stability = sum(!is.na(atmospheric_stability)),
    n_inverse_ventilation = sum(is.finite(inverse_ventilation_sm2)),
    ventilation_mean_m2s = safe_stat(ventilation_coefficient_m2s, mean),
    ventilation_median_m2s = safe_stat(ventilation_coefficient_m2s, median),
    ventilation_min_m2s = safe_stat(ventilation_coefficient_m2s, min),
    ventilation_max_m2s = safe_stat(ventilation_coefficient_m2s, max),
    inverse_ventilation_mean_sm2 = safe_stat(inverse_ventilation_sm2, mean),
    inverse_ventilation_median_sm2 = safe_stat(inverse_ventilation_sm2, median),
    inverse_ventilation_max_sm2 = safe_stat(inverse_ventilation_sm2, max),
    unstable_fraction = stability_fraction(atmospheric_stability, "Unstable"),
    neutral_fraction = stability_fraction(atmospheric_stability, "Neutral"),
    stable_fraction = stability_fraction(atmospheric_stability, "Stable"),
    blh_mean_m = safe_stat(blh, mean),
    blh_min_m = safe_stat(blh, min),
    blh_max_m = safe_stat(blh, max),
    era5_wind_speed_ms = safe_stat(wind_speed, mean),
    era5_air_temp_K = safe_stat(t2m, mean),
    friction_velocity_mean_ms = safe_stat(zust, mean),
    sensible_heat_flux_mean_Wm2 = safe_stat(sensible_heat_flux, mean),
    .groups = "drop"
  ) %>%
  mutate(
    expected_hours = as.numeric(difftime(
      as.POSIXct(paste(date + 1, "00:00:00"), tz = local_tz),
      as.POSIXct(paste(date, "00:00:00"), tz = local_tz), units = "hours")),
    coverage_fraction = n_hours / expected_hours,
    complete_day = n_hours == expected_hours
  ) %>% arrange(date)

# Daily quality control ---------------------------------------------------
# A complete local day can have 23, 24 or 25 hours. Timestamp coverage does
# not imply complete stability or inverse ventilation coverage.
stopifnot(nrow(era5_daily) == 8387L,
          identical(era5_daily$date, seq(start_date, end_date, by = "day")),
          all(era5_daily$complete_day))
valid <- era5_daily$n_stability > 0
fraction_sum <- with(era5_daily, unstable_fraction + neutral_fraction + stable_fraction)
stopifnot(all(abs(fraction_sum[valid] - 1) < 1e-10))
print(table(era5_daily$expected_hours, era5_daily$n_hours))
print(colSums(is.na(era5_daily)))
print(summary(era5_daily))
print(era5_daily %>% filter(n_stability < n_hours | n_inverse_ventilation < n_hours))

# Exploratory daily analysis ----------------------------------------------
# Avoid using all three stability fractions together with an intercept.
# VC and IVC summaries may be redundant; assess before predictor selection.
print(ggplot(era5_daily, aes(date, ventilation_mean_m2s)) +
  geom_line() + labs(x = NULL, y = "Mean ventilation (m2/s)") + theme_bw())
print(ggplot(era5_daily, aes(inverse_ventilation_mean_sm2)) +
  geom_histogram(bins = 50) + scale_x_log10() +
  labs(x = "Mean inverse ventilation (s/m2)", y = "Frequency") + theme_bw())

# Export -----------------------------------------------------------------
# Keep the hourly data for future sensitivity and source-alignment analyses.
# RDS preserves timestamps, time zones and factor levels.
saveRDS(era5_hourly_full, file.path(era5_dir, "ERA5_IHSC_hourly_2001_2024.rds"))
write.csv(era5_daily, file.path(era5_dir, "ERA5_IHSC_daily_2001_2024.csv"), row.names = FALSE)

# Optional master dataset integration ------------------------------------
# Disabled by default; preserves DatasetV03.csv unchanged.
merge_master <- FALSE
if (merge_master) {
  final_data <- read.csv("Data/FinalDataset/DatasetV03.csv")
  raw_date <- final_data$date
  final_data$date <- as.Date(raw_date, format = "%Y-%m-%d")
  missing <- is.na(final_data$date)
  final_data$date[missing] <- as.Date(raw_date[missing], format = "%m/%d/%Y")
  stopifnot(!anyNA(final_data$date), !anyDuplicated(final_data$date),
            nrow(final_data) == 8387L, setequal(final_data$date, era5_daily$date),
            length(intersect(setdiff(names(final_data), "date"), names(era5_daily))) == 0L)
  final_data <- left_join(final_data, era5_daily, by = "date")
  stopifnot(nrow(final_data) == 8387L, all(final_data$complete_day))
  write.csv(final_data, "Data/FinalDataset/DatasetV04.csv", row.names = FALSE)
}
