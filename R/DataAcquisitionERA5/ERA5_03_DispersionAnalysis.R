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

# Correlation between daily atmospheric dispersion indicators -------------
# Spearman rank correlations are used because several atmospheric
# dispersion indicators have strongly skewed distributions.
# This analysis evaluates potential redundancy among meteorological,
# ventilation, turbulence, and atmospheric stability variables before
# selecting predictors for the atmospheric PCB concentration models.

era5_daily_cor <- era5_daily %>%
  select(
    era5_air_temp_K,
    era5_wind_speed_ms,
    blh_mean_m,
    blh_min_m,
    blh_max_m,
    friction_velocity_mean_ms,
    sensible_heat_flux_mean_Wm2,
    ventilation_mean_m2s,
    ventilation_median_m2s,
    ventilation_min_m2s,
    ventilation_max_m2s,
    inverse_ventilation_mean_sm2,
    inverse_ventilation_median_sm2,
    inverse_ventilation_max_sm2,
    unstable_fraction,
    neutral_fraction,
    stable_fraction
  ) %>%
  cor(
    method = "spearman",
    use = "pairwise.complete.obs"
  ) %>%
  round(3)

# Inspect correlation matrix
print(era5_daily_cor)

# Visualize daily atmospheric dispersion correlations ---------------------
era5_daily_cor %>%
  as.data.frame() %>%
  rownames_to_column("variable_1") %>%
  pivot_longer(
    cols = -variable_1,
    names_to = "variable_2",
    values_to = "correlation"
  ) %>%
  ggplot(aes(
    x = variable_1,
    y = variable_2,
    fill = correlation
  )) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = sprintf("%.2f", correlation)),
    size = 2.5
  ) +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "red",
    midpoint = 0,
    limits = c(-1, 1),
    name = "Spearman\ncorrelation"
  ) +
  coord_equal() +
  labs(x = NULL, y = NULL) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )

# 6. Evaluation of extreme atmospheric dispersion conditions --------------
# 6.1. Comparison of mean and median inverse ventilation ------------------
# The mean inverse ventilation coefficient is sensitive to individual
# hours characterized by extremely poor atmospheric ventilation.
# The median inverse ventilation coefficient represents more typical
# daily atmospheric accumulation conditions.
# Comparing these indicators allows us to evaluate the influence of
# extreme hourly conditions on daily accumulation estimates.

ggplot(
  era5_daily,
  aes(
    x = inverse_ventilation_median_sm2,
    y = inverse_ventilation_mean_sm2
  )
) +
  geom_point(alpha = 0.3, size = 1) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "red"
  ) +
  scale_x_log10() +
  scale_y_log10() +
  coord_equal() +
  labs(
    x = expression("Median inverse ventilation (" * s/m^2 * ")"),
    y = expression("Mean inverse ventilation (" * s/m^2 * ")")
  ) +
  theme_bw()

# 6.2. Influence of extreme hourly ventilation conditions ----------------
# The mean-to-median ratio evaluates the relative difference between
# average and typical daily atmospheric accumulation conditions.
# The maximum hourly contribution quantifies the fraction of the
# daily sum of inverse ventilation attributable to the single hour
# with the poorest atmospheric ventilation.
# These variables are diagnostic indicators rather than additional
# atmospheric dispersion predictors.

era5_extreme_daily <- era5_daily %>%
  mutate(
    
    # Ratio between daily mean and median inverse ventilation
    ivc_mean_median_ratio =
      inverse_ventilation_mean_sm2 /
      inverse_ventilation_median_sm2,
    
    # Contribution of the maximum hourly inverse ventilation
    ivc_max_hour_fraction =
      inverse_ventilation_max_sm2 /
      (inverse_ventilation_mean_sm2 * n_inverse_ventilation),
    
    # Express contribution as a percentage
    ivc_max_hour_percent = ivc_max_hour_fraction * 100
  )

era5_extreme_daily %>%
  select(
    ivc_mean_median_ratio,
    ivc_max_hour_fraction,
    ivc_max_hour_percent
  ) %>%
  summary()

# 6.3. Frequency of extreme hourly contributions -------------------------
# Quantify the number and percentage of days for which a single hour
# contributes a substantial fraction of the daily inverse ventilation.
# Thresholds are exploratory and are not used to exclude observations.

ivc_extreme_frequency <- map_dfr(
  c(10, 20, 25, 50, 75, 90),
  function(threshold) {
    
    tibble(
      threshold_percent = threshold,
      
      n_days = sum(
        era5_extreme_daily$ivc_max_hour_percent >= threshold,
        na.rm = TRUE
      ),
      
      percentage_days = 100 * mean(
        era5_extreme_daily$ivc_max_hour_percent >= threshold,
        na.rm = TRUE
      )
    )
  }
)

print(ivc_extreme_frequency)

# 6.4. Identify extreme atmospheric accumulation days ---------------------
# Identify days when a single hour accounts for at least 90%
# of the daily sum of inverse ventilation.
# This threshold is used for diagnostic purposes only.
# No observations are excluded from the analysis.

era5_extreme_days <- era5_extreme_daily %>%
  filter(ivc_max_hour_percent >= 90) %>%
  arrange(desc(ivc_max_hour_percent)) %>%
  select(
    date,
    n_hours,
    ivc_mean_median_ratio,
    ivc_max_hour_percent,
    inverse_ventilation_mean_sm2,
    inverse_ventilation_median_sm2,
    inverse_ventilation_max_sm2,
    ventilation_min_m2s,
    blh_min_m,
    era5_wind_speed_ms,
    stable_fraction,
    unstable_fraction
  )

print(era5_extreme_days, n = Inf, width = Inf)

# 6.5. Meteorological conditions during extreme accumulation hours -------
# Extract the hour with the maximum inverse ventilation coefficient
# for each of the previously identified extreme accumulation days.
# Evaluate whether extreme accumulation potential is associated with
# low wind speed, shallow boundary layer height, weak mechanical
# turbulence, atmospheric stability, or a combination of these factors.

era5_extreme_hours <- era5_hourly_full %>%
  filter(date %in% era5_extreme_days$date) %>%
  group_by(date) %>%
  slice_max(
    order_by = inverse_ventilation_sm2,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  select(
    date,
    datetime_local,
    wind_speed,
    wind_direction,
    blh,
    zust,
    air_temp_C,
    sensible_heat_flux,
    solar_radiation,
    stability_zL,
    atmospheric_stability,
    ventilation_coefficient_m2s,
    inverse_ventilation_sm2
  ) %>%
  arrange(desc(inverse_ventilation_sm2))

print(era5_extreme_hours, n = Inf, width = Inf)

# 6.6. Sensitivity of daily mean inverse ventilation ----------------------
# Evaluate the influence of the single most extreme hourly inverse
# ventilation value on the daily mean.
# The maximum hourly value is excluded for diagnostic purposes only.
# The original hourly and daily datasets remain unchanged.

era5_ivc_sensitivity <- era5_extreme_daily %>%
  mutate(
    
    # Daily mean excluding the maximum hourly value
    ivc_mean_without_max_sm2 = if_else(
      n_inverse_ventilation > 1,
      (
        inverse_ventilation_mean_sm2 * n_inverse_ventilation -
          inverse_ventilation_max_sm2
      ) / (n_inverse_ventilation - 1),
      NA_real_
    ),
    
    # Percentage reduction in daily mean inverse ventilation
    ivc_mean_reduction_percent = 100 * (
      inverse_ventilation_mean_sm2 -
        ivc_mean_without_max_sm2
    ) / inverse_ventilation_mean_sm2,
    
    # Ratio between adjusted mean and original median
    ivc_adjusted_mean_median_ratio =
      ivc_mean_without_max_sm2 /
      inverse_ventilation_median_sm2
  )

# Inspect sensitivity analysis results
era5_ivc_sensitivity %>%
  select(
    inverse_ventilation_mean_sm2,
    inverse_ventilation_median_sm2,
    ivc_mean_without_max_sm2,
    ivc_mean_reduction_percent,
    ivc_adjusted_mean_median_ratio
  ) %>%
  summary()

# 6.7. Distribution of alternative inverse ventilation indicators --------
# Compare the original daily mean, daily mean excluding the maximum
# hourly value, and daily median inverse ventilation coefficients.
# A logarithmic x-axis is used because inverse ventilation coefficients
# exhibit strongly right-skewed distributions.
# The adjusted mean is included for sensitivity analysis only.

era5_ivc_sensitivity %>%
  select(
    inverse_ventilation_mean_sm2,
    ivc_mean_without_max_sm2,
    inverse_ventilation_median_sm2
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "indicator",
    values_to = "inverse_ventilation"
  ) %>%
  mutate(
    indicator = factor(
      indicator,
      levels = c(
        "inverse_ventilation_mean_sm2",
        "ivc_mean_without_max_sm2",
        "inverse_ventilation_median_sm2"
      ),
      labels = c(
        "Daily mean",
        "Daily mean excluding maximum",
        "Daily median"
      )
    )
  ) %>%
  ggplot(aes(
    x = inverse_ventilation,
    color = indicator
  )) +
  geom_density(linewidth = 1) +
  scale_x_log10() +
  labs(
    x = expression("Inverse ventilation coefficient (" * s/m^2 * ")"),
    y = "Density",
    color = NULL
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom"
  )

# 7. Comparison of ERA5 and local IHSC meteorological data -----------------
# 7.1. Import IHSC master dataset ----------------------------------------
dataset <- read.csv("Data/FinalDataset/DatasetV05.csv")

# Convert character dates to Date format
dataset$date <- as.Date(
  dataset$date,
  format = "%Y-%m-%d"
)

# Inspect available variables
names(dataset)

# Inspect dataset dimensions
dim(dataset)

# Verify temporal coverage
range(dataset$date)

# Check missing dates
sum(is.na(dataset$date))

# 7.2. Identify comparable meteorological variables -----------------------
# 7.2.1. Inspect local meteorological measurements ------------------------
dataset %>%
  select(
    air_temp,
    wind_speed,
    wind_direction,
    air_pressure
  ) %>%
  summary()

# Check missing local meteorological observations
dataset %>%
  select(
    air_temp,
    wind_speed,
    wind_direction,
    air_pressure
  ) %>%
  is.na() %>%
  colSums()

# Check duplicated dates
sum(duplicated(dataset$date))

# Verify agreement between IHSC and ERA5 dates
identical(dataset$date, era5_daily$date)

# 7.2.2. Prepare paired local and ERA5 meteorological data ----------------
# Compare daily meteorological observations using matching calendar dates.
# The original IHSC and ERA5 datasets remain unchanged.
# Air temperature is expressed in Kelvin.
# Wind speed is assumed to be expressed in m/s, pending confirmation
# of the original local meteorological data units.

era5_meteo_comparison <- dataset %>%
  select(
    date,
    air_temp,
    wind_speed
  ) %>%
  rename(
    local_air_temp_K = air_temp,
    local_wind_speed_ms = wind_speed
  ) %>%
  inner_join(
    era5_daily %>%
      select(
        date,
        era5_air_temp_K,
        era5_wind_speed_ms
      ),
    by = "date"
  ) %>%
  mutate(
    
    # Temperature difference (K)
    temperature_difference_K =
      era5_air_temp_K - local_air_temp_K,
    
    # Wind speed difference (m/s)
    wind_speed_difference_ms =
      era5_wind_speed_ms - local_wind_speed_ms
  )

# Verify paired meteorological data ---------------------------------------

str(era5_meteo_comparison)

summary(era5_meteo_comparison)

colSums(is.na(era5_meteo_comparison))

# 7.3. Statistical agreement between ERA5 and local meteorology ------------
# 7.3.1. Calculate meteorological performance statistics ------------------
# Pearson correlation: linear association.
# Spearman correlation: rank-based association.
# Mean bias: systematic difference between ERA5 and local measurements.
# MAE: mean absolute error.
# RMSE: root mean square error, sensitive to large differences.
# R2: squared Pearson correlation, representing linear association.
# Positive bias indicates higher ERA5 values relative to local data.

calculate_meteo_stats <- function(local, era5, variable, units) {
  
  valid <- is.finite(local) & is.finite(era5)
  
  local <- local[valid]
  era5  <- era5[valid]
  
  difference <- era5 - local
  
  tibble(
    variable = variable,
    units = units,
    n_days = length(local),
    mean_local = mean(local),
    mean_era5 = mean(era5),
    mean_bias = mean(difference),
    median_bias = median(difference),
    MAE = mean(abs(difference)),
    RMSE = sqrt(mean(difference^2)),
    pearson_r = cor(local, era5, method = "pearson"),
    spearman_rho = cor(local, era5, method = "spearman"),
    R2 = cor(local, era5, method = "pearson")^2
  )
}

# Calculate performance statistics for temperature and wind speed ---------
era5_meteo_stats <- bind_rows(
  
  calculate_meteo_stats(
    local = era5_meteo_comparison$local_air_temp_K,
    era5 = era5_meteo_comparison$era5_air_temp_K,
    variable = "Air temperature",
    units = "K"
  ),
  
  calculate_meteo_stats(
    local = era5_meteo_comparison$local_wind_speed_ms,
    era5 = era5_meteo_comparison$era5_wind_speed_ms,
    variable = "Wind speed",
    units = "m/s"
  )
)

# Inspect performance statistics
print(era5_meteo_stats, width = Inf)

# 7.3.2. Visual comparison of ERA5 and local meteorological data ----------
# Air temperature comparison ---------------------------------------------
# The red dashed line represents perfect agreement (1:1).
# The blue line represents the fitted linear regression.

ggplot(
  era5_meteo_comparison,
  aes(
    x = local_air_temp_K,
    y = era5_air_temp_K
  )
) +
  geom_point(alpha = 0.2, size = 1) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "red"
  ) +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "blue"
  ) +
  coord_equal() +
  labs(
    x = "Local air temperature (K)",
    y = "ERA5 air temperature (K)"
  ) +
  theme_bw()

# Wind speed comparison --------------------------------------------------

ggplot(
  era5_meteo_comparison,
  aes(
    x = local_wind_speed_ms,
    y = era5_wind_speed_ms
  )
) +
  geom_point(alpha = 0.2, size = 1) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "red"
  ) +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "blue"
  ) +
  coord_equal() +
  labs(
    x = "Local wind speed (m/s)",
    y = "ERA5 wind speed (m/s)"
  ) +
  theme_bw()

# 8. Selection of atmospheric dispersion indicators -----------------------
# Median inverse ventilation represents typical daily atmospheric
# accumulation potential and is robust to extreme hourly conditions.
# Stable fraction represents the proportion of each day characterized
# by stable atmospheric surface-layer conditions.
# Both indicators are retained based on their physical interpretation,
# robustness, and relatively weak correlation with each other.

era5_selected <- era5_daily %>%
  select(
    date,
    inverse_ventilation_median_sm2,
    stable_fraction
  )

# Inspect selected atmospheric dispersion indicators
str(era5_selected)

summary(era5_selected)

colSums(is.na(era5_selected))

# 9. Integration of ERA5 atmospheric dispersion indicators ----------------
# Integrate the two selected atmospheric dispersion indicators into
# the IHSC master dataset:
# inverse_ventilation_median_sm2:
#   Typical daily atmospheric accumulation potential (s/m2).
# stable_fraction:
#   Fraction of daily hours characterized by stable atmospheric conditions.
# Preserve all original observations and variables in the master dataset.
# 9.1. Verify temporal compatibility --------------------------------------

stopifnot(
  !anyDuplicated(dataset$date),
  !anyDuplicated(era5_selected$date),
  identical(dataset$date, era5_selected$date),
  !anyNA(era5_selected),
  !any(names(era5_selected)[-1] %in% names(dataset))
)

# Merge selected ERA5 atmospheric dispersion indicators -------------------
dataset_v05 <- dataset %>%
  left_join(
    era5_selected,
    by = "date"
  )

# 9.2. Verify merged dataset ----------------------------------------------
# Inspect dataset dimensions
dim(dataset_v05)

# Inspect variable names
names(dataset_v05)

# Verify temporal coverage
range(dataset_v05$date)

# Check for duplicated dates
sum(duplicated(dataset_v05$date))

# Inspect newly incorporated variables
dataset_v05 %>%
  select(
    inverse_ventilation_median_sm2,
    stable_fraction
  ) %>%
  summary()

# Check missing values in the new variables
dataset_v05 %>%
  select(
    inverse_ventilation_median_sm2,
    stable_fraction
  ) %>%
  is.na() %>%
  colSums()

# Verify that all original variables and observations are preserved
stopifnot(
  nrow(dataset_v05) == nrow(dataset),
  ncol(dataset_v05) == ncol(dataset) + 2,
  identical(dataset_v05$date, dataset$date),
  identical(dataset_v05[, names(dataset)], dataset),
  !anyNA(dataset_v05$inverse_ventilation_median_sm2),
  !anyNA(dataset_v05$stable_fraction),
  all(dataset_v05$inverse_ventilation_median_sm2 > 0),
  all(between(dataset_v05$stable_fraction, 0, 1))
)

# 9.3. Export updated IHSC master dataset ---------------------------------
write.csv(dataset_v05, "Data/FinalDataset/DatasetV06.csv",
          row.names = FALSE)
