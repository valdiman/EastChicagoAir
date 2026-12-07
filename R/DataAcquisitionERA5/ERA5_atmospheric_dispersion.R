
# Install packages (only once) ---------------------------------------------

install.packages(c(
  "ecmwfr",
  "ncdf4",
  "terra",
  "tidyverse",
  "lubridate"))

# Load libraries ----------------------------------------------------------
{
  library(ecmwfr)
  library(ncdf4)
  library(terra)
  library(tidyverse)
  library(lubridate)
}

# Copernicus CDS API registration (only required once) ---------------------
# The API key is stored in the system keychain.
# Uncomment only if registering or updating the API key.

#ecmwfr::wf_set_key(
#   key = rstudioapi::askForPassword("Enter your CDS API key"))

# Sampling locations ------------------------------------------------------
south <- c(-87.487138, 41.647095)  # Longitude, latitude
hs    <- c(-87.487700, 41.641241)  # Longitude, latitude

# ERA5 geographical area ---------------------------------------------------
# Coordinate order: North, West, South, East
era5_area <- c(
  41.75,  # North
  -87.75,  # West
  41.50,  # South
  -87.25   # East
)

# ERA5 meteorological variables -------------------------------------------
era5_variables <- c(
  "boundary_layer_height",
  "10m_u_component_of_wind",
  "10m_v_component_of_wind",
  "2m_temperature",
  "friction_velocity",
  "surface_sensible_heat_flux",
  "surface_solar_radiation_downwards",
  "surface_pressure",
  "total_cloud_cover",
  "total_precipitation")

# ERA5 test request: October 2012 -----------------------------------------
request <- list(
  dataset_short_name = "reanalysis-era5-single-levels",
  product_type = "reanalysis",
  variable = era5_variables,
  year = "2012",
  month = "10",
  day = sprintf("%02d", 1:31),
  time = sprintf("%02d:00", 0:23),
  area = era5_area,
  data_format = "netcdf",
  download_format = "unarchived",
  target = "ERA5_IHSC_2012_10.nc")

# Download ERA5 data ------------------------------------------------------
wf_request(
  request = request,
  transfer = TRUE,
  path = "Data/ERA5",
  time_out = 7200,
  verbose = TRUE)

# Inspect ZIP file contents -----------------------------------------------
unzip(
  "Data/ERA5/ERA5_IHSC_2012_10.zip",
  list = TRUE)

# Extract ERA5 NetCDF files -----------------------------------------------
unzip(
  "Data/ERA5/ERA5_IHSC_2012_10.zip",
  exdir = "Data/ERA5/2012_10")

# Open NetCDF files -------------------------------------------------------
nc_instant <- nc_open(
  "Data/ERA5/2012_10/data_stream-oper_stepType-instant.nc")

nc_accum <- nc_open(
  "Data/ERA5/2012_10/data_stream-oper_stepType-accum.nc")

# Inspect meteorological variables
names(nc_instant$var)
names(nc_accum$var)

# Inspect dimensions
names(nc_instant$dim)
names(nc_accum$dim)

# Extract spatial and temporal dimensions ---------------------------------
era5_lat <- ncvar_get(nc_instant, "latitude")
era5_lon <- ncvar_get(nc_instant, "longitude")
era5_time <- ncvar_get(nc_instant, "valid_time")

# Inspect latitude
era5_lat

# Inspect longitude
era5_lon

# Number of geographical grid points
length(era5_lat) * length(era5_lon)

# Number of hourly observations
length(era5_time)

# Inspect time units
ncatt_get(nc_instant, "valid_time", "units")

# Create a table of ERA5 grid coordinates ----------------------------------
era5_grid <- expand.grid(
  longitude = era5_lon,
  latitude = era5_lat)

# Calculate distance from each grid point to South (meters) ----------------
era5_grid <- era5_grid %>%
  mutate(
    distance_to_South_m = geosphere::distHaversine(
      cbind(longitude, latitude),
      south
    )
  ) %>%
  arrange(distance_to_South_m)

# Inspect grid points
era5_grid

# Select the closest ERA5 grid point to IHSC ------------------------------
selected_lon <- era5_grid$longitude[1]
selected_lat <- era5_grid$latitude[1]

# Identify spatial indices in the NetCDF file
lon_idx <- which.min(abs(era5_lon - selected_lon))
lat_idx <- which.min(abs(era5_lat - selected_lat))

# Check selected coordinates and indices
selected_lon
selected_lat

lon_idx
lat_idx

# Dimension order for instantaneous variables
sapply(nc_instant$var$blh$dim, function(x) x$name)

# Dimension order for accumulated variables
sapply(nc_accum$var$sshf$dim, function(x) x$name)

# Helper function to extract hourly data at the selected grid point --------
# Convert NetCDF arrays to standard numeric vectors during extraction.
extract_era5 <- function(nc, variable) {
  as.numeric(
    ncvar_get(
      nc,
      variable,
      start = c(lon_idx, lat_idx, 1),
      count = c(1, 1, -1)
    )
  )
}

# Verify that both NetCDF files have matching dimensions ------------------
stopifnot(
  identical(era5_time, ncvar_get(nc_accum, "valid_time")),
  identical(era5_lat, ncvar_get(nc_accum, "latitude")),
  identical(era5_lon, ncvar_get(nc_accum, "longitude")))

# Extract hourly ERA5 meteorological data ---------------------------------
era5_hourly <- tibble(
  
  # Timestamp in UTC
  datetime_utc = as.POSIXct(
    era5_time,
    origin = "1970-01-01",
    tz = "UTC"
  ),
  
  # Instantaneous variables
  blh  = extract_era5(nc_instant, "blh"),
  u10  = extract_era5(nc_instant, "u10"),
  v10  = extract_era5(nc_instant, "v10"),
  t2m  = extract_era5(nc_instant, "t2m"),
  zust = extract_era5(nc_instant, "zust"),
  sp   = extract_era5(nc_instant, "sp"),
  tcc  = extract_era5(nc_instant, "tcc"),
  
  # Accumulated variables
  sshf = extract_era5(nc_accum, "sshf"),
  ssrd = extract_era5(nc_accum, "ssrd"),
  tp   = extract_era5(nc_accum, "tp")
)

# Close NetCDF files
nc_close(nc_instant)
nc_close(nc_accum)

str(era5_hourly)

summary(era5_hourly)

colSums(is.na(era5_hourly))

# Prepare hourly ERA5 meteorological variables ----------------------------
era5_hourly <- era5_hourly %>%
  mutate(
    
    # Convert UTC to local time at IHSC
    datetime_local = with_tz(datetime_utc, "America/Chicago"),
    date = as.Date(datetime_local, tz = "America/Chicago"),
    
    # Wind speed (m/s)
    wind_speed = sqrt(u10^2 + v10^2),
    
    # Meteorological wind direction (degrees clockwise from north)
    # Represents the direction the wind is coming FROM
    wind_direction = (atan2(-u10, -v10) * 180 / pi) %% 360,
    
    # Air temperature (degrees Celsius)
    air_temp_C = t2m - 273.15,
    
    # Surface pressure (hPa)
    air_pressure_hPa = sp / 100,
    
    # Surface sensible heat flux (W/m2)
    # Reverse ERA5 sign convention so positive values represent
    # upward heat transfer from the surface to the atmosphere
    sensible_heat_flux = -sshf / 3600,
    
    # Surface solar radiation (W/m2)
    solar_radiation = ssrd / 3600,
    
    # Hourly precipitation (mm)
    precipitation_mm = tp * 1000
  )

era5_hourly %>%
  select(
    datetime_local,
    blh,
    wind_speed,
    wind_direction,
    air_temp_C,
    zust,
    sensible_heat_flux,
    solar_radiation,
    precipitation_mm
  ) %>%
  summary()

era5_hourly %>%
  count(date, name = "n_hours")

# Hourly atmospheric dispersion indicators --------------------------------
# Ventilation coefficient (m2/s):
#   Product of wind speed and atmospheric boundary layer height.
#   Higher values indicate greater atmospheric dilution potential.
#
# Inverse ventilation coefficient (s/m2):
#   Reciprocal of the ventilation coefficient.
#   Higher values indicate greater potential for pollutant accumulation.
#
# Both variables are calculated hourly before daily aggregation to
# account for temporal variability in atmospheric mixing conditions.

# Convert NetCDF arrays to standard numeric vectors -----------------------
era5_hourly <- era5_hourly %>%
  mutate(
    ventilation_coefficient_m2s = wind_speed * blh,
    
    inverse_ventilation_sm2 = if_else(
      ventilation_coefficient_m2s > 0,
      1 / ventilation_coefficient_m2s,
      NA_real_
    )
  )

era5_hourly %>%
  select(
    wind_speed,
    blh,
    ventilation_coefficient_m2s,
    inverse_ventilation_sm2
  ) %>%
  summary()

# Inspect hours with the lowest atmospheric ventilation -------------------

era5_hourly %>%
  arrange(ventilation_coefficient_m2s) %>%
  select(
    datetime_local,
    wind_speed,
    blh,
    zust,
    sensible_heat_flux,
    ventilation_coefficient_m2s,
    inverse_ventilation_sm2
  ) %>%
  slice_head(n = 10) %>%
  print(width = Inf)

# Distribution of ventilation coefficient ---------------------------------

ggplot(era5_hourly, aes(x = ventilation_coefficient_m2s)) +
  geom_histogram(bins = 40) +
  labs(
    x = expression("Ventilation coefficient (" * m^2/s * ")"),
    y = "Frequency"
  ) +
  theme_bw()

# Distribution of inverse ventilation coefficient -------------------------

ggplot(era5_hourly, aes(x = inverse_ventilation_sm2)) +
  geom_histogram(bins = 40) +
  scale_x_log10() +
  labs(
    x = expression("Inverse ventilation coefficient (" * s/m^2 * ")"),
    y = "Frequency"
  ) +
  theme_bw()

# Ventilation coefficient vs. mechanical turbulence -----------------------

ggplot(era5_hourly, aes(
  x = zust,
  y = ventilation_coefficient_m2s
)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "loess", se = FALSE) +
  labs(
    x = "Friction velocity (m/s)",
    y = expression("Ventilation coefficient (" * m^2/s * ")")
  ) +
  theme_bw()

# Ventilation coefficient vs. surface sensible heat flux ------------------

ggplot(era5_hourly, aes(
  x = sensible_heat_flux,
  y = ventilation_coefficient_m2s
)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "loess", se = FALSE) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    x = expression("Sensible heat flux (W/" * m^2 * ")"),
    y = expression("Ventilation coefficient (" * m^2/s * ")")
  ) +
  theme_bw()

# Correlation between atmospheric dispersion parameters -------------------

era5_hourly %>%
  select(
    wind_speed,
    blh,
    zust,
    sensible_heat_flux,
    ventilation_coefficient_m2s,
    inverse_ventilation_sm2
  ) %>%
  cor(method = "spearman", use = "pairwise.complete.obs") %>%
  round(3)

# Calculate hourly air density (kg/m3) ------------------------------------
#
# Air density is estimated using the ideal gas law for dry air.
# sp  = surface pressure (Pa)
# t2m = air temperature (K)
# Rd  = specific gas constant for dry air (J/kg/K)

Rd <- 287.05

era5_hourly <- era5_hourly %>%
  mutate(
    air_density_kgm3 = sp / (Rd * t2m)
  )

# Inspect results
summary(era5_hourly$air_density_kgm3)

# Atmospheric stability: Monin-Obukhov length -----------------------------
#
# The Monin-Obukhov length describes the relative importance of mechanical
# turbulence (wind shear) and thermal turbulence (surface heating/cooling).
#
# L < 0: unstable atmospheric conditions
# L > 0: stable atmospheric conditions
# Large absolute L: approximately neutral atmospheric conditions
#
# The inverse Monin-Obukhov length (1/L) is calculated first to avoid
# division by zero when sensible heat flux approaches zero.
#
# This approximation uses dry-air density and sensible heat flux,
# neglecting humidity-related contributions to atmospheric buoyancy.

# Physical constants
cp <- 1004     # Specific heat capacity of air (J/kg/K)
kappa <- 0.4   # Von Karman constant
g <- 9.81      # Gravitational acceleration (m/s2)

era5_hourly <- era5_hourly %>%
  mutate(
    
    # Inverse Monin-Obukhov length (1/m)
    inverse_monin_obukhov_m1 = if_else(
      zust > 0,
      -(kappa * g * sensible_heat_flux) /
        (air_density_kgm3 * cp * t2m * zust^3),
      NA_real_
    ),
    
    # Monin-Obukhov length (m)
    monin_obukhov_length_m = if_else(
      inverse_monin_obukhov_m1 != 0,
      1 / inverse_monin_obukhov_m1,
      NA_real_
    )
  )

era5_hourly %>%
  select(
    zust,
    sensible_heat_flux,
    air_density_kgm3,
    monin_obukhov_length_m,
    inverse_monin_obukhov_m1
  ) %>%
  summary()

# Dimensionless atmospheric stability parameter --------------------------
#
# z/L combines the reference height and Monin-Obukhov length to
# characterize atmospheric surface-layer stability.
#
# z/L < 0 : unstable conditions
# z/L ~ 0 : approximately neutral conditions
# z/L > 0 : stable conditions
#
# A reference height of 10 m is selected for consistency with
# the ERA5 10-m wind speed.

z_ref <- 10

era5_hourly <- era5_hourly %>%
  mutate(
    stability_zL = z_ref * inverse_monin_obukhov_m1
  )

# Inspect results
summary(era5_hourly$stability_zL)

era5_hourly %>%
  arrange(desc(stability_zL)) %>%
  select(
    datetime_local,
    wind_speed,
    blh,
    zust,
    sensible_heat_flux,
    monin_obukhov_length_m,
    stability_zL,
    ventilation_coefficient_m2s
  ) %>%
  slice_head(n = 10) %>%
  print(width = Inf)

# Atmospheric stability classification ------------------------------------
#
# Atmospheric stability is classified using the dimensionless
# Monin-Obukhov stability parameter (z/L).
#
# Unstable: z/L < -0.1
# Neutral: -0.1 <= z/L <= 0.1
# Stable: z/L > 0.1
#
# The classification allows us to estimate the fraction of each day
# characterized by stable, neutral, and unstable atmospheric conditions.
#
# The +/- 0.1 thresholds are analytical classification criteria.

stability_threshold <- 0.1

era5_hourly <- era5_hourly %>%
  mutate(
    atmospheric_stability = case_when(
      !is.finite(stability_zL) ~ NA_character_,
      
      stability_zL < -stability_threshold ~ "Unstable",
      
      stability_zL > stability_threshold ~ "Stable",
      
      TRUE ~ "Neutral"
    ),
    
    atmospheric_stability = factor(
      atmospheric_stability,
      levels = c("Unstable", "Neutral", "Stable")
    )
  )

# Number of hours in each atmospheric stability category
table(
  era5_hourly$atmospheric_stability,
  useNA = "ifany"
)

# Percentage of hours in each category
round(
  prop.table(
    table(era5_hourly$atmospheric_stability)
  ) * 100,
  2
)

# Daily atmospheric stability fractions ----------------------------------
#
# Calculate the fraction of hourly observations classified as unstable,
# neutral, or stable for each local calendar day.
#
# Fractions range from 0 to 1 and sum to 1 when valid stability
# observations are available.
#
# n_hours indicates the total number of hourly observations.
# n_stability indicates the number of valid stability classifications.

era5_stability_daily <- era5_hourly %>%
  group_by(date) %>%
  summarize(
    n_hours = n(),
    n_stability = sum(!is.na(atmospheric_stability)),
    
    unstable_fraction = mean(
      atmospheric_stability == "Unstable", na.rm = TRUE
    ),
    
    neutral_fraction = mean(
      atmospheric_stability == "Neutral", na.rm = TRUE
    ),
    
    stable_fraction = mean(
      atmospheric_stability == "Stable", na.rm = TRUE
    ),
    
    .groups = "drop"
  )

print(era5_stability_daily, n = 32)

summary(era5_stability_daily)

# Daily atmospheric ventilation indicators --------------------------------
#
# Daily statistics are calculated from hourly ventilation coefficients
# rather than from daily averages of wind speed and boundary layer height.
#
# Mean: average atmospheric ventilation or accumulation potential.
# Median: representative conditions, less sensitive to extreme values.
# Minimum ventilation: poorest hourly atmospheric ventilation.
# Maximum inverse ventilation: greatest hourly accumulation potential.

era5_ventilation_daily <- era5_hourly %>%
  group_by(date) %>%
  summarize(
    
    # Quality control
    n_hours = n(),
    
    # Ventilation coefficient (m2/s)
    ventilation_mean_m2s =
      mean(ventilation_coefficient_m2s, na.rm = TRUE),
    
    ventilation_median_m2s =
      median(ventilation_coefficient_m2s, na.rm = TRUE),
    
    ventilation_min_m2s =
      min(ventilation_coefficient_m2s, na.rm = TRUE),
    
    ventilation_max_m2s =
      max(ventilation_coefficient_m2s, na.rm = TRUE),
    
    # Inverse ventilation coefficient (s/m2)
    inverse_ventilation_mean_sm2 =
      mean(inverse_ventilation_sm2, na.rm = TRUE),
    
    inverse_ventilation_median_sm2 =
      median(inverse_ventilation_sm2, na.rm = TRUE),
    
    inverse_ventilation_max_sm2 =
      max(inverse_ventilation_sm2, na.rm = TRUE),
    
    .groups = "drop"
  )

print(era5_ventilation_daily, n = 32, width = Inf)

summary(era5_ventilation_daily)

# Combine daily atmospheric dispersion and stability indicators -----------

era5_daily <- era5_ventilation_daily %>%
  left_join(
    era5_stability_daily %>%
      select(
        date,
        n_stability,
        unstable_fraction,
        neutral_fraction,
        stable_fraction
      ),
    by = "date"
  )

str(era5_daily)

print(era5_daily, n = 32, width = Inf)

era5_daily %>%
  mutate(
    stability_sum = unstable_fraction +
      neutral_fraction +
      stable_fraction
  ) %>%
  select(date, stability_sum) %>%
  print(n = 32)

# Daily ERA5 meteorological and turbulence parameters ----------------------

era5_meteo_daily <- era5_hourly %>%
  group_by(date) %>%
  summarize(
    
    # Boundary layer height (m)
    blh_mean_m = mean(blh, na.rm = TRUE),
    blh_min_m  = min(blh, na.rm = TRUE),
    blh_max_m  = max(blh, na.rm = TRUE),
    
    # Wind speed (m/s)
    era5_wind_speed_ms = mean(wind_speed, na.rm = TRUE),
    
    # Air temperature (K)
    era5_air_temp_K = mean(t2m, na.rm = TRUE),
    
    # Mechanical turbulence (m/s)
    friction_velocity_mean_ms = mean(zust, na.rm = TRUE),
    
    # Thermal turbulence (W/m2)
    sensible_heat_flux_mean_Wm2 = mean(sensible_heat_flux, na.rm = TRUE),
    
    .groups = "drop"
  )

str(era5_meteo_daily)

summary(era5_meteo_daily)

# Combine daily meteorological and atmospheric dispersion data ------------

era5_daily <- era5_daily %>%
  left_join(
    era5_meteo_daily,
    by = "date"
  ) %>%
  arrange(date)

str(era5_daily)

colSums(is.na(era5_daily))

# Daily temporal coverage -------------------------------------------------
#
# The expected number of hourly observations is calculated using local
# calendar days in the America/Chicago time zone.
#
# A complete day normally contains 24 hours, but daylight saving time
# transitions can result in 23-hour or 25-hour days.
#
# coverage_fraction = available hours / expected hours

era5_daily <- era5_daily %>%
  mutate(
    expected_hours = as.numeric(
      difftime(
        as.POSIXct(
          paste(date + 1, "00:00:00"),
          tz = "America/Chicago"
        ),
        as.POSIXct(
          paste(date, "00:00:00"),
          tz = "America/Chicago"
        ),
        units = "hours"
      )
    ),
    
    coverage_fraction = n_hours / expected_hours,
    
    complete_day = n_hours == expected_hours
  )

era5_daily %>%
  select(
    date,
    n_hours,
    expected_hours,
    coverage_fraction,
    complete_day
  ) %>%
  print(n = 32)

table(era5_daily$complete_day)

# Define the IHSC study period ---------------------------------------------

dataset <- read.csv("Data/FinalDataset/DatasetV03.csv")

# Convert date format
dataset$date <- as.Date(dataset$date, format = "%m/%d/%Y")

# Define the IHSC study period
start_date <- min(dataset$date, na.rm = TRUE)
end_date   <- max(dataset$date, na.rm = TRUE)

start_date
end_date

# Number of calendar days
as.integer(end_date - start_date) + 1

# Check for missing dates after conversion
sum(is.na(dataset$date))

# ERA5 download period ----------------------------------------------------

era5_start_date <- start_date
era5_end_date <- end_date + 1

# Years required for ERA5 download
era5_years <- seq(
  year(era5_start_date),
  year(era5_end_date)
)

# Inspect download period
era5_start_date
era5_end_date
era5_years

# Automated ERA5 download function ----------------------------------------
download_era5 <- function(year, months) {
  
  # Define output filename
  file_name <- paste0(
    "ERA5_IHSC_", year, "_",
    sprintf("%02d", min(months)), "_",
    sprintf("%02d", max(months))
  )
  
  # Check whether the data have already been downloaded
  if (
    file.exists(file.path("Data/ERA5", paste0(file_name, ".zip"))) ||
    file.exists(file.path("Data/ERA5", paste0(file_name, ".nc")))
  ) {
    message("Already downloaded: ", file_name)
    return(invisible(NULL))
  }
  
  # Define ERA5 request
  request <- list(
    dataset_short_name = "reanalysis-era5-single-levels",
    product_type = "reanalysis",
    variable = era5_variables,
    year = as.character(year),
    month = sprintf("%02d", months),
    day = sprintf("%02d", 1:31),
    time = sprintf("%02d:00", 0:23),
    area = era5_area,
    data_format = "netcdf",
    download_format = "unarchived",
    target = paste0(file_name, ".nc")
  )
  
  # Download ERA5 data
  wf_request(
    request = request,
    transfer = TRUE,
    path = "Data/ERA5",
    time_out = 7200,
    verbose = TRUE
  )
}

# Test automated ERA5 download ---------------------------------------------

download_era5(2001, 12)

unzip(
  "Data/ERA5/ERA5_IHSC_2001_12_12.zip",
  list = TRUE
)

# Extract historical ERA5 NetCDF file -------------------------------------

unzip(
  "Data/ERA5/ERA5_IHSC_2001_2024_timeseries.zip",
  exdir = "Data/ERA5"
)

# Open historical ERA5 NetCDF file ----------------------------------------

nc_timeseries <- nc_open(
  "Data/ERA5/reanalysis-era5-single-levels-timeseries-sfch83r85if.nc"
)

# Inspect meteorological variables
names(nc_timeseries$var)

# Inspect dimensions
names(nc_timeseries$dim)

# Inspect complete NetCDF structure
print(nc_timeseries)

# Verify historical ERA5 spatial and temporal coverage ---------------------

# Geographical coordinates
ncvar_get(nc_timeseries, "latitude")
ncvar_get(nc_timeseries, "longitude")

# Extract time dimension
era5_time_full <- ncvar_get(nc_timeseries, "valid_time")

# Number of hourly observations
length(era5_time_full)

# Time units
ncatt_get(nc_timeseries, "valid_time", "units")

# Time range in original units
range(era5_time_full)

# Convert ERA5 timestamps to UTC datetime ---------------------------------

era5_datetime_full <- as.POSIXct(
  era5_time_full,
  origin = "1970-01-01",
  tz = "UTC"
)

# Inspect temporal range
range(era5_datetime_full)

# Check duplicated timestamps
sum(duplicated(era5_datetime_full))

# Check temporal intervals (seconds)
table(diff(era5_time_full))

# Extract historical hourly ERA5 meteorological data ----------------------

era5_hourly_full <- tibble(
  
  # Timestamp in UTC
  datetime_utc = era5_datetime_full,
  
  # Wind components (m/s)
  u10 = as.numeric(ncvar_get(nc_timeseries, "u10")),
  v10 = as.numeric(ncvar_get(nc_timeseries, "v10")),
  
  # Air and dewpoint temperature (K)
  t2m = as.numeric(ncvar_get(nc_timeseries, "t2m")),
  d2m = as.numeric(ncvar_get(nc_timeseries, "d2m")),
  
  # Boundary layer height (m)
  blh = as.numeric(ncvar_get(nc_timeseries, "blh")),
  
  # Surface pressure (Pa)
  sp = as.numeric(ncvar_get(nc_timeseries, "sp")),
  
  # Surface sensible heat flux
  sshf = as.numeric(ncvar_get(nc_timeseries, "sshf")),
  
  # Surface solar radiation
  ssrd = as.numeric(ncvar_get(nc_timeseries, "ssrd")),
  
  # Total cloud cover
  tcc = as.numeric(ncvar_get(nc_timeseries, "tcc")),
  
  # Total precipitation
  tp = as.numeric(ncvar_get(nc_timeseries, "tp"))
)

str(era5_hourly_full)

summary(era5_hourly_full)

colSums(is.na(era5_hourly_full))

# Inspect ERA5 variable units ---------------------------------------------

era5_units <- tibble(
  variable = c(
    "u10", "v10", "t2m", "d2m", "blh",
    "sp", "sshf", "ssrd", "tcc", "tp"
  ),
  
  units = sapply(
    variable,
    function(x) {
      ncatt_get(nc_timeseries, x, "units")$value
    }
  )
)

print(era5_units, n = Inf)

# Inspect accumulated variable attributes --------------------------------

ncatt_get(nc_timeseries, "sshf")
ncatt_get(nc_timeseries, "ssrd")
ncatt_get(nc_timeseries, "tp")

# Compare original and time-series ERA5 downloads -------------------------

era5_comparison <- era5_hourly %>%
  select(
    datetime_utc,
    u10, v10, t2m, blh, sp,
    sshf, ssrd, tcc, tp
  ) %>%
  inner_join(
    era5_hourly_full %>%
      select(
        datetime_utc,
        u10, v10, t2m, blh, sp,
        sshf, ssrd, tcc, tp
      ),
    by = "datetime_utc",
    suffix = c("_original", "_timeseries")
  )

# Check number of matching hourly observations
nrow(era5_comparison)

# Compare meteorological values between ERA5 download methods --------------

common_variables <- c(
  "u10", "v10", "t2m", "blh", "sp",
  "sshf", "ssrd", "tcc", "tp"
)

era5_comparison_stats <- map_dfr(
  common_variables,
  function(v) {
    
    original <- era5_comparison[[paste0(v, "_original")]]
    timeseries <- era5_comparison[[paste0(v, "_timeseries")]]
    
    difference <- timeseries - original
    
    tibble(
      variable = v,
      mean_original = mean(original),
      mean_timeseries = mean(timeseries),
      mean_difference = mean(difference),
      mean_absolute_difference = mean(abs(difference)),
      max_absolute_difference = max(abs(difference)),
      RMSE = sqrt(mean(difference^2)),
      correlation = cor(original, timeseries)
    )
  }
)

# Inspect comparison results
print(era5_comparison_stats, width = Inf)

# ERA5 friction velocity: annual test request -----------------------------
# Friction velocity is required to estimate mechanical turbulence
# and calculate the Monin-Obukhov atmospheric stability parameter.

request_zust <- list(
  dataset_short_name = "reanalysis-era5-single-levels",
  product_type = "reanalysis",
  variable = "friction_velocity",
  year = "2002",
  month = sprintf("%02d", 1:12),
  day = sprintf("%02d", 1:31),
  time = sprintf("%02d:00", 0:23),
  
  # Single grid point, consistent with the historical time-series dataset
  area = c(41.75, -87.50, 41.75, -87.50),
  
  data_format = "netcdf",
  download_format = "unarchived",
  target = "ERA5_IHSC_zust_2002.nc"
)

# Download friction velocity ----------------------------------------------

wf_request(
  request = request_zust,
  transfer = TRUE,
  path = "Data/ERA5",
  time_out = 7200,
  verbose = TRUE
)

# Check downloaded friction velocity file -------------------------------

list.files("Data/ERA5", pattern = "zust")

# Open annual friction velocity NetCDF file -------------------------------

nc_zust <- nc_open("Data/ERA5/ERA5_IHSC_zust_2002.nc")

# Inspect available variables
names(nc_zust$var)

# Inspect dimensions
names(nc_zust$dim)

# Verify geographical coordinates
ncvar_get(nc_zust, "latitude")
ncvar_get(nc_zust, "longitude")

# Extract time dimension
zust_time <- ncvar_get(nc_zust, "valid_time")

# Number of hourly observations
length(zust_time)

# Verify time units
ncatt_get(nc_zust, "valid_time", "units")

# Verify friction velocity units
ncatt_get(nc_zust, "zust", "units")

# Extract hourly friction velocity ----------------------------------------

era5_zust_2002 <- tibble(
  
  datetime_utc = as.POSIXct(
    zust_time,
    origin = "1970-01-01",
    tz = "UTC"
  ),
  
  zust = as.numeric(
    ncvar_get(nc_zust, "zust")
  )
)

# Close NetCDF file
nc_close(nc_zust)

str(era5_zust_2002)

summary(era5_zust_2002)

colSums(is.na(era5_zust_2002))

# Check temporal continuity
table(diff(as.numeric(era5_zust_2002$datetime_utc)))

# Check duplicated timestamps
sum(duplicated(era5_zust_2002$datetime_utc))

# Automated annual ERA5 friction velocity download ------------------------
#
# Download hourly friction velocity for the selected IHSC ERA5 grid point
# (latitude = 41.75, longitude = -87.50).
#
# Annual requests are used to reduce the number of API requests.
# Existing NetCDF files are skipped to avoid repeated downloads.

download_era5_zust <- function(year) {
  
  # Output filename
  file_name <- paste0("ERA5_IHSC_zust_", year, ".nc")
  
  # Skip previously downloaded files
  if (file.exists(file.path("Data/ERA5", file_name))) {
    message("Already downloaded: ", file_name)
    return(invisible(NULL))
  }
  
  # Define annual request
  request_zust <- list(
    dataset_short_name = "reanalysis-era5-single-levels",
    product_type = "reanalysis",
    variable = "friction_velocity",
    year = as.character(year),
    month = sprintf("%02d", 1:12),
    day = sprintf("%02d", 1:31),
    time = sprintf("%02d:00", 0:23),
    area = c(41.75, -87.50, 41.75, -87.50),
    data_format = "netcdf",
    download_format = "unarchived",
    target = file_name
  )
  
  # Download data
  wf_request(
    request = request_zust,
    transfer = TRUE,
    path = "Data/ERA5",
    time_out = 7200,
    verbose = TRUE
  )
}

# Download annual ERA5 friction velocity data -----------------------------
#
# Download hourly friction velocity for 2001-2024.
# Previously downloaded files are automatically skipped.
# If a request fails, the error is recorded and the loop continues
# with the next year.

failed_years <- integer(0)

for (yr in 2001:2024) {
  
  message("Processing year: ", yr)
  
  tryCatch(
    {
      download_era5_zust(yr)
    },
    error = function(e) {
      message("Download failed for ", yr, ": ", conditionMessage(e))
      failed_years <<- c(failed_years, yr)
    }
  )
}
