# ERA5 historical data acquisition - IHSC ---------------------------------
# Study period: 2001-12-03 through 2024-11-18 (Chicago local dates).
# Run from the IHSC project root. Do not run concurrently with another
# download loop writing to the same directory.
#
# Part 1: ERA5 point time series (downloaded through the CDS website).
# Part 2: Annual friction velocity files (downloaded through the CDS API).
# Dispersion calculations and merging belong in ERA5_03_DispersionAnalysis.R.

# Packages (install only once) --------------------------------------------
# install.packages(c("ecmwfr", "ncdf4", "rstudioapi"))
library(ecmwfr)
library(ncdf4)

# API authentication (one-time setup) -------------------------------------
# Uncomment only to register or replace the API key in the local keychain.
# Paste the CDS API key into the dialog, not the website password.
# Never include the actual key in this script or in Git history.
# ecmwfr::wf_set_key(
#   key = rstudioapi::askForPassword("Enter your CDS API key")
# )

# Study period and geographical coordinates -------------------------------
start_date <- as.Date("2001-12-03")
end_date <- as.Date("2024-11-18")
era5_start_date <- start_date
era5_end_date <- end_date + 1
# Extra UTC day ensures coverage of the final Chicago local day.
era5_years <- 2001:2024
selected_lat <- 41.75
selected_lon <- -87.50
era5_dir <- "Data/ERA5"
stopifnot(dir.exists(era5_dir))

# Historical ERA5 time series --------------------------------------------
# Dataset: reanalysis-era5-single-levels-timeseries
# https://cds.climate.copernicus.eu/datasets/reanalysis-era5-single-levels-timeseries?tab=download
# Website request: location 41.75 N, -87.50 E (negative = west),
# 2001-12-03 through 2024-11-19 inclusive, NetCDF, hourly.
# Save the downloaded ZIP as ERA5_IHSC_2001_2024_timeseries.zip.
# Variables selected in the website form:
era5_variables <- c(
  "10m_u_component_of_wind", "10m_v_component_of_wind",
  "2m_temperature", "2m_dewpoint_temperature", "boundary_layer_height",
  "surface_pressure", "surface_sensible_heat_flux",
  "surface_solar_radiation_downwards", "total_cloud_cover",
  "total_precipitation"
)
# Friction velocity was not available in this time-series selection.
# It is retrieved separately below using the original ERA5 dataset.

timeseries_zip <- file.path(era5_dir, "ERA5_IHSC_2001_2024_timeseries.zip")
if (!file.exists(timeseries_zip)) {
  stop("Download the historical time-series ZIP from CDS first.")
}
archive_contents <- unzip(timeseries_zip, list = TRUE)
print(archive_contents)
nc_members <- archive_contents$Name[grepl("\\.nc$", archive_contents$Name)]
stopifnot(length(nc_members) == 1L)
# Preserve the original internal filename, as used in method validation.
timeseries_nc <- file.path(era5_dir, nc_members)
if (!file.exists(timeseries_nc)) {
  unzip(timeseries_zip, files = nc_members, exdir = era5_dir)
}

# Verify historical time-series file --------------------------------------
check_timeseries <- function(path) {
  nc <- nc_open(path)
  on.exit(nc_close(nc))
  expected_vars <- c("u10", "v10", "t2m", "d2m", "blh", "sp",
                     "sshf", "ssrd", "tcc", "tp")
  expected_time <- seq(
    as.POSIXct(era5_start_date, tz = "UTC"),
    as.POSIXct(era5_end_date + 1, tz = "UTC") - 3600,
    by = "hour"
  )
  stopifnot(
    all(expected_vars %in% names(nc$var)),
    all(ncvar_get(nc, "latitude") == selected_lat),
    all(ncvar_get(nc, "longitude") == selected_lon),
    ncatt_get(nc, "valid_time", "units")$value == "seconds since 1970-01-01",
    identical(as.numeric(ncvar_get(nc, "valid_time")), as.numeric(expected_time))
  )
  for (v in expected_vars) {
    x <- ncvar_get(nc, v)
    stopifnot(length(x) == length(expected_time), all(is.finite(x)))
  }
  message("Historical time series verified: ", length(expected_time), " hours")
}
check_timeseries(timeseries_nc)

# Annual friction velocity quality control --------------------------------
# Check existing files before skipping them. Full calendar years are
# downloaded, including 2001 and 2024; trimming occurs during processing.
check_zust <- function(path, year) {
  nc <- nc_open(path)
  on.exit(nc_close(nc))
  expected_time <- seq(
    as.POSIXct(sprintf("%04d-01-01 00:00:00", year), tz = "UTC"),
    as.POSIXct(sprintf("%04d-01-01 00:00:00", year + 1), tz = "UTC") - 3600,
    by = "hour"
  )
  stopifnot(
    "zust" %in% names(nc$var),
    all(ncvar_get(nc, "latitude") == selected_lat),
    all(ncvar_get(nc, "longitude") == selected_lon),
    ncatt_get(nc, "valid_time", "units")$value == "seconds since 1970-01-01",
    ncatt_get(nc, "zust", "units")$value == "m s**-1",
    identical(as.numeric(ncvar_get(nc, "valid_time")), as.numeric(expected_time))
  )
  x <- as.numeric(ncvar_get(nc, "zust"))
  stopifnot(length(x) == length(expected_time), all(is.finite(x)), all(x >= 0))
  invisible(TRUE)
}

# Automated annual ERA5 friction velocity download ------------------------
download_era5_zust <- function(year) {
  file_name <- paste0("ERA5_IHSC_zust_", year, ".nc")
  nc_path <- file.path(era5_dir, file_name)
  zip_path <- sub("\\.nc$", ".zip", nc_path)

  # Do not overwrite existing files; flag invalid files for manual review.
  if (file.exists(nc_path)) {
    check_zust(nc_path, year)
    message("Already downloaded and verified: ", file_name)
    return(invisible(nc_path))
  }

  if (!file.exists(zip_path)) {
    request_zust <- list(
      dataset_short_name = "reanalysis-era5-single-levels",
      product_type = "reanalysis",
      variable = "friction_velocity",
      year = as.character(year),
      month = sprintf("%02d", 1:12),
      day = sprintf("%02d", 1:31),
      time = sprintf("%02d:00", 0:23),
      area = c(selected_lat, selected_lon, selected_lat, selected_lon),
      data_format = "netcdf",
      download_format = "unarchived",
      target = file_name
    )
    wf_request(request = request_zust, transfer = TRUE,
               path = era5_dir, time_out = 7200, verbose = TRUE)
  }

  # CDS may return a ZIP instead of the requested NetCDF file.
  if (!file.exists(nc_path) && file.exists(zip_path)) {
    members <- unzip(zip_path, list = TRUE)$Name
    members <- members[grepl("\\.nc$", members)]
    stopifnot(length(members) == 1L)
    tmp <- tempfile("zust_")
    dir.create(tmp)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
    unzip(zip_path, files = members, exdir = tmp)
    check_zust(file.path(tmp, members), year)
    stopifnot(file.copy(file.path(tmp, members), nc_path, overwrite = FALSE))
  }
  check_zust(nc_path, year)
  message("Downloaded and verified: ", file_name)
  invisible(nc_path)
}

# Download annual friction velocity data ----------------------------------
# Set TRUE only when ready to launch or resume the download loop.
# Leave FALSE if the original loop is still running in another session.
run_downloads <- FALSE
failed_years <- integer(0)

if (run_downloads) {
  for (yr in era5_years) {
    message("Processing year: ", yr)
    tryCatch(
      download_era5_zust(yr),
      error = function(e) {
        message("Download failed for ", yr, ": ", conditionMessage(e))
        failed_years <<- c(failed_years, yr)
      }
    )
  }
  print(failed_years)
}

# Final inventory and quality control -------------------------------------
# Run after downloads finish. Missing or invalid years are reported.
# Invalid files must be moved or renamed before retrying; they are not
# automatically deleted. A complete leap year contains 8784 hours.
zust_inventory <- do.call(rbind, lapply(era5_years, function(yr) {
  path <- file.path(era5_dir, paste0("ERA5_IHSC_zust_", yr, ".nc"))
  status <- if (!file.exists(path)) {
    "Missing"
  } else {
    tryCatch({ check_zust(path, yr); "Verified" },
             error = function(e) paste("Invalid:", conditionMessage(e)))
  }
  data.frame(year = yr, file = path, status = status)
}))
print(zust_inventory, row.names = FALSE)
print(table(zust_inventory$status))
if (all(zust_inventory$status == "Verified")) {
  message("All 24 annual friction velocity files verified.")
} else {
  message("Some annual files are missing or invalid; review inventory.")
}
