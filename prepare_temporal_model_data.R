# Prepare temporal model data with zenith-based filtering
# Removes "genuine zero" generation hours while preserving valid morning/evening data

library(data.table)
library(lubridate)

source("R/utilities.r")
source("R/data-processing.r")

cat("=== Temporal Model Data Preparation ===\n\n")

# Load and apply base transformations
cat("Loading and preparing base data...\n")
dat <- load_latest_data()
dat <- add_datetime_columns(dat)
dat <- add_solar_year(dat)
dat <- add_bev_flag(dat)
dat <- add_consumption_derived(dat)
dat <- add_solar_position(dat)  # Computes zenith, azimuth

# Extract temporal features
dat[, hour := hour(dateTime)]
dat[, dayOfYear := yday(dateTime)]

cat("Total records with solar position: ", nrow(dat[!is.na(generation)]), "\n")

# Apply zenith threshold filter
cat("Applying zenith threshold filter (removes genuine zero-generation hours)...\n")
threshold_curves <- readRDS("zenith_threshold_curves.rds")
dat <- filter_by_zenith_threshold(dat, threshold_curves)

cat("Records after zenith filter: ", nrow(dat), "\n")

# Filter to plausible daylight hours (Fourier model covers 6am-9pm)
dat <- dat[hour %between% c(6, 21)]

cat("Records after hour filter (6-21): ", nrow(dat), "\n")

# Create Fourier features
cat("\nCreating Fourier basis features...\n")
dat[, doy_sin := sin(2 * pi * dayOfYear / 365)]
dat[, doy_cos := cos(2 * pi * dayOfYear / 365)]
dat[, hour_sin := sin(2 * pi * hour / 24)]
dat[, hour_cos := cos(2 * pi * hour / 24)]
dat[, doy_sin_hour_sin := doy_sin * hour_sin]
dat[, doy_sin_hour_cos := doy_sin * hour_cos]
dat[, doy_cos_hour_sin := doy_cos * hour_sin]
dat[, doy_cos_hour_cos := doy_cos * hour_cos]

cat("✓ Fourier features added\n")

# Summary statistics
cat("\n=== Data Summary ===\n")
cat("Generation range: [", round(min(dat$generation, na.rm=T), 3),
    ", ", round(max(dat$generation, na.rm=T), 3), "] kWh\n", sep="")
cat("Date range: ", min(dat$dateForm), " to ", max(dat$dateForm), "\n", sep="")
cat("Temporal coverage: ", length(unique(dat$dateForm)), " unique dates\n")

# Save prepared data
cat("\nSaving prepared dataset...\n")
saveRDS(dat, "dat_temporal_model_prepared.rds")
fwrite(dat[, .(dateTime, hour, dayOfYear, generation, zenith, azimuth, 
               doy_sin, doy_cos, hour_sin, hour_cos,
               doy_sin_hour_sin, doy_sin_hour_cos, doy_cos_hour_sin, doy_cos_hour_cos)],
       "temporal_model_data_prepared.csv")

cat("✓ Saved dat_temporal_model_prepared.rds\n")
cat("✓ Saved temporal_model_data_prepared.csv\n")

cat("\n=== Ready for Stan modeling ===\n")
cat("Dataset:", nrow(dat), "records\n")
cat("Use these for stan_data list:\n")
cat("  N = nrow(dat)\n")
cat("  generation = dat$generation\n")
cat("  doy_sin, doy_cos, hour_sin, hour_cos = dat[, .(doy_sin, doy_cos, hour_sin, hour_cos)]\n")
cat("  Interaction terms (8 total)\n")
