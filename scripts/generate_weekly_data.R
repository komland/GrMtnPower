#!/usr/bin/env Rscript
# Generate weekly performance summary data using Stage 3 Fourier Y0 model
# This creates the data file; formatting/reporting is separate

library(data.table)
library(lubridate)

source("R/utilities.r")
source("R/data-processing.r")

# Load latest data
dat <- load_latest_data()

# Apply standard transformations
dat <- apply_standard_transformations(dat)

# Add datetime features for Fourier model
dat[, dayOfYear := yday(dateForm)]
dat[, hour_num := hour(dateTime)]

# Add Fourier features
dat[, doy_sin := sin(2 * pi * dayOfYear / 365)]
dat[, doy_cos := cos(2 * pi * dayOfYear / 365)]
dat[, hour_sin := sin(2 * pi * hour_num / 24)]
dat[, hour_cos := cos(2 * pi * hour_num / 24)]
dat[, doy_sin_hour_sin := doy_sin * hour_sin]
dat[, doy_sin_hour_cos := doy_sin * hour_cos]
dat[, doy_cos_hour_sin := doy_cos * hour_sin]
dat[, doy_cos_hour_cos := doy_cos * hour_cos]

# Load Stage 3 Stan model and extract posterior mean coefficients
if (!file.exists("models/fit_stage3_stan.rds")) {
  stop("Stage 3 Stan model not found at models/fit_stage3_stan.rds")
}

fit_stage3 <- readRDS("models/fit_stage3_stan.rds")
stage3_coef <- fit_stage3$summary(c("beta"))$mean

# Predict Y0 using Fourier series
dat[, Y0 := exp(
  stage3_coef[1] +
  stage3_coef[2] * doy_sin +
  stage3_coef[3] * doy_cos +
  stage3_coef[4] * hour_sin +
  stage3_coef[5] * hour_cos +
  stage3_coef[6] * doy_sin_hour_sin +
  stage3_coef[7] * doy_sin_hour_cos +
  stage3_coef[8] * doy_cos_hour_sin +
  stage3_coef[9] * doy_cos_hour_cos
)]

# Add ISO week and year columns
dat[, isoweek := isoweek(dateTime)]
dat[, year := year(dateTime)]

# Calculate weekly summaries (only for hours where Y0 >= 0.01)
weekly_summary <- dat[Y0 >= 0.01, .(
  total_Y0 = sum(Y0, na.rm = TRUE),
  total_gen = sum(generation, na.rm = TRUE),
  n_hours = .N
), by = .(year, isoweek)]

# Save to data directory
if (!dir.exists("data")) dir.create("data")
saveRDS(weekly_summary, "data/weekly_summary.RDS")

cat("Saved weekly summary data to data/weekly_summary.RDS\n")
cat("  Using Stage 3 (Stan) Fourier Y0 model\n")
cat("  Rows:", nrow(weekly_summary), "\n")
cat("  ISO weeks covered:", length(unique(weekly_summary$isoweek)), "\n")
cat("  Years covered:", paste(sort(unique(weekly_summary$year)), collapse = ", "), "\n")
