#!/usr/bin/env Rscript
# Fit three loss models (Exponential, Log-Normal, Gamma) to solar generation data
# Robust error handling: if one fails, others continue
# Use ALL data (97k observations) for final fit
#
# Panel specifications:
#   - Aspect (true azimuth): 227° (SW-facing)
#   - Slope: 32° from horizontal
#   - 21 panels × 321 W = 6.741 kW nominal
#
# Data filtering: zenith <= 100° (excludes deep night, retains dusk/dawn diffuse)
# Model: Y0 (peak performance from solar geometry) + q (loss from clouds, snow, etc.)

source("R/utilities.r")
source("R/data-processing.r")

library(data.table)
library(lubridate)
library(mgcv)
library(cmdstanr)

cat("================================================\n")
cat("  SOLAR GENERATION LOSS MODEL - MULTI-FAMILY FIT\n")
cat("================================================\n\n")

cat("Loading and preparing data...\n")
dat <- load_latest_data()
dat <- apply_standard_transformations(dat, addSolarPos = TRUE)

# Full dataset
# generation not missing and zenith angle <= 100 (excludes night, retains dusk/dawn)
dat_model <- dat[!is.na(generation) &
  # morning: only include sun above horizon (zenith <= 90)
  # evening: include bright sky after sunset (zenith <= 100)
  (azimuth < 180 & zenith <= 90) | (azimuth >= 180 & zenith <= 100)]

cat("  Total observations:", nrow(dat_model), "\n")
cat("  Columns include: generation, zenith, azimuth, angle_of_incidence, solarYear, bev\n")
cat("  Filtering summary:\n")
cat("    - Non-missing generation:", nrow(dat[!is.na(generation)]), "\n")
cat("    - Non-missing zenith/azimuth:", nrow(dat[!is.na(zenith) & !is.na(azimuth)]), "\n")
cat("    - zenith <= 100 (practical daylight):", nrow(dat[!is.na(generation) & zenith <= 100]), "\n")
cat("    - Final (all filters):", nrow(dat_model), "\n\n")

# Fit GAM to bin maxima for tight Y0 upper envelope
cat("Fitting GAM to bin maxima for capacity upper envelope...\n")
dat_daytime <- dat_model[zenith <= 90]
dat_daytime[, az_bin := cut(azimuth, breaks = seq(0, 360, by = 10), include.lowest = TRUE)]
dat_daytime[, zen_bin := cut(zenith, breaks = seq(0, 90, by = 10), include.lowest = TRUE)]

bin_maxima <- dat_daytime[, .(
  max_gen = max(generation, na.rm = TRUE),
  mean_az = mean(azimuth, na.rm = TRUE),
  mean_zen = mean(zenith, na.rm = TRUE),
  n_obs = .N
), by = .(az_bin, zen_bin)]

bin_maxima <- bin_maxima[is.finite(max_gen) & n_obs >= 5]

gam_Y0 <- gam(
  max_gen ~ te(mean_az, mean_zen, bs = c("cc", "tp"), k = c(8, 8)),
  data = bin_maxima,
  family = gaussian(),
  method = "REML"
)

# Predict Y0 for all observations with hard constraint
