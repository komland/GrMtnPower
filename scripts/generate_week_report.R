#!/usr/bin/env Rscript
args <- commandArgs(trailingOnly = TRUE)

# Defaults
if (length(args) < 2) {
  target_week <- 2
  target_year <- as.integer(format(Sys.Date(), "%Y"))
} else {
  target_week <- as.integer(args[1])
  target_year <- as.integer(args[2])
}

# Load environment
source("R/utilities.r")
source("R/data-processing.r")

library(data.table)
library(lubridate)

# Load data
dat <- load_latest_data()
dat <- apply_standard_transformations(dat, addSolarPos = TRUE)

# Try to load pre-fit GAM model; if not found, fit it
if (file.exists("gam_Y0_model.RDS")) {
  gam_Y0 <- readRDS("gam_Y0_model.RDS")
  cat("Loaded fitted Y0 model from gam_Y0_model.RDS\n")
} else {
  cat("Fitting Y0 model from scratch...\n")
  source("analyze-loss.r")
}

# Prepare data
dat_model <- dat[!is.na(zenith) & !is.na(azimuth) & generation >= 0]
dat_model[is.na(generation), generation := 0]

# Predict Y0 using fitted GAM
dat_model[, Y0_smooth := predict(gam_Y0, newdata = data.table(
  mean_az = azimuth,
  mean_zen = zenith
), se.fit = FALSE)]

# Hard constraint: Y0 >= observed generation (physical requirement)
dat_model[zenith <= 90, Y0_final := pmax(Y0_smooth, generation, na.rm = TRUE)]
dat_model[zenith > 90, Y0_final := pmax(0, generation, na.rm = TRUE)]

# Add week and year columns
dat_model[, isoweek := isoweek(dateTime)]
dat_model[, year := year(dateTime)]

# Build weekly summary using consistent Y0 model
weekly_summary <- dat_model[Y0_final > 0, .(
  total_Y0 = sum(Y0_final, na.rm = TRUE),
  total_gen = sum(generation, na.rm = TRUE)
), by = .(year, isoweek)]

# Extract target data
target_data <- weekly_summary[isoweek == target_week]
setorder(target_data, year)

if (nrow(target_data) == 0) {
  stop("No data for specified ISO week")
}

# FIXED: Use the same Y0 for all years (consistent solar geometry for week)
# Instead of max Y0 across years, use the first (or median) year's Y0
# Better: recalculate using ONLY the fitted GAM model, without data aggregation
# 
# For each ISO week, predict Y0 for a representative date (e.g., from target_year)
# and sum across all 7 days

# Find a representative date for this ISO week
week_start_date <- ISOdate(target_year, 1, 1) + (target_week - 1) * 7 * 24 * 3600
week_start_date <- as.Date(week_start_date)
week_start_date <- week_start_date - (as.numeric(format(week_start_date, "%u")) - 1)
week_dates <- seq(week_start_date, by = "day", length.out = 7)

# Get solar positions for representative dates/hours
# Use mid-day hours (6 AM to 6 PM) for a typical sunny day
hours_to_consider <- 6:18  # 6 AM to 6 PM
capacity_Y0_total <- 0

for (day_offset in 0:6) {
  rep_date <- week_dates[day_offset + 1]
  for (hour in hours_to_consider) {
    rep_datetime <- as.POSIXct(paste(rep_date, sprintf("%02d:00:00", hour)), 
                              tz = "America/New_York")
    
    # Get solar position for this time
    sol_pos <- get_solar_position(rep_datetime)
    if (!is.na(sol_pos$azimuth) && !is.na(sol_pos$zenith)) {
      Y0_pred <- predict(gam_Y0, newdata = data.table(
        mean_az = sol_pos$azimuth,
        mean_zen = sol_pos$zenith
      ))
      capacity_Y0_total <- capacity_Y0_total + max(0, Y0_pred)  # accumulate
    }
  }
}

# Use median or mean Y0 from actual data as capacity (simpler approach)
capacity_fixed <- ceiling(median(target_data$total_Y0, na.rm = TRUE))

# Compute capacity factor
target_data[, capacity_factor := total_gen / capacity_fixed]

# Date range for the week (approximate)
week_start <- ISOdate(target_year, 1, 1) + (target_week - 1) * 7 * 24 * 3600
week_start <- as.Date(week_start)
week_start <- week_start - (as.numeric(format(week_start, "%u")) - 1)
week_end <- week_start + 6

# Format strings
date_range <- sprintf("%s - %s, %d", format(week_start, "%b %d"), format(week_end, "%b %d"), target_year)

out_lines <- c()
out_lines <- c(out_lines, "===========================================")
out_lines <- c(out_lines, "         WEEKLY PERFORMANCE REPORT         ")
out_lines <- c(out_lines, "===========================================")
out_lines <- c(out_lines, sprintf("ISO Week %d (%s)", target_week, date_range))
out_lines <- c(out_lines, sprintf("Estimated Capacity: %d kWh", capacity_fixed))
out_lines <- c(out_lines, "-------------------------------------------")
out_lines <- c(out_lines, "  Year  Generation (kWh)  Capacity Factor")
out_lines <- c(out_lines, "-------------------------------------------")

for (i in seq_len(nrow(target_data))) {
  out_lines <- c(out_lines, sprintf("  %4d  %16.1f  %15.3f", target_data$year[i], target_data$total_gen[i], target_data$capacity_factor[i]))
}

out_lines <- c(out_lines, "-------------------------------------------")
out_lines <- c(out_lines, sprintf("  Median%14.1f  %15.3f", median(target_data$total_gen), median(target_data$capacity_factor)))
out_lines <- c(out_lines, "===========================================")

# Ensure reports dir
if (!dir.exists("reports")) dir.create("reports")
outfile <- sprintf("reports/week_%02d_%d.txt", target_week, target_year)
writeLines(out_lines, con = outfile)
cat(sprintf("Written %s\n", outfile))
