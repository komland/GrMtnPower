# Temporal Fourier Model for Y0 Estimation
# Simple 2D model: Y0 = f(dayOfYear, hour)
# Loss ~ Normal(0, sigma)

library(data.table)
library(lubridate)

source("R/utilities.r")
source("R/data-processing.r")

# Load data
cat("Loading data...\n")
dat <- load_latest_data()
dat <- add_datetime_columns(dat)
dat <- add_solar_year(dat)
dat <- add_bev_flag(dat)
dat <- add_consumption_derived(dat)

# Extract temporal features
dat[, hour := hour(dateTime)]
dat[, dayOfYear := yday(dateTime)]

# Filter to daylight records with generation
dat_model <- dat[!is.na(generation) & hour %between% c(6, 21)]
cat("Filtered to", nrow(dat_model), "daylight records (hours 6-21)\n")

# Create Fourier features
dat_model[, doy_sin := sin(2 * pi * dayOfYear / 365)]
dat_model[, doy_cos := cos(2 * pi * dayOfYear / 365)]
dat_model[, hour_sin := sin(2 * pi * hour / 24)]
dat_model[, hour_cos := cos(2 * pi * hour / 24)]
dat_model[, doy_sin_hour_sin := doy_sin * hour_sin]
dat_model[, doy_sin_hour_cos := doy_sin * hour_cos]
dat_model[, doy_cos_hour_sin := doy_cos * hour_sin]
dat_model[, doy_cos_hour_cos := doy_cos * hour_cos]

# Fit Fourier model
cat("Fitting Fourier model...\n")
fit_fourier <- lm(
  generation ~ doy_sin + doy_cos + hour_sin + hour_cos +
               doy_sin_hour_sin + doy_sin_hour_cos + 
               doy_cos_hour_sin + doy_cos_hour_cos,
  data = dat_model
)

# Extract Y0 and loss
dat_model[, Y0_fitted := predict(fit_fourier)]
dat_model[, Y0 := pmax(Y0_fitted, 0)]  # Clip to non-negative
dat_model[, loss := generation - Y0]
dat_model[Y0 > 0.01, efficiency := generation / Y0]
dat_model[Y0 <= 0.01, efficiency := NA_real_]

# Summary statistics
cat("\n=== Model Summary ===\n")
cat("Y0 range:", round(min(dat_model$Y0), 3), "to", round(max(dat_model$Y0), 3), "kWh\n")
cat("Loss mean:", round(mean(dat_model$loss), 4), "sd:", round(sd(dat_model$loss), 4), "\n")
cat("Efficiency mean:", round(mean(dat_model$efficiency, na.rm=TRUE), 3), 
    "median:", round(median(dat_model$efficiency, na.rm=TRUE), 3), "\n")
cat("Model R²:", round(summary(fit_fourier)$r.squared, 4), "\n")

# Save model and data
cat("\nSaving results...\n")
saveRDS(fit_fourier, "fit_temporal_fourier_model.rds")
fwrite(dat_model[, .(dateTime, hour, dayOfYear, generation, Y0, loss, efficiency)], 
       "temporal_model_results.csv")

cat("✓ Model saved to fit_temporal_fourier_model.rds\n")
cat("✓ Results saved to temporal_model_results.csv\n")
