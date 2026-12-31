#!/usr/bin/env Rscript
# Stan-based solar generation model fitting
# Two-level model: Y0 (peak performance) + log-normal losses

source("R/utilities.r")
source("R/data-processing.r")

library(data.table)
library(lubridate)
library(mgcv)
library(cmdstanr)

cat("Loading data...\n")
dat <- load_latest_data()
dat <- apply_standard_transformations(dat, addSolarPos = TRUE)

# Filter to valid observations
dat_model <- dat[!is.na(zenith) & !is.na(azimuth) & generation >= 0]
dat_model[is.na(generation), generation := 0]

cat("Preparing basis functions for smooth surface...\n")
# Fit a simple GAM to get basis functions for the smooth surface
# We'll extract the basis matrix and use it in Stan

# Use a tensor product smooth for 2D surface
gam_basis <- gam(
  generation ~ te(azimuth, zenith, bs = c("cc", "tp"), k = c(10, 10)),
  data = dat_model,
  family = gaussian(),
  method = "REML"
)

# Extract basis matrix for predictions
X_basis <- predict(gam_basis, type = "lpmatrix")
K_basis <- ncol(X_basis)

cat("  Basis dimension:", K_basis, "\n")
cat("  Number of observations:", nrow(dat_model), "\n")

# Prepare data for Stan
stan_data <- list(
  N = nrow(dat_model),
  generation = dat_model$generation,
  azimuth = dat_model$azimuth,
  zenith = dat_model$zenith,
  K_basis = K_basis,
  X_basis = X_basis
)

cat("Compiling Stan model...\n")
model <- cmdstan_model("stan/solar_generation_model.stan")

cat("Fitting model...\n")
fit <- model$sample(
  data = stan_data,
  chains = 2,
  iter_warmup = 500,
  iter_sampling = 500,
  refresh = 0,
  seed = 42
)

cat("\nModel fit complete!\n")
cat("Summary of parameters:\n")
print(fit$summary(c("mu_loss", "sigma_loss")))

# Save the fit object
saveRDS(fit, "stan_fit.RDS")
saveRDS(gam_basis, "stan_gam_basis.RDS")
cat("\nSaved fit object to stan_fit.RDS\n")

# Extract posterior draws for Y0 (peak performance)
cat("\nExtracting posterior draws for Y0 predictions...\n")
draws <- fit$draws()
# (Further analysis can follow here)
