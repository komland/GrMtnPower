#!/usr/bin/env Rscript
# Quick validation: Stan model compilation and sampling on small subset
# Should complete in ~2-3 minutes

source("R/utilities.r")
source("R/data-processing.r")

library(data.table)
library(lubridate)
library(mgcv)
library(cmdstanr)

cat("=== QUICK VALIDATION TEST ===\n")
cat("Loading data...\n")
dat <- load_latest_data()
dat <- apply_standard_transformations(dat, addSolarPos = TRUE)

# QUICK TEST: Use only 5000 observations
cat("Sampling 5000 observations for quick test...\n")
set.seed(42)
dat_model <- dat[!is.na(zenith) & !is.na(azimuth) & generation >= 0]
dat_model[is.na(generation), generation := 0]
dat_model <- dat_model[sample(.N, min(5000, .N))]

cat("Preparing basis functions...\n")
gam_basis <- gam(
  generation ~ te(azimuth, zenith, bs = c("cc", "tp"), k = c(8, 8)),
  data = dat_model,
  family = gaussian(),
  method = "REML"
)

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
model <- cmdstan_model("stan/solar_generation_model.stan", quiet = FALSE)

cat("\nFitting model (2 chains, 250 warmup, 250 sampling)...\n")
fit <- model$sample(
  data = stan_data,
  chains = 2,
  iter_warmup = 250,
  iter_sampling = 250,
  refresh = 50,
  seed = 42
)

cat("\n=== SUCCESS ===\n")
cat("Summary of key parameters:\n")
print(fit$summary(c("mu_loss", "sigma_loss")))

cat("\nModel compiles and samples correctly!\n")
cat("Ready to run full fit on 97k observations overnight.\n")
