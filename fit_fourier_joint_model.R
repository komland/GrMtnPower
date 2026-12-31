#!/usr/bin/env Rscript
# Fit joint Fourier hierarchical model: Y0(az, zen) + exponential loss
# Single-stage Bayesian model: Y0 and lambda estimated simultaneously

source("R/utilities.r")
source("R/data-processing.r")

library(data.table)
library(lubridate)
library(cmdstanr)

cat("================================================\n")
cat("  FOURIER JOINT HIERARCHICAL MODEL\n")
cat("  Peak Performance + Exponential Loss (joint)\n")
cat("================================================\n\n")

# Load and prepare data
cat("Loading data...\n")
dat <- load_latest_data()
dat <- apply_standard_transformations(dat, addSolarPos = TRUE)

# Filter: generation non-missing, zenith <= 100 degrees
cat("Filtering to zenith <= 100 and non-missing generation...\n")
dat_model <- dat[zenith <= 100 & !is.na(generation) & generation >= 0]

cat("  Total observations:", nrow(dat_model), "\n")
cat("  Generation range:", round(min(dat_model$generation), 3), 
    "to", round(max(dat_model$generation), 3), "kWh\n")
cat("  Azimuth range:", round(min(dat_model$azimuth), 1), 
    "to", round(max(dat_model$azimuth), 1), "deg\n")
cat("  Zenith range:", round(min(dat_model$zenith), 1), 
    "to", round(max(dat_model$zenith), 1), "deg\n\n")

# Prepare data for Stan
K_fourier <- 5  # number of Fourier harmonics (can adjust)
stan_data <- list(
  N = nrow(dat_model),
  generation = dat_model$generation,
  azimuth = dat_model$azimuth,
  zenith = dat_model$zenith,
  K_fourier = K_fourier
)

cat("Stan data prepared:\n")
cat("  N =", stan_data$N, "\n")
cat("  K_fourier =", stan_data$K_fourier, "\n\n")

# Compile and fit
cat("Compiling Stan model...\n")
tryCatch({
  model <- cmdstan_model("stan/solar_generation_fourier_joint.stan", quiet = TRUE)
  cat("Compilation successful!\n\n")
}, error = function(e) {
  cat("Compilation failed:", conditionMessage(e), "\n")
  stop("Cannot proceed without successful compilation")
})

cat("Fitting model (4 chains, 500 warmup + 500 sampling)...\n")
cat("This will take 10-15 minutes...\n\n")

# Generate reasonable initial values to prevent negative loss at startup
init_fun <- function() {
  list(
    c0 = rnorm(1, 1, 0.3),           # log-scale, expect ~1 for 2.7 kWh baseline
    c1 = rnorm(1, -0.4, 0.2),        # negative slope with zenith
    c2 = rnorm(1, 0, 0.1),           # small quadratic term
    a_fourier = rnorm(K_fourier, 0, 0.2),   # small Fourier terms
    b_fourier = rnorm(K_fourier, 0, 0.2),
    lambda = rgamma(1, 2, 2)          # roughly mean=1
  )
}

tryCatch({
  fit <- model$sample(
    data = stan_data,
    chains = 4,
    iter_warmup = 500,
    iter_sampling = 500,
    refresh = 100,
    seed = 42,
    init = init_fun,              # use custom initialization
    max_treedepth = 10,
    adapt_delta = 0.95
  )
  
  cat("\n================================================\n")
  cat("  FITTING COMPLETE\n")
  cat("================================================\n\n")
  
  # Summary of key parameters
  cat("Parameter Estimates:\n\n")
  
  # Polynomial (zenith) effects
  cat("Polynomial (zenith modulation):\n")
  poly_summary <- fit$summary(c("c0", "c1", "c2"))
  print(poly_summary[, c("variable", "mean", "sd", "rhat", "ess_bulk")])
  
  cat("\n")
  
  # Fourier coefficients
  cat("Fourier coefficients (azimuth harmonics):\n")
  fourier_summary <- fit$summary(c("a_fourier", "b_fourier"))
  print(fourier_summary[, c("variable", "mean", "sd", "rhat")])
  
  cat("\n")
  
  # Loss parameter
  cat("Loss distribution:\n")
  loss_summary <- fit$summary("lambda")
  print(loss_summary[, c("variable", "mean", "sd", "rhat", "ess_bulk")])
  
  mean_loss <- 1 / loss_summary$mean
  cat("\nMean loss per hour:", round(mean_loss, 4), "kWh\n")
  
  # Diagnostics
  cat("\n================================================\n")
  cat("  DIAGNOSTICS\n")
  cat("================================================\n\n")
  
  all_params <- fit$summary()
  max_rhat <- max(all_params$rhat, na.rm = TRUE)
  min_ess <- min(all_params$ess_bulk, na.rm = TRUE)
  
  cat("Max Rhat:", round(max_rhat, 4), "(should be < 1.01)\n")
  cat("Min ESS_bulk:", round(min_ess, 0), "(should be > 400)\n")
  
  if (max_rhat < 1.01 && min_ess > 400) {
    cat("\n✓ Convergence diagnostics GOOD\n")
  } else {
    cat("\n⚠ Check convergence diagnostics\n")
  }
  
  # Save results
  cat("\n================================================\n")
  cat("  SAVING RESULTS\n")
  cat("================================================\n\n")
  
  saveRDS(fit, "fit_fourier_joint.RDS")
  saveRDS(stan_data, "stan_data_fourier.RDS")
  
  cat("Saved:\n")
  cat("  - fit_fourier_joint.RDS (complete fit object)\n")
  cat("  - stan_data_fourier.RDS (data used for fitting)\n")
  cat("  - stan/solar_generation_fourier_joint.stan (model definition)\n\n")
  
  cat("Next: Run summarize_fourier_model.R to extract and visualize results\n")
  
}, error = function(e) {
  cat("Fitting failed:", conditionMessage(e), "\n")
  stop("Model fitting unsuccessful")
})
