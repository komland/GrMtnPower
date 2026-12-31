#!/usr/bin/env Rscript
# Quick validation: joint AOI + Beta efficiency model
# Test on 5k subsample, 2 chains x 1000 iter
# Target: 5-10 min runtime, check for divergences and reasonable posteriors

library(data.table)
library(cmdstanr)

cat("================================================\n")
cat("  AOI + BETA EFFICIENCY - QUICK VALIDATION\n")
cat("================================================\n\n")

# Use current dat_model (52,854 rows with generation > 0)
if (!exists("dat_model")) {
  stop("dat_model not found. Run data preparation first.")
}

cat("Available columns:", names(dat_model), "\n")
if (!("angle_of_incidence" %in% names(dat_model))) {
  stop("angle_of_incidence column missing from dat_model")
}

# Subsample for quick test
set.seed(42)
N_subsample <- 5000
idx <- sample(1:nrow(dat_model), size = min(N_subsample, nrow(dat_model)), replace = FALSE)
dat_test <- dat_model[idx]

cat("Subsample size:", nrow(dat_test), "\n")
cat("Generation range:", range(dat_test$generation), "kWh/hr\n")
cat("AOI range:", range(dat_test$angle_of_incidence, na.rm = TRUE), "degrees\n")
cat("Missing AOI:", sum(is.na(dat_test$angle_of_incidence)), "\n\n")

# Remove rows with NA AOI
dat_test <- dat_test[!is.na(angle_of_incidence)]

# Prepare Stan data
stan_data <- list(
  N = nrow(dat_test),
  aoi = dat_test$angle_of_incidence,
  generation = dat_test$generation
)

cat("Stan data prepared:\n")
cat("  N =", stan_data$N, "\n")
cat("  AOI vector length:", length(stan_data$aoi), "\n")
cat("  Generation vector length:", length(stan_data$generation), "\n\n")

# Compile model
cat("Compiling Stan model...\n")
tryCatch({
  model <- cmdstan_model("stan/solar_generation_aoi_beta.stan")
  cat("  Compilation successful.\n\n")
}, error = function(e) {
  cat("ERROR during compilation:\n", e$message, "\n")
  stop("Failed to compile model")
})

# Fit with quick settings
cat("Fitting model (2 chains x 1000 iterations)...\n")
start_time <- Sys.time()

tryCatch({
  fit <- model$sample(
    data = stan_data,
    chains = 2,
    iter_warmup = 500,
    iter_sampling = 500,
    adapt_delta = 0.8,
    max_treedepth = 10,
    seed = 123,
    refresh = 100
  )
  
  end_time <- Sys.time()
  elapsed <- difftime(end_time, start_time, units = "mins")
  
  cat("\nFit completed in", round(elapsed, 2), "minutes.\n\n")
  
  # Diagnostics
  cat("DIAGNOSTICS:\n")
  print(fit$summary(c("c0", "c1", "c2", "alpha", "beta_param")))
  
  cat("\n")
  diagnostics <- fit$diagnostic_summary()
  cat("Divergences:", diagnostics$num_divergent, "\n")
  cat("Max treedepth exceeded:", diagnostics$num_max_treedepth, "\n")
  cat("Low E-BFMI chains:", diagnostics$num_low_ebfmi, "\n")
  
  # Save for inspection
  fit$save_object("fit_aoi_beta_subsample.rds")
  cat("\nFit object saved to fit_aoi_beta_subsample.rds\n")
  
  # Assign to environment for interactive exploration
  assign("fit_quick", fit, envir = .GlobalEnv)
  
}, error = function(e) {
  cat("ERROR during fitting:\n", e$message, "\n")
  cat("\nTroubleshooting:\n")
  cat("  - Check AOI values are in [0, 180]\n")
  cat("  - Check generation > 0\n")
  cat("  - Try higher adapt_delta if many divergences\n")
})

cat("\n================================================\n")
cat("Quick validation complete. Ready to review or scale to full data.\n")
