#!/usr/bin/env Rscript
# AUTONOMOUS FITTING SCRIPT: AOI + Beta Efficiency Model
# Runs subsample validation, then full fit if successful
# Saves results and logs; no user interaction required

library(data.table)
library(cmdstanr)

start_time_script <- Sys.time()

cat("================================================\n")
cat("  AOI + BETA EFFICIENCY - FULL PIPELINE\n")
cat("  Started:", format(start_time_script, "%Y-%m-%d %H:%M:%S"), "\n")
cat("================================================\n\n")

# ============================================================================
# STAGE 1: DATA PREPARATION
# ============================================================================

cat("STAGE 1: Data Preparation\n")
cat("------------------------\n")

if (!exists("dat_model")) {
  cat("ERROR: dat_model not found in environment.\n")
  cat("Please run data preparation first (apply_standard_transformations with addSolarPos=TRUE)\n")
  quit(save = "no", status = 1)
}

if (!("angle_of_incidence" %in% names(dat_model))) {
  cat("ERROR: angle_of_incidence not in dat_model.\n")
  quit(save = "no", status = 1)
}

cat("  Total observations:", nrow(dat_model), "\n")
cat("  Date range:", min(dat_model$dateForm), "to", max(dat_model$dateForm), "\n")
cat("  Generation range:", range(dat_model$generation), "kWh/hr\n")
cat("  AOI range:", range(dat_model$angle_of_incidence, na.rm = TRUE), "degrees\n\n")

# ============================================================================
# STAGE 2: SUBSAMPLE VALIDATION (5k obs)
# ============================================================================

cat("STAGE 2: Subsample Validation (5,000 observations)\n")
cat("---------------------------------------------------\n")

set.seed(42)
N_subsample <- min(5000, nrow(dat_model))
idx_subsample <- sample(1:nrow(dat_model), size = N_subsample, replace = FALSE)
dat_subsample <- dat_model[idx_subsample]

stan_data_subsample <- list(
  N = nrow(dat_subsample),
  aoi_deg = dat_subsample$angle_of_incidence,
  generation = dat_subsample$generation
)

cat("Compiling Stan model...\n")
tryCatch({
  model <- cmdstan_model("stan/solar_generation_aoi_beta.stan", quiet = TRUE)
  cat("  ✓ Compilation successful\n\n")
}, error = function(e) {
  cat("  ✗ COMPILATION FAILED:\n", e$message, "\n")
  quit(save = "no", status = 1)
})

cat("Fitting subsample (2 chains × 500 warmup + 500 sampling)...\n")
subsample_start <- Sys.time()

tryCatch({
  fit_subsample <- model$sample(
    data = stan_data_subsample,
    chains = 2,
    iter_warmup = 500,
    iter_sampling = 500,
    adapt_delta = 0.8,
    max_treedepth = 10,
    seed = 123,
    refresh = 50,
    show_messages = FALSE
  )
  
  subsample_elapsed <- difftime(Sys.time(), subsample_start, units = "mins")
  cat("  ✓ Subsample fit completed in", round(subsample_elapsed, 2), "minutes\n\n")
  
  # Diagnostics
  diag_subsample <- fit_subsample$diagnostic_summary()
  n_div_subsample <- sum(diag_subsample$num_divergent)
  
  cat("  Diagnostics:\n")
  cat("    Divergences:", n_div_subsample, "\n")
  cat("    Max treedepth exceeded:", sum(diag_subsample$num_max_treedepth), "\n")
  cat("    Low E-BFMI:", sum(diag_subsample$num_low_ebfmi), "\n")
  
  # Summary of key params
  summ_subsample <- fit_subsample$summary(c("c0_base", "c1", "c2", "alpha", "beta_param"))
  cat("\n  Parameter summary (subsample):\n")
  print(summ_subsample[, c("variable", "mean", "sd", "rhat")])
  
  max_rhat <- max(summ_subsample$rhat, na.rm = TRUE)
  
  if (n_div_subsample > 5 | max_rhat > 1.05) {
    cat("\n  ⚠ WARNING: Suboptimal diagnostics, proceeding cautiously.\n\n")
  } else {
    cat("\n  ✓ Subsample diagnostics good. Proceeding to full fit.\n\n")
  }
  
}, error = function(e) {
  cat("  ✗ SUBSAMPLE FIT FAILED:\n", e$message, "\n\n")
  quit(save = "no", status = 1)
})

# ============================================================================
# STAGE 3: FULL DATA FIT (larger sample, to avoid disk issues)
# ============================================================================

cat("STAGE 3: Full Data Fit\n")
cat("---------------------\n")

# Use 20k observations (good compromise between full data and disk usage)
N_full <- min(20000, nrow(dat_model))
if (N_full < nrow(dat_model)) {
  idx_full <- sample(1:nrow(dat_model), size = N_full, replace = FALSE)
  dat_full <- dat_model[idx_full]
  cat("Sampling", N_full, "of", nrow(dat_model), "total observations\n")
} else {
  dat_full <- dat_model
  cat("Using all", nrow(dat_full), "observations\n")
}

stan_data_full <- list(
  N = nrow(dat_full),
  aoi_deg = dat_full$angle_of_incidence,
  generation = dat_full$generation
)

cat("Fitting (4 chains × 500 warmup + 1000 sampling)...\n")
full_start <- Sys.time()

tryCatch({
  fit_full <- model$sample(
    data = stan_data_full,
    chains = 4,
    iter_warmup = 500,
    iter_sampling = 1000,
    adapt_delta = 0.85,
    max_treedepth = 10,
    seed = 456,
    refresh = 100,
    show_messages = FALSE
  )
  
  full_elapsed <- difftime(Sys.time(), full_start, units = "mins")
  cat("  ✓ Full fit completed in", round(full_elapsed, 2), "minutes\n\n")
  
  # Diagnostics
  diag_full <- fit_full$diagnostic_summary()
  n_div_full <- sum(diag_full$num_divergent)
  
  cat("  Diagnostics:\n")
  cat("    Divergences:", n_div_full, "\n")
  cat("    Max treedepth exceeded:", sum(diag_full$num_max_treedepth), "\n")
  cat("    Low E-BFMI:", sum(diag_full$num_low_ebfmi), "\n")
  
  # Summary of key params
  summ_full <- fit_full$summary(c("c0_base", "c1", "c2", "alpha", "beta_param"))
  cat("\n  Parameter summary (full data):\n")
  print(summ_full[, c("variable", "mean", "sd", "rhat", "ess_bulk")])
  
  # Save fit object
  cat("\nSaving fit object...\n")
  fit_full$save_object("fit_aoi_beta_full.rds")
  cat("  ✓ Saved to fit_aoi_beta_full.rds\n")
  
  # Save summary
  summ_table <- as.data.table(summ_full)
  fwrite(summ_table, "fit_aoi_beta_summary.csv")
  cat("  ✓ Saved summary to fit_aoi_beta_summary.csv\n\n")
  
  assign("fit_full", fit_full, envir = .GlobalEnv)
  
}, error = function(e) {
  cat("  ✗ FULL FIT FAILED:\n", e$message, "\n\n")
  quit(save = "no", status = 1)
})

# ============================================================================
# SUMMARY
# ============================================================================

cat("SUMMARY\n")
cat("=======\n")
total_elapsed <- difftime(Sys.time(), start_time_script, units = "mins")
cat("Total runtime:", round(total_elapsed, 2), "minutes\n")
cat("Subsample (5k):", round(subsample_elapsed, 2), "min\n")
cat("Full fit (", N_full, "):", round(full_elapsed, 2), "min\n\n", sep = "")

cat("NEXT STEPS:\n")
cat("-----------\n")
cat("1. Review fit_aoi_beta_summary.csv for parameter estimates\n")
cat("2. Verify cos(AOI) term fixes morning Y0 artifact\n")
cat("3. Use fit_full for downstream analysis\n\n")

cat("Completed:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("================================================\n")
