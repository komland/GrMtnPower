#!/usr/bin/env Rscript
# Summarize and visualize Fourier joint model results

library(cmdstanr)
library(data.table)
library(lattice)

setwd(".")

cat("================================================\n")
cat("  FOURIER MODEL SUMMARY & VISUALIZATION\n")
cat("================================================\n\n")

# Load fit
cat("Loading fit object...\n")
fit <- readRDS("fit_fourier_joint.RDS")
stan_data <- readRDS("stan_data_fourier.RDS")

# Extract posteriors
cat("Extracting posterior draws...\n")
draws <- fit$draws()

# Summary of polynomial coefficients (zenith effect)
cat("\n================================================\n")
cat("  ZENITH MODULATION (Polynomial)\n")
cat("================================================\n\n")
cat("Y0 ~ exp(c0 + c1·zen + c2·zen²)\n\n")

poly_summary <- fit$summary(c("c0", "c1", "c2"))
print(poly_summary[, c("variable", "mean", "median", "sd", "q5", "q95")])

cat("\nInterpretation:\n")
c0_mean <- poly_summary$mean[1]
c1_mean <- poly_summary$mean[2]
c2_mean <- poly_summary$mean[3]

cat("  At zenith = 0° (sun directly overhead):\n")
cat("    Y0 ~ exp(", round(c0_mean, 3), ") =", round(exp(c0_mean), 3), "kWh\n")

cat("  At zenith = 50° (mid-height):\n")
zen_50 <- 50 / 100
log_Y0_50 <- c0_mean + c1_mean * zen_50 + c2_mean * zen_50^2
cat("    Y0 ~ exp(", round(log_Y0_50, 3), ") =", round(exp(log_Y0_50), 3), "kWh\n")

cat("  At zenith = 100° (near horizon):\n")
zen_100 <- 1.0
log_Y0_100 <- c0_mean + c1_mean * zen_100 + c2_mean * zen_100^2
cat("    Y0 ~ exp(", round(log_Y0_100, 3), ") =", round(exp(log_Y0_100), 3), "kWh\n")

# Fourier coefficients
cat("\n================================================\n")
cat("  AZIMUTH MODULATION (Fourier Series)\n")
cat("================================================\n\n")
cat("Y0 multiplied by: Σ_k (a_k cos(k·az) + b_k sin(k·az))\n\n")

fourier_summary <- fit$summary(c("a_fourier", "b_fourier"))
print(fourier_summary[, c("variable", "mean", "sd", "q5", "q95")])

cat("\nFourier power spectrum (which harmonics dominate):\n")
for (k in 1:stan_data$K_fourier) {
  a_k <- fourier_summary$mean[k]
  b_k <- fourier_summary$mean[k + stan_data$K_fourier]
  amplitude <- sqrt(a_k^2 + b_k^2)
  cat(sprintf("  Harmonic %d: amplitude = %.3f\n", k, amplitude))
}

# Loss distribution
cat("\n================================================\n")
cat("  LOSS DISTRIBUTION (Exponential)\n")
cat("================================================\n\n")

loss_summary <- fit$summary("lambda")
print(loss_summary[, c("variable", "mean", "median", "sd", "q5", "q95")])

lambda_mean <- loss_summary$mean
mean_loss_hours <- 1 / lambda_mean

cat("\n  λ (rate) =", round(lambda_mean, 4), "\n")
cat("  Mean loss = 1/λ =", round(mean_loss_hours, 4), "kWh/hour\n")

# Overall diagnostics
cat("\n================================================\n")
cat("  CONVERGENCE DIAGNOSTICS\n")
cat("================================================\n\n")

all_params <- fit$summary()
cat("All parameters:\n")
cat("  Max Rhat:", round(max(all_params$rhat, na.rm = TRUE), 4), "\n")
cat("  Min ESS_bulk:", round(min(all_params$ess_bulk, na.rm = TRUE), 0), "\n")
cat("  Mean ESS_tail:", round(mean(all_params$ess_tail, na.rm = TRUE), 0), "\n")

# Predict Y0 surface for visualization
cat("\n================================================\n")
cat("  GENERATING PREDICTION GRID\n")
cat("================================================\n\n")

# Create grid
az_seq <- seq(0, 360, by = 30)
zen_seq <- seq(0, 100, by = 10)
pred_grid <- expand.grid(azimuth = az_seq, zenith = zen_seq)
pred_grid <- as.data.table(pred_grid)

# Compute Y0 on grid using posterior mean
az_rad <- pred_grid$azimuth * pi() / 180
zen_norm <- pred_grid$zenith / 100
zen2 <- zen_norm^2

Y0_log_grid <- rep(c0_mean, nrow(pred_grid)) + c1_mean * zen_norm + c2_mean * zen2

for (k in 1:stan_data$K_fourier) {
  a_k <- fourier_summary$mean[k]
  b_k <- fourier_summary$mean[k + stan_data$K_fourier]
  Y0_log_grid <- Y0_log_grid + a_k * cos(k * az_rad) + b_k * sin(k * az_rad)
}

pred_grid[, Y0_pred := exp(Y0_log_grid)]

cat("Prediction grid:\n")
cat("  Azimuth range:", range(pred_grid$azimuth), "\n")
cat("  Zenith range:", range(pred_grid$zenith), "\n")
cat("  Y0 range:", round(range(pred_grid$Y0_pred), 3), "\n")

# Create contour plot
cat("\nGenerating contour plot...\n")
p <- levelplot(Y0_pred ~ azimuth * zenith, pred_grid,
              main = "Posterior Mean Peak Performance Y0(azimuth, zenith)",
              xlab = "Azimuth (degrees)",
              ylab = "Zenith (degrees)",
              col.regions = heat.colors(100),
              contour = TRUE)

pdf("Y0_surface_fourier.pdf", width = 10, height = 6)
print(p)
dev.off()
cat("  Saved to Y0_surface_fourier.pdf\n")

# Save prediction grid
saveRDS(pred_grid, "Y0_prediction_grid.RDS")

cat("\n================================================\n")
cat("  COMPLETE\n")
cat("================================================\n\n")
cat("Next: Inspect Y0_surface_fourier.pdf and use fit_fourier_joint.RDS for further analysis\n")
