#!/usr/bin/env Rscript
# Compare fitted models using Leave-One-Out Cross-Validation (LOO-CV)

library(cmdstanr)
library(loo)
library(data.table)

cat("================================================\n")
cat("  MODEL COMPARISON VIA LOO-CV\n")
cat("================================================\n\n")

# Load results
cat("Loading model fits...\n")
results <- readRDS("stan_model_comparison.RDS")

comparison_table <- data.table()

# Extract LOO for each model
for (model_name in names(results)) {
  cat("\nComputing LOO for", model_name, "...\n")
  
  fit <- results[[model_name]]$fit
  
  tryCatch({
    # Extract log-likelihood from generated quantities
    # Note: Stan automatically computes log-likelihood in the generated quantities block
    log_lik <- fit$draws("log_lik", format = "matrix")
    
    # Compute LOO
    loo_obj <- loo(log_lik)
    
    comparison_table <- rbind(comparison_table, data.table(
      model = model_name,
      elpd_loo = loo_obj$estimates["elpd_loo", "Estimate"],
      se_elpd_loo = loo_obj$estimates["elpd_loo", "SE"],
      looic = -2 * loo_obj$estimates["elpd_loo", "Estimate"],
      pareto_k_diagnostic = max(loo_obj$diagnostics$pareto_k)
    ))
    
    cat("  ELPD LOO:", round(loo_obj$estimates["elpd_loo", "Estimate"], 2),
        "SE:", round(loo_obj$estimates["elpd_loo", "SE"], 2), "\n")
    
  }, error = function(e) {
    cat("  ERROR computing LOO:", conditionMessage(e), "\n")
  })
}

# Sort by ELPD (higher is better)
setorder(comparison_table, -elpd_loo)

cat("\n================================================\n")
cat("  LOO-CV COMPARISON (SORTED BY ELPD)\n")
cat("================================================\n\n")
print(comparison_table)

cat("\n\nRECOMMENDATION: Use model '", comparison_table$model[1], "'\n")
cat("(Highest ELPD indicates best expected predictive accuracy)\n")

# Save comparison
saveRDS(comparison_table, "loo_comparison.RDS")
write.csv(comparison_table, "loo_comparison.csv", row.names = FALSE)

cat("\nSaved LOO comparison to loo_comparison.csv\n")
