#!/bin/bash
# OVERNIGHT EXECUTION GUIDE - Solar Generation Loss Model

cd /home/anyone/Documents/GrMtnPower

echo "================================================"
echo "  SOLAR GENERATION MODEL - OVERNIGHT FIT"
echo "================================================"
echo ""
echo "Starting at: $(date)"
echo ""

# Step 1: Disable sleep
echo "Step 1: Disabling power-saving (you will be prompted for password)..."
sudo systemctl mask sleep.target suspend.target hibernate.target hibernation.target 2>/dev/null || {
  echo "⚠ Could not disable sleep (sudo may not be available)"
  echo "  Please manually disable sleep in System Settings → Power"
}

echo ""
echo "Step 2: Fitting three loss models (Exponential, Log-Normal, Gamma)"
echo "        This will take 90-120 minutes..."
echo ""

# Run the full fit
Rscript fit_stan_models_full.R

fit_exit_code=$?
if [ $fit_exit_code -eq 0 ]; then
  echo ""
  echo "✓ Model fitting completed successfully!"
  echo ""
  echo "Step 3: Running LOO-CV comparison (5-10 min)..."
  Rscript loo_comparison.R
  
  loo_exit_code=$?
  if [ $loo_exit_code -eq 0 ]; then
    echo ""
    echo "✓ LOO comparison complete!"
    echo ""
    echo "================================================"
    echo "  RESULTS SAVED"
    echo "================================================"
    echo ""
    echo "Files generated:"
    echo "  - stan_model_comparison.RDS"
    echo "  - gam_Y0_model.RDS"
    echo "  - dat_model_with_Y0.RDS"
    echo "  - loo_comparison.csv (← MODEL RANKINGS)"
    echo "  - loo_comparison.RDS"
    echo ""
    echo "Next: Review loo_comparison.csv to select best model"
    echo "Then: Update weekly report scripts to use fitted Y0"
  else
    echo "✗ LOO comparison failed with code $loo_exit_code"
  fi
else
  echo ""
  echo "✗ Model fitting failed with code $fit_exit_code"
  echo "   Check the output above for error details"
fi

echo ""
echo "Finished at: $(date)"
echo ""

# Step 4: Re-enable sleep
echo "Step 4: Re-enabling power-saving..."
sudo systemctl unmask sleep.target suspend.target hibernate.target hibernation.target 2>/dev/null || true

echo ""
echo "================================================"
echo "  EXECUTION COMPLETE"
echo "================================================"
