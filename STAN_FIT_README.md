# Multi-Model Solar Generation Loss Estimation
## Overnight Fit + LOO Comparison

### Scripts Ready to Run

Three models will be fit simultaneously to all 97k observations with error handling:
1. **Exponential** - single parameter (simple, robust)
2. **Log-Normal** - two parameters (flexible, right-skewed)
3. **Gamma** - two parameters (shape + rate, intermediate complexity)

### Setup Before Running Overnight

```bash
# Disable sleep/suspend
sudo systemctl mask sleep.target suspend.target hibernate.target hibernation.target

# Or via UI: Settings → Power → turn off auto-sleep
```

### Run Steps

#### 1. Fit all three models (90-120 min)
```bash
Rscript fit_stan_models_full.R
```

Outputs:
- `stan_model_comparison.RDS` - all three fitted models
- `gam_Y0_model.RDS` - capacity upper envelope GAM
- `dat_model_with_Y0.RDS` - data with Y0 predictions

#### 2. Compare via LOO-CV (5-10 min)
```bash
Rscript loo_comparison.R
```

Outputs:
- `loo_comparison.csv` - side-by-side ELPD scores
- `loo_comparison.RDS` - R data object

### Next Steps After Overnight Run

1. **Review LOO results** to select best model
2. **Fix weekly report script** to use fitted Y0 model (not max Y0 across years)
3. **Regenerate weekly reports** with correct capacity estimates

### Model Details

- **Data:** Y0 (capacity upper envelope from GAM) and observed generation
- **Loss:** `loss = Y0 - generation` (always ≥ 0)
- **Constraint:** Pre-enforced in R via `pmax(Y0_pred, generation)`
- **Chains:** 4 chains, 500 warmup + 500 sampling
- **Diagnostics:** Rhat, ESS, Pareto k included in LOO output

### Error Handling

If one model fails to fit:
- Script continues with others
- Results stored separately
- Summary shows which models succeeded

You can safely leave this running overnight!
