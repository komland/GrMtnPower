# Fourier Joint Hierarchical Model
## Solar Peak Performance + Exponential Loss (joint Bayesian inference)

### Model Structure

**Two-level joint model** fit entirely in Stan:

```
Level 1 (Peak Performance):
  Y0(az, zen) = exp(c0 + c1·zen_norm + c2·zen_norm²
                     + Σ_k (a_k cos(k·az) + b_k sin(k·az)))

  where:
    - zen_norm = zenith / 100 (normalized to [0,1])
    - Fourier series on azimuth (periodic, captures directional preference)
    - Polynomial on zenith (sun angle effect on capacity)
    - exp() ensures Y0 > 0

Level 2 (Loss Distribution):
  observed_generation[i] = Y0[i] - epsilon[i]
  epsilon[i] ~ exponential(lambda)
  
  where:
    - lambda is the rate parameter
    - mean loss = 1/lambda (kWh/hour)
```

### Why This Design

1. **Fourier on azimuth:** Respects circularity (0° ≈ 360°), natural for periodic functions
2. **Polynomial on zenith:** Sun height has clear monotonic effect on potential generation
3. **Joint inference:** Stan estimates all parameters (c0, c1, c2, a_k, b_k, lambda) simultaneously
   - Uncertainty in Y0 propagates to loss estimates
   - Both levels inform each other
4. **Smoothness via priors:** `a_k ~ N(0, sigma_fourier)` penalizes high frequencies automatically
5. **True hierarchical model:** Unlike the two-stage approach, this is proper Bayesian

### Files

**Model:**
- `stan/solar_generation_fourier_joint.stan` — Model definition

**Fitting:**
- `fit_fourier_joint_model.R` — Compile and fit (runs ~12 minutes)

**Analysis:**
- `summarize_fourier_model.R` — Extract posteriors, visualize Y0 surface

**Output files** (after fitting):
- `fit_fourier_joint.RDS` — Complete fit object
- `stan_data_fourier.RDS` — Data used for fitting
- `Y0_prediction_grid.RDS` — Predicted Y0 on az×zen grid
- `Y0_surface_fourier.pdf` — Contour plot of Y0 surface

### Quick Start

```bash
# 1. Compile and fit (takes ~12 minutes)
Rscript fit_fourier_joint_model.R

# 2. Summarize results and generate plots
Rscript summarize_fourier_model.R

# 3. Inspect outputs
# - Console: posterior summaries, diagnostics
# - Y0_surface_fourier.pdf: 2D visualization of peak performance
```

### Expected Results

**Parameters to estimate:**
- `c0, c1, c2` — polynomial coefficients (zenith effect)
- `a_fourier[1..5], b_fourier[1..5]` — Fourier amplitudes (azimuth preference)
- `lambda` — exponential loss rate

**Diagnostics:**
- Rhat < 1.01 (good convergence)
- ESS_bulk > 400 (sufficient effective sample size)
- No divergent transitions

**Interpretation:**
- Positive c1, c2 → generation decreases with higher zenith (farther sun)
- Harmonic amplitudes show how strongly azimuth modulates Y0
- lambda ≈ 1.0 → mean loss ≈ 1 kWh/hour (order of magnitude)

### Next Steps

1. **Review diagnostics** — Check convergence and effective sample sizes
2. **Extract posterior predictive** — Use Y0_pred for weekly reports
3. **Model comparison** — Later: compare with exponential-only model via LOO-CV
4. **Sensitivity:** Adjust K_fourier, sigma_fourier, sigma_poly if needed
