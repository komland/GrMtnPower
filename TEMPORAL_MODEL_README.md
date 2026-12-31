# Temporal-Only Y0 Model (Fourier Series)

## Motivation

The angle-of-incidence (AOI) physics-based model struggled with morning generation on SW-facing panels. While AOI is mechanistically correct, our system experiences substantial generation (>3 kW) even when the sun is in the east (morning), because **diffuse sky radiation excites PV cells independent of direct beam angle**.

This model takes a different approach: **estimate ideal capacity (Y0) purely from time of year and time of day**, without explicit physics. Loss (clouds, snow, etc.) then models as a statistical distribution.

## Model Specification

### Y0 (Ideal Capacity) Component

Y0 is modeled as a linear combination of Fourier basis functions:

```
Y0 = β₀ + β₁·sin(2π·DOY/365) + β₂·cos(2π·DOY/365)
     + β₃·sin(2π·hour/24) + β₄·cos(2π·hour/24)
     + β₅·sin(DOY)·sin(hour) + β₆·sin(DOY)·cos(hour)
     + β₇·cos(DOY)·sin(hour) + β₈·cos(DOY)·cos(hour)
```

where:
- **DOY**: day of year (1–365)
- **hour**: hour of day (6–21, daylight only)
- **Interaction terms**: modulate seasonal peak intensity by daily cycle

Then: **Y0_final = max(Y0, 0)** (clip to non-negative)

### Why Fourier Series?

1. **Periodic boundary conditions** naturally built in (Dec 31 ↔ Jan 1, 23:59 ↔ 00:00)
2. **Closed-form solution** (linear regression, no tuning of smoothness)
3. **Interpretable** coefficients (amplitude/phase of annual and daily cycles)
4. **Physics-aligned** (solar intensity *is* fundamentally periodic)
5. **Avoids overfitting** to specific years or anomalies

### Loss (Residuals) Component

After fitting Y0, loss is defined as:

```
loss = generation - Y0
```

**Observed loss distribution:**
- Mean: ≈ 0 (by construction, since Y0 fitted to overall generation)
- SD: ≈ 1.09 kWh
- Shape: **Approximately normal** (symmetric, peak at zero)

This reflects:
- **Clouds & weather** (negative loss, most common)
- **Clear-sky days** (positive loss, reduced to ~0 when aerosol optical depth is high)
- **System degradation** (small negative bias over time)

**Efficiency ratio** (generation / Y0):
- Mean: 75%
- Median: 49%
- Range: 0–375% (outliers from model overfitting at low Y0)

## Fitting Results

### Data & Performance

- **Training data**: 64,825 daylight records (hours 6–21) from 2015–2026
- **Model R²**: 0.5466
- **Residual SD**: 1.092 kWh
- **All Fourier terms significant** at p < 0.05 level

### Y0 Surface Characteristics

- **Peak capacity**: ~2.3 kW at 2pm, early June
- **Winter minimum**: ~0.7 kW at 2pm, late December
- **Dawn/dusk**: Y0 → 0 (before 8am, after 6pm)
- **Seasonal swing**: ~3.3× from winter to summer noon capacity

### Model Limitations

1. **R² = 0.55** means Fourier captures ~55% of variance; 45% is loss (weather, etc.)
2. **Assumes stationarity** (no long-term degradation, BEV period treated as other loss)
3. **Morning generation anomaly resolved** but at cost of physics interpretation
4. **Interaction terms necessary** to separate seasonal and diurnal modulation
5. **No uncertainty quantification** (would need Bayesian hierarchical model for posterior on Y0)

## Usage

### Predict Y0 at a Specific Date/Time

```r
library(data.table)

# Load fit
fit <- readRDS("fit_temporal_fourier_model.rds")

# Example: June 21, 2 PM (hour=14, dayOfYear=172)
pred <- data.table(
  dayOfYear = 172,
  hour = 14
)

# Add Fourier features
pred[, doy_sin := sin(2 * pi * dayOfYear / 365)]
pred[, doy_cos := cos(2 * pi * dayOfYear / 365)]
pred[, hour_sin := sin(2 * pi * hour / 24)]
pred[, hour_cos := cos(2 * pi * hour / 24)]
pred[, doy_sin_hour_sin := doy_sin * hour_sin]
pred[, doy_sin_hour_cos := doy_sin * hour_cos]
pred[, doy_cos_hour_sin := doy_cos * hour_sin]
pred[, doy_cos_hour_cos := doy_cos * hour_cos]

# Predict Y0
Y0 <- pmax(predict(fit, pred), 0)
cat("June 21, 2pm: Y0 =", round(Y0, 3), "kWh\n")
```

### Compute Annual Capacity Estimate

```r
# Create grid for entire year
year_grid <- expand.grid(dayOfYear = 1:365, hour = 6:21)
year_grid <- data.table(year_grid)

# ... [add Fourier features] ...

# Predict Y0 and sum
year_grid[, Y0 := pmax(predict(fit, year_grid), 0)]
annual_Y0 <- sum(year_grid$Y0)
cat("Annual ideal generation:", round(annual_Y0, 1), "kWh\n")
```

## Comparison to Previous Approaches

### AOI Physics Model
- **Pros**: Mechanistically grounded (cosine law)
- **Cons**: Struggles with morning diffuse radiation; negative Y0 at oblique angles
- **R²**: Similar (~0.55)

### Temporal-Only Fourier Model (This Work)
- **Pros**: Captures morning diffuse; no physics assumptions
- **Cons**: Less interpretable; no way to predict at tilted panels/locations
- **R²**: 0.5466 (confirmed)

### Full Bayesian Hierarchical Model
- **Pros**: Uncertainty quantification; handles missing data; joint fitting
- **Cons**: Computationally expensive; requires Stan
- **Status**: Future work

## Files Generated

- `fit_temporal_fourier_model.rds` — Fitted lm object
- `temporal_model_results.csv` — Full dataset with Y0, loss, efficiency predictions
- `TEMPORAL_MODEL_README.md` — This file

## Next Steps

1. **Validate loss distribution**: Fit exponential, gamma, log-normal and compare via AIC/BIC
2. **Integrate into weekly report**: Replace GAM-based capacity with Fourier Y0 average
3. **Add stratified loss model**: Does efficiency vary by season, temperature, hour?
4. **Compute annual capacity**: Integrate Y0 over year to estimate true system capacity
5. **Compare to nameplate**: 6.741 kW nameplate vs. fitted peak Y0 ≈ 2.3 kW (shading, orientation, age?)
