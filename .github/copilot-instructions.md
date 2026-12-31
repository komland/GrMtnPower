# Copilot Instructions for GrMtnPower

GrMtnPower is an R-based project that retrieves, processes, visualizes, and models residential solar generation and grid consumption data from Green Mountain Power's API. It includes automated workflows for weekly data updates and analysis.

## Quick Start

### Environment Setup

The project uses `renv` for reproducible dependency management:

```r
renv::restore()      # Restore packages listed in renv.lock
renv::status()       # Check if environment is in sync
```

**R version:** 4.5.2 or later (specified in renv.lock)

**Credentials:** Create a `credentials.txt` file in the project root (git-ignored):
```
GMPaccount: <account-number>
apiKeyId: <api-key-id>
apiKeySecret: <api-secret>
```

### Core Workflows

| Workflow | Command | Purpose |
|----------|---------|---------|
| Update data from API | `source("update-main.r")` | Fetch latest hourly data, merge, validate, save checkpoint |
| View visualizations | `source("visualize-main.r")` | Generate standard plots (daily/weekly aggregations, past year) |
| Analyze solar model | `source("analyze-solar.r")` | Fit GAM models, compute statistics, generate diagnostics |

### Key Data File

**`data/power_data.RDS`** (canonical, always current)
- Format: `data.table` with ~8 columns
- Columns: `date`, `dateTime`, `dateForm`, `consumedFromGrid`, `generation`, `returnedGeneration`, plus derived columns (`consumedGeneration`, `totalConsumed`, `solarYear`, `bev`, `temperature`)
- Timestamped backups: `data/power_data_YYYYMMDD.RDS` (kept by GitHub Actions; see cleanup policy below)

---

## High-Level Architecture

### Module Organization (`R/`)

#### `utilities.r` — Data I/O & Validation
- **Load/Save:** `load_latest_data()`, `save_data_checkpoint()`
- **Validation:** `validate_column_agreement()`, `verify_consumed_consistency()` (checks `consumed == consumedTotal`)
- **Parsing:** `parse_gmp_datetime()` (ISO 8601 → POSIXct in America/New_York timezone)
- Core functions used by all workflows

#### `data-processing.r` — Transformations
- **Datetime:** `add_datetime_columns()`, `add_solar_year()` (solar calendar: Nov–Oct)
- **Flags:** `add_bev_flag()` (battery system active 2016-06 to 2019-05)
- **Derived:** `add_consumption_derived()` (computes `consumedGeneration`, `totalConsumed`)
- **Aggregation:** `aggregate_daily()`, `aggregate_weekly()`, `get_last_n_days()`
- **Batch:** `apply_standard_transformations()` (runs all transforms in sequence; optional `addSolarPos = TRUE`)

#### `data-retrieval.r` — API Integration
- **Fetch:** `retrieve_new_data()` (calls low-level API client)
- **Merge:** `merge_and_validate()` (integrates new data with existing, checks for data loss)
- **Pipeline:** `update_power_data()` (orchestrates load → fetch → merge → validate → save)

#### `get-gmp-data.r` — Low-Level API
- **HTTP:** `buildAndGet()` (constructs GMP API request and fetches hourly data; authentication handled internally)
- Rarely called directly; used by `data-retrieval.r`

#### `visualizations.r` — Plots
- **Setup:** `setup_gmp_colors()` (colorblind-safe lattice palette)
- **Standard:** `plot_daily_summary()`, `plot_last_n_days()`, `plot_past_year()`, `plot_monthly_by_year()`, `plot_weekly_by_year()`
- **Derived:** `plot_annual_consumption_ratio()`, `plot_solar_position_generation()`, `plot_generation_by_hour()`

#### `modeling.r` — GAM Models & Statistics
- **Fits:** `fit_solar_generation_model()` (GAM: generation ~ s(azimuth, zenith)), `fit_temporal_generation_model()` (GAM: generation ~ s(hour, day))
- **Stats:** `solar_position_statistics()`, `generation_by_hour_statistics()`, `generation_by_season_statistics()`
- **Predict:** `predict_solar_generation_grid()` (prediction surface for plotting)
- **Report:** `model_summary_report()` (formatted diagnostics)

#### `prepare_stan_data.r` — Advanced Modeling
- Prepares data structures for Bayesian inference with Stan
- Encodes categorical variables, normalizes continuous predictors

### Execution Scripts (Repository Root)

| Script | Purpose | Output |
|--------|---------|--------|
| `update-main.r` | Retrieve new data, merge, validate, save | Updated `data/power_data.RDS` + timestamped backup |
| `visualize-main.r` | Generate standard plots | PNG files (may be in plots/ directory) |
| `analyze-solar.r` | Fit solar models, compute statistics | Model objects in environment; optional reports |
| `dataRetrievalShell.r` | Legacy bulk backfill | Historical data retrieval for setup |

### GitHub Actions Automation

**Workflow file:** `.github/workflows/update-data.yml`

**Schedule:** Every Monday 6:00 AM UTC (1 AM EST / 2 AM EDT)

**Jobs:**
1. **update-data** — Runs `update-main.r`, cleans up old backups, commits to repo
   - Keeps: canonical file (always) + 8 most recent weekly backups + 1 backup per calendar year
   - Requires secrets: `GMP_ACCOUNT`, `GMP_KEY_ID`, `GMP_KEY_SECRET`
   
2. **generate-weekly-report** — Runs reporting scripts (if scripts exist), commits reports
   - Scripts: `scripts/generate_weekly_data.R`, `scripts/publish_weekly_report.R`
   - Keeps: 1 report per week (weeks 2–51 only; boundary weeks 1, 52, 53 are cleaned up)

**Manual trigger:** Use GitHub Actions tab → "Run workflow" button

---

## Key Conventions

### Code Style & Organization

- **Language:** R; files use `.r` extension (lowercase)
- **Indentation:** 2 spaces (RStudio default; set in `.Rproj`)
- **Comments:** Module headers and function documentation use roxygen-style `#'` for public functions; inline comments rare
- **Dependencies:** Always via `library()` at top of module files; managed by `renv`

### Data Processing Pipeline

1. **Load** via `load_latest_data()` (tries canonical file first, falls back to timestamped backups)
2. **Fetch new** via `retrieve_new_data()` (GMP API with credentials from `credentials.txt`)
3. **Merge** via `merge_and_validate()` (checks for duplication, data loss, structural consistency)
4. **Transform** via `apply_standard_transformations()` (adds datetime, flags, derived columns)
5. **Save** via `save_data_checkpoint()` (creates canonical + timestamped backup)

### Datetime Handling

- **Timezone:** Always `America/New_York` (local to system location; DST applied)
- **DST transitions:**
  - Spring forward (2 AM → 3 AM): 23 records in that day
  - Fall back (2 AM repeated): Not currently captured (GMP API may not populate the duplicate hour)
- **Parsing:** Use `parse_gmp_datetime()` for ISO 8601 strings from API → POSIXct

### Data Quality

- **Validation checks:**
  - `consumed == consumedTotal` consistency (in `verify_consumed_consistency()`)
  - No incomplete records for today (filtered during merge)
  - No data loss during merge (checked in `merge_and_validate()`)
  - Safe to re-run data fetch on overlapping date ranges; duplicates are handled
- **Missing values:** Generation is NA before solar installation (2015-10-27); some periods may have NA temperature

### Solar Year Calendar

- **Definition:** November 1 through October 31 (aligns generation patterns; avoids splitting winter)
- **Column:** `solarYear` added by `add_solar_year()`
- **Usage:** Standard denominator for annual capacity, efficiency metrics

### Battery Electric Vehicle (BEV) System

- **Active period:** June 1, 2016 to May 31, 2019
- **Impact:** Only affects consumption analysis; generation modeling uses all data
- **Column:** `bev` boolean flag added by `add_bev_flag()`

### Model Specification

**Solar Potential Model** (see `model.md` for detailed theory):
- Assumes potential generation $Y$ = smooth function of solar position (azimuth, zenith)
- Actual generation = $(100\% - q) \times Y$ where $q$ is loss parameter (clouds, snow, degradation)
- Fitted via GAM; includes threshold behavior (system doesn't generate below certain brightness)
- Annual integral of $Y$ estimates refined capacity (more realistic than theoretical 15.5 MWh)

---

## Common Tasks

### Add a New Transformation

1. Create function in `R/data-processing.r` with signature: `function(dat, ...)`
   - Operates on data.table, returns modified copy
   - Use `copy()` if mutating: `dat <- copy(dat); dat[, newCol := ...]`

2. Add to pipeline in `apply_standard_transformations()`:
   ```r
   dat <- add_my_transformation(dat, ...)
   ```

3. Update README.md with column description

### Fit a New Model

1. Create function in `R/modeling.r`, e.g., `fit_my_model(dat, ...)`
2. Use `library(mgcv)` for GAM fits (already in dependencies)
3. Return model object (e.g., class "gam")
4. Optionally add summary function: `my_model_summary_report(model)`
5. Call from `analyze-solar.r` to explore interactively

### Debug API Issues

- Check `credentials.txt` format (3 lines: `GMPaccount:`, `apiKeyId:`, `apiKeySecret:`)
- API credentials are read by `get-gmp-data.r` → `buildAndGet()`
- Use `retrieve_new_data()` with `daysBack = 1` for quick test
- Error messages from GMP API are passed through; check for auth/rate-limit responses

### Extend GitHub Actions

- Edit `.github/workflows/update-data.yml`
- Add new job → needs `checkout`, `setup-r`, `setup-renv`, then `Rscript script.r`
- Use environment variables for secrets: `env: { GMP_ACCOUNT: ... }`
- Note: Workflow uses built-in `GITHUB_TOKEN`; no extra GitHub token needed

---

## Dependencies & Tools

**R packages** (managed by `renv`)
- Core: `data.table`, `lubridate`, `mgcv` (GAM modeling)
- Visualization: `lattice` (base R plotting)
- Solar calculations: `solarPos`
- Advanced: `rstan` (if using Bayesian models)

**System dependencies** (GitHub Actions installs these):
- `libcurl4-openssl-dev`, `libssl-dev`, `libxml2-dev` (required for many R packages)

**IDE:** RStudio (workspace is `.Rproj` file)

---

## Troubleshooting

| Issue | Solution |
|-------|----------|
| "Package not found" on `library()` | Run `renv::status()` then `renv::restore()` |
| API call returns empty data | Check `credentials.txt` exists, format correct, credentials valid |
| DST-related gaps in hourly data | Expected on spring-forward days (23 records instead of 24); check datetime columns |
| Old backups accumulating in `data/` | GitHub Actions cleans these up automatically; manual cleanup: delete backups, keeping canonical + recent 8 |
| Solar position calculations fail | Requires non-NA `generation` values; use `apply_standard_transformations(dat, addSolarPos = TRUE)` |
| **GitHub Actions workflow fails during `renv::restore()`** | **FIXED:** Removed unused `shiny`, `httpuv`, `later`, `promises`, `bslib`, and related UI packages from renv.lock. These packages were causing GCC 15 compilation errors and are not needed for data retrieval or analysis workflows. The core data pipeline only requires `data.table`, `lubridate`, `mgcv`, `curl`, and `solarPos`. |

---

## References

- **Model theory:** See `model.md` for detailed specification of solar potential model and loss parameter
- **Solar position calculations:** `solarPos` R package (Corripio, 2003)
- **Automated updates:** See `.github/workflows/update-data.yml` for schedule and cleanup policies
