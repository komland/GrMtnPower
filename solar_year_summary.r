# GrMtnPower Solar Year 2026Summary
# Simple data description: annual generation, best weeks, superlatives
# Kristian Omland

cat("====== Solar Year 2026 Summary ======\n\n")

# Load modules
source("R/utilities.r")
source("R/data-processing.r")

library(data.table)
library(lubridate)

# Load and prepare data
cat("Loading data...\n")
dat <- load_latest_data()
dat <- apply_standard_transformations(dat, addSolarPos = FALSE)

# Ensure required columns
if (!"solarYear" %in% names(dat)) {
  stop("solarYear column not found. Run apply_standard_transformations first.")
}

cat("Data range:", as.character(min(dat$dateForm)), "to", as.character(max(dat$dateForm)), "\n")
cat("Solar years available:", paste(sort(unique(dat$solarYear)), collapse = ", "), "\n\n")

# Focus on solar year 2026 (runs: 2025-11-01 to 2026-10-31)
target_sy <- 2026
target_year_start <- as.IDate("2025-11-01")
target_year_end <- as.IDate("2026-10-31")

dat_analysis <- dat[dateForm >= target_year_start & dateForm <= target_year_end]
cat("Target solar year 2026 period: ", as.character(target_year_start), " to ", 
    as.character(target_year_end), "\n", sep = "")
cat("Records for analysis:", nrow(dat_analysis), "\n\n")

# For comparisons, also load prior complete solar years (2016-2025)
comparison_years <- dat[solarYear >= 2016 & solarYear < 2026]

# ============================================================================
# FACET 1: ANNUAL GENERATION COMPARISON (vs prior years)
# ============================================================================

cat("════════════════════════════════════════════════════════════════════════════════\n")
cat("FACET 1: ANNUAL GENERATION COMPARISON\n")
cat("════════════════════════════════════════════════════════════════════════════════\n\n")

annual_gen <- dat[solarYear >= 2016 & solarYear <= 2026, .(
  total_gen_kWh = sum(generation, na.rm = TRUE),
  n_records = .N,
  n_missing_gen = sum(is.na(generation)),
  date_min = min(dateForm),
  date_max = max(dateForm)
), by = solarYear]

setorder(annual_gen, solarYear)

cat("Annual Generation by Solar Year:\n")
cat("─────────────────────────────────────────────────────────────────\n")
print(format(annual_gen[, .(
  "Solar Year" = solarYear,
  "Generation (kWh)" = format(round(total_gen_kWh, 0), big.mark = ","),
  "Records" = n_records,
  "Missing" = n_missing_gen
)], justify = "right"))
cat("─────────────────────────────────────────────────────────────────\n\n")

# Summary statistics
best_year <- annual_gen[which.max(total_gen_kWh)]
worst_year <- annual_gen[which.min(total_gen_kWh)]
avg_gen <- mean(annual_gen$total_gen_kWh)
sd_gen <- sd(annual_gen$total_gen_kWh)

cat("Summary Statistics:\n")
cat("  Best year:   Solar Year", best_year$solarYear, "(", 
    format(round(best_year$total_gen_kWh, 0), big.mark = ","), "kWh )\n")
cat("  Worst year:  Solar Year", worst_year$solarYear, "(", 
    format(round(worst_year$total_gen_kWh, 0), big.mark = ","), "kWh )\n")
cat("  Average:     ", format(round(avg_gen, 0), big.mark = ","), "kWh\n")
cat("  Std Dev:     ", format(round(sd_gen, 0), big.mark = ","), "kWh\n")

# Solar Year 2026 specifically
sy2026 <- annual_gen[solarYear == 2026]
if (nrow(sy2026) > 0) {
  pct_of_avg <- (sy2026$total_gen_kWh / avg_gen) * 100
  cat("\nSolar Year 2026 Performance (2025-11-01 to 2026-10-31):\n")
  cat("  Total generation: ", format(round(sy2026$total_gen_kWh, 0), big.mark = ","), "kWh\n")
  cat("  Percent of average: ", round(pct_of_avg, 1), "%\n")
  
  if (sy2026$total_gen_kWh > best_year$total_gen_kWh && best_year$solarYear != 2026) {
    cat("  ★ BEST YEAR ON RECORD\n")
  } else if (sy2026$total_gen_kWh < worst_year$total_gen_kWh && worst_year$solarYear != 2026) {
    cat("  ✗ WORST YEAR ON RECORD\n")
  }
} else {
  cat("\nWARNING: Solar Year 2026 not found in data\n")
}

cat("\n")

# ============================================================================
# FACET 2: BEST WEEK COMPARISON (vs prior years)
# ============================================================================

cat("════════════════════════════════════════════════════════════════════════════════\n")
cat("FACET 2: BEST WEEK COMPARISON (vs prior years)\n")
cat("════════════════════════════════════════════════════════════════════════════════\n\n")

# Add ISO week
dat_analysis[, isoweek := isoweek(dateForm)]
comparison_years[, isoweek := isoweek(dateForm)]

# Weekly totals by ISO week (SY2026 only)
weekly_gen_sy2026 <- dat_analysis[, .(
  total_gen = sum(generation, na.rm = TRUE),
  n_records = .N
), by = "isoweek"]

# For comparison, get weekly totals by solar year from prior years
weekly_gen_hist <- comparison_years[, .(
  total_gen = sum(generation, na.rm = TRUE),
  n_records = .N
), by = c("solarYear", "isoweek")]

# Find best week in each prior solar year
best_weeks_by_year <- weekly_gen_hist[, .SD[which.max(total_gen)], by = solarYear]
setorder(best_weeks_by_year, -total_gen)

cat("Best Week in Each Prior Solar Year (2016-2025):\n")
cat("─────────────────────────────────────────────────────────────────\n")
print(format(best_weeks_by_year[, .(
  "Solar Year" = solarYear,
  "ISO Week" = isoweek,
  "Generation (kWh)" = format(round(total_gen, 1), nsmall = 1),
  "Records" = n_records
)], justify = "right"))
cat("─────────────────────────────────────────────────────────────────\n\n")

# Best week overall (from prior years)
best_week_overall <- best_weeks_by_year[1]
cat("Best Week Overall (prior years):\n")
cat("  Solar Year", best_week_overall$solarYear, ", ISO Week", best_week_overall$isoweek, "\n")
cat("  Generation:", format(round(best_week_overall$total_gen, 1), big.mark = ","), "kWh\n\n")

# Best weeks in Solar Year 2026
sy2026_weeks <- weekly_gen_sy2026[order(-total_gen)]
top3_2026 <- sy2026_weeks[1:min(3, nrow(sy2026_weeks))]

cat("Top 3 Weeks in Solar Year 2026:\n")
cat("─────────────────────────────────────────────────────────────────\n")
for (i in seq_len(nrow(top3_2026))) {
  cat(sprintf("  #%d: ISO Week %2d  %8.1f kWh\n", i, top3_2026$isoweek[i], top3_2026$total_gen[i]))
}
cat("─────────────────────────────────────────────────────────────────\n\n")

# Compare to historical best week for each ISO week
cat("How SY2026 Weeks Compare to Historical Best:\n")
cat("─────────────────────────────────────────────────────────────────\n")
for (i in seq_len(nrow(top3_2026))) {
  week_num <- top3_2026$isoweek[i]
  week_gen <- top3_2026$total_gen[i]
  
  # Find best week for this ISO week number across prior years
  hist_best <- weekly_gen_hist[isoweek == week_num, max(total_gen, na.rm = TRUE)]
  
  if (is.finite(hist_best)) {
    pct_of_hist <- (week_gen / hist_best) * 100
    ranking <- if (week_gen > hist_best) "✓ BETTER" else sprintf("%.1f%% of best", pct_of_hist)
    cat(sprintf("  Week %2d: %7.1f kWh  %s\n", week_num, week_gen, ranking))
  } else {
    cat(sprintf("  Week %2d: %7.1f kWh  (no prior year data)\n", week_num, week_gen))
  }
}

# ============================================================================
# FACET 5: OTHER SUPERLATIVES
# ============================================================================

cat("════════════════════════════════════════════════════════════════════════════════\n")
cat("FACET 5: OTHER SUPERLATIVES\n")
cat("════════════════════════════════════════════════════════════════════════════════\n\n")

# Best day (calendar day, not 24-hour period from midnight)
daily_gen <- dat[, .(
  total_gen = sum(generation, na.rm = TRUE),
  n_records = .N,
  date = dateForm[1],
  solarYear = solarYear[1]
), by = dateForm]

best_day_overall <- daily_gen[which.max(total_gen)]
best_day_sy2026 <- daily_gen[solarYear == 2026][which.max(total_gen)]

cat("Best Days:\n")
cat("─────────────────────────────────────────────────────────────────\n")
cat("  All-time best day:", format(best_day_overall$dateForm), "\n")
cat("    Generation:", round(best_day_overall$total_gen, 2), "kWh\n")
cat("    Records:", best_day_overall$n_records, "(24 hours)\n")

if (nrow(best_day_sy2026) > 0 && best_day_sy2026$total_gen != best_day_overall$total_gen) {
  cat("\n  Best day in SY2026:", format(best_day_sy2026$dateForm), "\n")
  cat("    Generation:", round(best_day_sy2026$total_gen, 2), "kWh\n")
  cat("    Records:", best_day_sy2026$n_records, "(24 hours)\n")
}
cat("─────────────────────────────────────────────────────────────────\n\n")

# Consistency metrics
cat("Consistency Metrics:\n")
cat("─────────────────────────────────────────────────────────────────\n")

# For comparison: daily stats across all years 2016-2025 (prior to 2026)
daily_hist <- daily_gen[solarYear >= 2016 & solarYear < 2026]
daily_overall_mean <- mean(daily_hist$total_gen, na.rm = TRUE)
daily_overall_sd <- sd(daily_hist$total_gen, na.rm = TRUE)
daily_overall_cv <- (daily_overall_sd / daily_overall_mean) * 100

cat("  Historical average (prior years 2016-2025, daily):\n")
cat("    Mean daily generation:", format(round(daily_overall_mean, 2), nsmall = 2), "kWh\n")
cat("    Std Dev:", format(round(daily_overall_sd, 2), nsmall = 2), "kWh\n")
cat("    Coefficient of Variation:", round(daily_overall_cv, 1), "%\n")

# Solar Year 2026 specific
sy2026_daily <- daily_gen[solarYear == 2026]
if (nrow(sy2026_daily) > 0) {
  sy2026_mean <- mean(sy2026_daily$total_gen, na.rm = TRUE)
  sy2026_sd <- sd(sy2026_daily$total_gen, na.rm = TRUE)
  sy2026_cv <- (sy2026_sd / sy2026_mean) * 100
  
  cat("\n  Solar Year 2026 (daily):\n")
  cat("    Mean daily generation:", format(round(sy2026_mean, 2), nsmall = 2), "kWh\n")
  cat("    Std Dev:", format(round(sy2026_sd, 2), nsmall = 2), "kWh\n")
  cat("    Coefficient of Variation:", round(sy2026_cv, 1), "%\n")
  
  if (sy2026_cv < daily_overall_cv) {
    cat("    → More consistent than historical average\n")
  } else {
    cat("    → Less consistent than historical average\n")
  }
}
cat("─────────────────────────────────────────────────────────────────\n\n")

# Check for data gaps and anomalies in SY2026
sy2026_all <- dat_analysis
sy2026_daily_analysis <- daily_gen[solarYear == 2026]

if (nrow(sy2026_daily_analysis) > 0) {
  cat("Data Quality & Anomalies (SY2026):\n")
  cat("─────────────────────────────────────────────────────────────────\n")
  
  # Date coverage
  date_min <- min(sy2026_daily_analysis$dateForm)
  date_max <- max(sy2026_daily_analysis$dateForm)
  expected_days <- as.numeric(date_max - date_min + 1)
  actual_days <- nrow(sy2026_daily_analysis)
  coverage_pct <- (actual_days / expected_days) * 100
  
  cat("  Date range: ", format(date_min), " to ", format(date_max), "\n")
  cat("  Days covered: ", actual_days, " / ", expected_days, " (", round(coverage_pct, 1), "%)\n", sep = "")
  
  # Zero generation days (excluding night hours)
  zero_gen_hours <- sy2026_all[generation == 0 & zenith <= 90, .N]
  total_daytime_hours <- sy2026_all[zenith <= 90, .N]
  zero_pct <- if (total_daytime_hours > 0) (zero_gen_hours / total_daytime_hours) * 100 else 0
  
  cat("  Daytime zero generation: ", zero_gen_hours, " hours / ", total_daytime_hours, 
      " daytime hours (", round(zero_pct, 1), "%)\n", sep = "")
  
  # Missing values
  missing_gen <- sum(is.na(sy2026_all$generation))
  total_records <- nrow(sy2026_all)
  missing_pct <- (missing_gen / total_records) * 100
  
  cat("  Missing generation values: ", missing_gen, " / ", total_records, 
      " (", round(missing_pct, 2), "%)\n", sep = "")
  
  if (zero_pct > 20) {
    cat("  ⚠ NOTE: High daytime zero generation (possible equipment issues or data gaps)\n")
  }
  if (missing_pct > 1) {
    cat("  ⚠ NOTE: Significant missing values\n")
  }
  
  cat("─────────────────────────────────────────────────────────────────\n")
}

cat("\n════════════════════════════════════════════════════════════════════════════════\n")
cat("Summary complete.\n")
