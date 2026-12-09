# GrMtnPower Data Backfill Script
# Retrieve missing data and merge with existing dataset
# Uses multiple 29-day API passes (GMP API limit is ~30 days per request)
# Kristian Omland

cat("====== GrMtnPower Data Backfill ======\n\n")

# Load all modules
source("R/utilities.r")
source("R/data-processing.r")
source("R/data-retrieval.r")

library(data.table)
library(lubridate)

# Configuration
MAX_CHUNK_SIZE <- 29  # GMP API limit: ~30 days per request (use 29 to be safe)

cat("Step 1: Loading current data...\n")
dat_current <- load_latest_data()
date_range_current <- range(dat_current$dateForm)
last_date <- dat_current[, max(dateForm)]
cat("  Current data range:", as.character(date_range_current[1]), "to", 
    as.character(date_range_current[2]), "\n")
cat("  Total records:", nrow(dat_current), "\n")

# Determine how many passes we need
today <- as.IDate(Sys.Date()) - 1  # API has yesterday's data
days_missing <- as.numeric(difftime(today, last_date, units = "days"))

if (days_missing <= 0) {
  cat("\nData already up-to-date through", as.character(today), "\n")
  cat("No backfill needed.\n")
  stop("Dataset is current")
}

num_passes <- ceiling(days_missing / MAX_CHUNK_SIZE)
cat("\nStep 2: Retrieving missing data from GMP API...\n")
cat("  Missing days:", days_missing, "\n")
cat("  API requests needed:", num_passes, "(", MAX_CHUNK_SIZE, "days per request)\n\n")

tryCatch({
  dat_accumulated <- copy(dat_current)
  
  for (pass in 1:num_passes) {
    start_date <- dat_accumulated[, max(dateForm)]
    end_date <- min(start_date + MAX_CHUNK_SIZE, today)
    
    cat("Pass", pass, "of", num_passes, ":\n")
    cat("  Fetching:", as.character(start_date), "to", as.character(end_date), "\n")
    
    dat_new <- retrieve_new_data(start_date, end_date)
    
    if (is.null(dat_new) || nrow(dat_new) == 0) {
      cat("  No new data in this window\n")
      next
    }
    
    cat("  Retrieved:", nrow(dat_new), "records\n")
    
    # Merge this batch
    cat("  Merging...\n")
    dat_accumulated <- merge_and_validate(dat_accumulated, dat_new)
    cat("  Total records so far:", nrow(dat_accumulated), "\n\n")
  }
  
  cat("Step 3: Finalizing...\n")
  cat("  New data range:", as.character(range(dat_accumulated$dateForm)[1]), "to",
      as.character(range(dat_accumulated$dateForm)[2]), "\n")
  cat("  Total records after backfill:", nrow(dat_accumulated), "\n")
  
  cat("\nStep 4: Applying standard transformations...\n")
  dat_with_transforms <- apply_standard_transformations(dat_accumulated, addSolarPos = FALSE)
  
  cat("\nStep 5: Saving checkpoint...\n")
  save_data_checkpoint(dat_accumulated, createBackup = TRUE)
  
  cat("\n✓ BACKFILL COMPLETE\n")
  cat("  Data saved to data/power_data.RDS\n")
  cat("  Timestamped backup created\n")
  
}, error = function(e) {
  cat("\n✗ BACKFILL FAILED\n")
  cat("Error:", e$message, "\n")
  cat("\nTroubleshooting:\n")
  cat("  - Check credentials.txt exists and is correctly formatted\n")
  cat("  - Verify GMP API key is still valid\n")
  cat("  - Check internet connectivity\n")
  cat("  - Verify API still accepts ~30 day windows\n")
  stop("Backfill aborted")
})

cat("\nBackfill script finished.\n")
