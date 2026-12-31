# GrMtnPower data-processing module
# Standardized data transformations
# Kristian Omland

library(data.table)
library(lubridate)
library(solarPos)

#' Add standardized date/time columns
#'
#' @param dat data.table with 'date' (ISO string) column
#' @param tz timezone (default: "America/New_York")
#' @return data.table with new columns: dateTimeUTC, dateForm
add_datetime_columns <- function(dat, tz = "America/New_York") {
  dat[, dateTime := as.POSIXct(sub("Z", "", sub("T", " ", date)), tz = tz)]
  dat[, dateForm := as.IDate(date)]
  return(dat)
}

#' Add solar year column
#'
#' @param dat data.table with 'dateForm' column
#' @details
#' Solar year resets in November (winter solstice orientation).
#' Nov/Dec of year Y is considered part of solar year Y+1.
#' @return data.table with new column: solarYear
add_solar_year <- function(dat) {
  dat[, solarYear := fifelse(month(dateForm) %in% c(11, 12),
                              year(dateForm) + 1,
                              year(dateForm))]
  return(dat)
}

#' Mark periods with battery storage system
#'
#' @param dat data.table with 'dateForm' column
#' @param startDate IDate or character ("YYYY-MM-DD") for BEV system install
#' @param endDate IDate or character ("YYYY-MM-DD") for BEV system removal/end of analysis
#' @return data.table with new logical column: bev (TRUE during BEV period)
add_bev_flag <- function(dat, startDate = "2016-06-01", endDate = "2019-05-31") {
  startDate <- as.IDate(startDate)
  endDate <- as.IDate(endDate)
  dat[, bev := dateForm %between% c(startDate, endDate)]
  return(dat)
}

#' Compute derived consumption columns
#'
#' @param dat data.table with 'generation', 'returnedGeneration', 'consumedFromGrid' columns
#' @return data.table with new columns: consumedGeneration, totalConsumed
add_consumption_derived <- function(dat) {
  dat[, consumedGeneration := generation - returnedGeneration]
  dat[, totalConsumed := consumedFromGrid + consumedGeneration]
  return(dat)
}

#' Add solar position columns (azimuth, zenith, angle_of_incidence)
#'
#' @param dat data.table with 'dateTime' (POSIXct) column
#' @param lon longitude of observation site (default: Green Mountain Power location)
#' @param lat latitude of observation site (default: Green Mountain Power location)
#' @return data.table with new columns: JD, zenith, azimuth (for all rows)
#' @details
#' Requires solarPos package with solarPosition() and julianDay() functions.
add_solar_position <- function(dat, lon = -72.979348, lat = 44.468674) {
  # Convert to UTC for solar position calculation (solarPos package expects UTC)
  dat[, dateTime_utc := with_tz(dateTime, "UTC")]
  
  # Compute Julian Day using UTC time
  dat[, JD := julianDay(
    year(dateTime_utc),
    month(dateTime_utc),
    mday(dateTime_utc),
    hour(dateTime_utc)
  )]
  
  # Get solar position
  sunPos <- solarPosition(jd = dat[, JD], lon = lon, lat = lat)
  
  # Add to data
  dat[, `:=`(
    zenith = sunPos[, 1],
    azimuth = sunPos[, 2]
  )]
  
  # Clean up temporary column
  dat[, dateTime_utc := NULL]
  
  return(dat)
}

#' Aggregate data to daily totals
#'
#' @param dat data.table with hourly data and 'dateForm', 'generation', 'consumedTotal' columns
#' @return data.table aggregated by date
aggregate_daily <- function(dat) {
  return(dat[, .(
    generated = sum(generation, na.rm = TRUE),
    consumed = sum(consumedTotal, na.rm = TRUE),
    returned = sum(returnedGeneration, na.rm = TRUE),
    solarYear = max(solarYear, na.rm = TRUE),
    bev = max(bev, na.rm = TRUE)
  ), dateForm])
}

#' Aggregate data to weekly totals
#'
#' @param dat data.table with daily or hourly data and 'dateForm', 'generation', 'consumedTotal' columns
#' @param minObs minimum number of hourly observations per week to include (default: 167 = 7 days * 24 hrs - some tolerance)
#' @return data.table aggregated by year and ISO week
aggregate_weekly <- function(dat, minObs = 167) {
  weekly <- dat[, .(
    nObs = .N,
    generated = sum(generation, na.rm = TRUE),
    consumed = sum(consumedTotal, na.rm = TRUE),
    returned = sum(returnedGeneration, na.rm = TRUE),
    solarYear = max(solarYear, na.rm = TRUE),
    bev = max(bev, na.rm = TRUE)
  ), .(year(dateForm), isoweek(dateForm))]
  
  names(weekly)[1:2] <- c("year", "isoweek")
  
  return(weekly[nObs >= minObs])
}

#' Compute rolling 365-day consumption/generation ratio
#'
#' @param dat data.table with daily aggregation: dateForm, generated, consumed columns
#' @param startDate IDate or character start of rolling period
#' @param endDate IDate or character end of rolling period
#' @return data.table with columns: date, p (proportion consumed)
rolling_annual_consumption_ratio <- function(dat, startDate = NULL, endDate = NULL) {
  # Default: from end of BEV period to reasonable recent date
  if (is.null(startDate)) startDate <- as.IDate("2020-09-14")
  if (is.null(endDate)) endDate <- Sys.Date()
  
  startDate <- as.IDate(startDate)
  endDate <- as.IDate(endDate)
  
  stDateSeq <- seq(startDate, endDate, "day")
  results <- NULL
  
  for (focalD in stDateSeq) {
    windowDat <- dat[dateForm >= focalD & dateForm < focalD + 365]
    
    if (nrow(windowDat) == 0) next
    
    ratio <- windowDat[, sum(consumed) / sum(generated)]
    
    y <- data.table(date = focalD, p = ratio)
    results <- rbind(results, y)
  }
  
  return(results)
}

#' Compute last N days of data
#'
#' @param dat data.table with 'dateTime' POSIXct column
#' @param nDays number of days to retrieve (default: 30)
#' @return data.table subset to last nDays
get_last_n_days <- function(dat, nDays = 30) {
  maxTime <- dat[, max(dateTime)]
  cutoffTime <- maxTime - (nDays * 24 * 60 * 60)
  return(dat[dateTime >= cutoffTime])
}

#' Remove incomplete last day from dataset
#'
#' @param dat data.table with hourly data containing 'dateForm' and 'dateTime' columns
#' @return data.table with last day removed if it only has the midnight reading
#' @details 
#' Only removes the most recent date, and only if it has exactly one observation
#' at midnight (hour 0). This prevents visualizations from showing today's data
#' when only the midnight reading has been retrieved. Does not affect historical
#' days that may have few readings due to power outages.
remove_incomplete_days <- function(dat) {
  # Get the last date
  lastDate <- dat[, max(dateForm)]
  
  # Check how many rows exist for that date
  lastDayData <- dat[dateForm == lastDate]
  
  # Only remove if exactly 1 row AND it's at midnight
  if (nrow(lastDayData) == 1 && hour(lastDayData$dateTime[1]) == 0) {
    cat("Removing incomplete last day:", as.character(lastDate), 
        "(only midnight reading present)\n")
    dat <- dat[dateForm != lastDate]
  }
  
  return(dat)
}

#' Apply all standard transformations to raw API data
#'
#' @param dat data.table from API with columns: date, consumed, generation, returnedGeneration, consumedTotal
#' @param addSolarPos logical: compute solar position and angle of incidence (requires solarPos package)
#' @return data.table with all standardized columns added
apply_standard_transformations <- function(dat, addSolarPos = FALSE) {
  dat <- add_datetime_columns(dat)
  dat <- add_solar_year(dat)
  dat <- add_bev_flag(dat)
  dat <- add_consumption_derived(dat)
  
  if (addSolarPos) {
    dat <- add_solar_position(dat)
  }
  
  return(dat)
}

#' Filter to plausible generation hours using zenith thresholds
#'
#' @param dat data.table with 'generation', 'dayOfYear', 'zenith', 'azimuth' columns
#' @param threshold_curves data.table with dayOfYear, morning_zenith_threshold, evening_zenith_threshold
#'   (default: loads from zenith_threshold_curves.rds in repo root)
#' @return filtered data.table, keeping only rows where generation *could* physically occur
#' @details
#' Removes rows where zenith angle exceeds the observed threshold for that day/direction.
#' Morning (azimuth < 180): zenith <= morning_threshold(dayOfYear)
#' Evening (azimuth >= 180): zenith <= evening_threshold(dayOfYear)
#' Rows with NA generation, zenith, or azimuth are removed.
#' This filters out "genuine zero" hours (deep night, far pre-dawn, far post-dusk)
#' while preserving valid morning/evening data with diffuse generation.
filter_by_zenith_threshold <- function(dat, threshold_curves = NULL) {
  if (is.null(threshold_curves)) {
    if (file.exists("zenith_threshold_curves.rds")) {
      threshold_curves <- readRDS("zenith_threshold_curves.rds")
    } else {
      stop("threshold_curves not provided and zenith_threshold_curves.rds not found")
    }
  }
  
  # Merge thresholds onto data
  dat <- merge(dat, threshold_curves, by = "dayOfYear", all.x = TRUE)
  
  # Remove rows with missing solar position data
  dat <- dat[!is.na(generation) & !is.na(zenith) & !is.na(azimuth)]
  
  # Apply directional thresholds
  # Morning (azimuth < 180): zenith <= morning threshold
  # Evening (azimuth >= 180): zenith <= evening threshold
  dat[, keep := fifelse(
    azimuth < 180,
    zenith <= morning_zenith_threshold,
    zenith <= evening_zenith_threshold
  )]
  
  dat <- dat[keep == TRUE]
  dat[, keep := NULL]  # remove temporary column
  
  # Clean up threshold columns (optional; remove if you want to keep them)
  dat[, c("morning_zenith_threshold", "evening_zenith_threshold") := NULL]
  
  return(dat)
}
