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
#' @param panel_slope panel tilt angle in degrees (default: 32)
#' @param panel_aspect panel azimuth direction in degrees true (default: 227)
#' @return data.table with new columns: JD, zenith, azimuth, angle_of_incidence (for non-NA generation rows)
#' @details
#' Requires solarPos package with solarPosition() and julianDay() functions.
#' Only adds columns for rows with non-NA generation (PV system data).
#' 
#' Angle of incidence (AOI) is computed as the angle between the sun's direct beam
#' and the panel surface normal:
#'   cos(AOI) = sin(altitude) * cos(slope) + cos(altitude) * sin(slope) * cos(azimuth - aspect)
#' where altitude = 90 - zenith.
#' AOI is clipped to [0, 180] degrees; values > 90 indicate sun behind the panel.
add_solar_position <- function(dat, lon = -72.979348, lat = 44.468674,
                                panel_slope = 32, panel_aspect = 227) {
  # Filter to rows with generation data
  subdat <- dat[!is.na(generation), .(dateTime, generation)]
  
  # Convert to UTC for solar position calculation (solarPos package expects UTC)
  subdat[, dateTime_utc := with_tz(dateTime, "UTC")]
  
  # Compute Julian Day using UTC time
  subdat[, JD := julianDay(
    year(dateTime_utc),
    month(dateTime_utc),
    mday(dateTime_utc),
    hour(dateTime_utc)
  )]
  
  # Get solar position
  sunPos <- solarPosition(jd = subdat[, JD], lon = lon, lat = lat)
  
  # Add to subdat
  subdat[, `:=`(
    zenith = sunPos[, 1],
    azimuth = sunPos[, 2]
  )]
  
  # Compute angle of incidence
  # altitude = 90 - zenith (sun height above horizon)
  altitude_rad <- (90 - subdat[, zenith]) * pi / 180
  slope_rad <- panel_slope * pi / 180
  aspect_rad <- panel_aspect * pi / 180
  azimuth_rad <- subdat[, azimuth] * pi / 180
  
  cos_aoi <- sin(altitude_rad) * cos(slope_rad) + 
             cos(altitude_rad) * sin(slope_rad) * cos(azimuth_rad - aspect_rad)
  
  # Clamp to [-1, 1] to avoid numerical issues with acos
  cos_aoi <- pmax(pmin(cos_aoi, 1), -1)
  
  # AOI in degrees
  subdat[, angle_of_incidence := acos(cos_aoi) * 180 / pi]
  
  # Merge back to full dataset (will have NA for non-generation rows)
  dat <- dat[subdat, on = "dateTime", `:=`(
    JD = i.JD,
    zenith = i.zenith,
    azimuth = i.azimuth,
    angle_of_incidence = i.angle_of_incidence
  )]
  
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
