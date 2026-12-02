# R/utils_seasons.R
# Unified season, water-year, geographic region, and salinity helpers.
# Enforces a single consistent seasonal-year definition across all IEP surveys
# (fixing historical off-by-one December bugs such as winter_DJFMP.R).

suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
})

#' Assign IEP Season, Season Year, and California Water Year
#'
#' Winter spans December of Year-1 through January and February of Year,
#' so December is assigned to SeasonYear = Year + 1 (matching Flow, WQ,
#' Zooplankton, and the IEP Seasonal Monitoring Report definition).
#'
#' @param date Vector coercible to Date.
#' @return A tibble with columns: month, cal_year, season, season_year, water_year.
assign_season_year <- function(date) {
  d <- as.Date(date)
  m <- lubridate::month(d)
  y <- lubridate::year(d)

  season <- dplyr::case_when(
    m %in% c(12L, 1L, 2L) ~ "Winter",
    m %in% c(3L, 4L, 5L)  ~ "Spring",
    m %in% c(6L, 7L, 8L)  ~ "Summer",
    m %in% c(9L, 10L, 11L) ~ "Fall",
    TRUE ~ NA_character_
  )

  season_year <- dplyr::if_else(m == 12L, y + 1L, y)
  water_year  <- dplyr::if_else(m >= 10L, y + 1L, y)

  dplyr::tibble(
    month = as.integer(m),
    cal_year = as.integer(y),
    season = factor(season, levels = c("Winter", "Spring", "Summer", "Fall")),
    season_year = as.integer(season_year),
    water_year = as.integer(water_year)
  )
}

#' Assign IEP Synthesis Geographic Region from Decimal Longitude
#'
#' Matches the longitudinal boundaries documented in IEP Status & Trends:
#'   - San Pablo Bay: lon < -122.216 (west of Carquinez Strait)
#'   - Suisun:        -122.216 <= lon < -121.829 (Carquinez Strait to Collinsville)
#'   - Delta:         lon >= -121.829 (east of Collinsville)
#'
#' @param lon Numeric vector of decimal longitudes (negative in Western Hemisphere).
#' @return Factor vector of region names.
assign_region_lon <- function(lon) {
  lon_num <- suppressWarnings(as.numeric(lon))
  # Handle positive-stored western longitudes defensively
  lon_num <- dplyr::if_else(!is.na(lon_num) & lon_num > 0, -lon_num, lon_num)

  reg <- dplyr::case_when(
    is.na(lon_num) ~ NA_character_,
    lon_num < -122.216 ~ "San Pablo Bay",
    lon_num >= -122.216 & lon_num < -121.829 ~ "Suisun",
    lon_num >= -121.829 ~ "Delta",
    TRUE ~ NA_character_
  )

  factor(reg, levels = c("San Pablo Bay", "Suisun", "Delta"))
}

#' Convert Specific Conductance (uS/cm at 25 C) to Practical Salinity (PSU)
#'
#' Implements the UNESCO PSS-78 polynomial (Hill et al. 1986 low-salinity
#' extension / standard reference conductivity C(35, 25, 0) = 42,914 uS/cm).
#'
#' @param ec_uScm Numeric vector of specific conductance in microsiemens/cm at 25 C.
#' @return Numeric vector of practical salinity in PSU.
ec_to_salinity_pss78 <- function(ec_uScm) {
  ec <- suppressWarnings(as.numeric(ec_uScm))
  out <- rep(NA_real_, length(ec))
  ok <- !is.na(ec) & ec >= 0
  if (!any(ok)) return(out)

  R <- ec[ok] / 42914.0
  R_sqrt <- sqrt(R)

  # Standard PSS-78 coefficients
  a0 <-  0.0080
  a1 <- -0.1692
  a2 <- 25.3851
  a3 <- 14.0941
  a4 <- -7.0261
  a5 <-  2.7081

  S <- a0 + a1 * R_sqrt + a2 * R + a3 * R * R_sqrt + a4 * R^2 + a5 * R^2 * R_sqrt
  # Hill et al. (1986) low-salinity correction for freshwater/oligohaline estuaries (S < 2)
  low <- S < 2
  if (any(low)) {
    x <- 400 * R[low]
    y <- 100 * R[low]
    S[low] <- S[low] - (a0 / (1 + 1.5 * x + x^2)) - (0.0005 / (1 + y^0.5 + y + y^1.5))
  }

  out[ok] <- pmax(S, 0)
  out
}

#' Detect Latest Report Year Automatically from Available Indicator Data
#'
#' @param years Numeric vector of observed years across indicators.
#' @param override Character `"auto"` or integer year override from config.
#' @return Integer report year.
detect_report_year <- function(years, override = "auto") {
  if (!identical(override, "auto") && !is.na(suppressWarnings(as.integer(override)))) {
    return(as.integer(override))
  }
  valid_years <- years[!is.na(years) & years <= lubridate::year(Sys.Date())]
  if (length(valid_years) == 0L) {
    return(as.integer(lubridate::year(Sys.Date()) - 1L))
  }
  as.integer(max(valid_years))
}

#' Standardize Provenance Row Helper
make_provenance_row <- function(stream_id, title, source_type, package_id = NA_character_,
                                doi = NA_character_, url = NA_character_,
                                source_mode = "live", max_year = NA_integer_,
                                notes = NA_character_) {
  as_chr1 <- function(x) if (is.null(x) || length(x) == 0L) NA_character_ else as.character(x[1])
  as_int1 <- function(x) if (is.null(x) || length(x) == 0L) NA_integer_ else as.integer(x[1])
  dplyr::tibble(
    stream_id   = as_chr1(stream_id),
    title       = as_chr1(title),
    source_type = as_chr1(source_type),
    package_id  = as_chr1(package_id),
    doi         = as_chr1(doi),
    url         = as_chr1(url),
    source_mode = as_chr1(source_mode),
    fetched_at  = format(Sys.time(), "%Y-%m-%d %H:%M UTC", tz = "UTC"),
    max_year    = as_int1(max_year),
    notes       = as_chr1(notes)
  )
}
