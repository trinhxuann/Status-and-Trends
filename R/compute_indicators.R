# R/compute_indicators.R
# Aggregates all fetched streams into standardized seasonal indicator tables,
# computes dual Long-Term + Recent-Era (15-year / post-POD) statistics,
# empirical percentiles, non-parametric 10-year trend directions, and runs QA assertions.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
  library(jsonlite)
})

#' Compute Non-Parametric 10-Year Trend Direction (Theil-Sen / Kendall Tau)
compute_trend_10yr <- function(years, values, min_pts = 5L) {
  df <- dplyr::tibble(x = as.numeric(years), y = as.numeric(values)) %>%
    dplyr::filter(!is.na(x), !is.na(y)) %>%
    dplyr::arrange(x)
  if (nrow(df) < min_pts) return(list(slope = NA_real_, direction = "Insufficient data"))

  max_y <- max(df$x)
  sub <- df %>% dplyr::filter(x >= (max_y - 9))
  if (nrow(sub) < min_pts) sub <- utils::tail(df, min_pts)

  # All pairwise slopes (Theil-Sen median slope)
  n <- nrow(sub)
  slopes <- c()
  concord <- 0
  discord <- 0
  for (i in seq_len(n - 1L)) {
    for (j in (i + 1L):n) {
      dx <- sub$x[j] - sub$x[i]
      dy <- sub$y[j] - sub$y[i]
      if (dx > 0) {
        slopes <- c(slopes, dy / dx)
        if (dy > 0) concord <- concord + 1 else if (dy < 0) discord <- discord + 1
      }
    }
  }
  sen_slope <- stats::median(slopes, na.rm = TRUE)
  denom <- concord + discord
  tau <- if (denom > 0) (concord - discord) / denom else 0

  # Classify direction conservatively using Kendall's tau magnitude
  dir_lbl <- dplyr::case_when(
    is.na(tau)  ~ "Insufficient data",
    tau >= 0.30 ~ "Increasing",
    tau <= -0.30 ~ "Decreasing",
    TRUE ~ "Stable"
  )
  list(slope = sen_slope, direction = dir_lbl)
}

#' Build All Standardized Indicator Tables & Run Automated QA/QC
#'
#' @param wy_res Output of fetch_water_year_indices()
#' @param dayflow_res Output of fetch_dayflow()
#' @param wq_res Output of fetch_water_quality()
#' @param zoop_res Output of fetch_zooplankton()
#' @param fish_res Output of fetch_fish_all()
#' @param sacpass_res Output of fetch_sacpass()
#' @param veg_res Output of fetch_aquatic_veg()
#' @param config Parsed config/indicators.yml list
#' @param out_dir Directory to write lightweight processed CSV/JSON outputs
compute_all_indicators <- function(wy_res, dayflow_res, wq_res, zoop_res,
                                   fish_res, sacpass_res, veg_res,
                                   config, out_dir = "data/processed",
                                   data_mode = "live") {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  wy_df <- wy_res$data
  sac_wy <- wy_df %>%
    dplyr::filter(valley == "Sacramento Valley") %>%
    dplyr::select(year = water_year, wy_index = index, wy_type) %>%
    dplyr::distinct(year, .keep_all = TRUE)

  # 1. Hydrology: Net Delta Outflow (1,000 cfs) & X2 (km) — require all 3 months of a season
  df_seas <- dayflow_res$data %>%
    dplyr::bind_cols(assign_season_year(.$date))

  outflow_ind <- df_seas %>%
    dplyr::filter(!is.na(out_cfs)) %>%
    dplyr::group_by(season = as.character(season), year = season_year) %>%
    dplyr::filter(dplyr::n_distinct(month) == 3L) %>%
    dplyr::summarise(
      value = mean(out_cfs, na.rm = TRUE) / 1000.0,
      sd    = stats::sd(out_cfs / 1000.0, na.rm = TRUE),
      q25   = stats::quantile(out_cfs / 1000.0, 0.25, na.rm = TRUE, names = FALSE),
      q75   = stats::quantile(out_cfs / 1000.0, 0.75, na.rm = TRUE, names = FALSE),
      n     = dplyr::n(),
      .groups = "drop"
    ) %>%
    dplyr::mutate(indicator_id = "outflow", region = "Estuary-wide")

  x2_ind <- df_seas %>%
    dplyr::filter(!is.na(x2_km)) %>%
    dplyr::group_by(season = as.character(season), year = season_year) %>%
    dplyr::filter(dplyr::n_distinct(month) == 3L) %>%
    dplyr::summarise(
      value = mean(x2_km, na.rm = TRUE),
      sd    = stats::sd(x2_km, na.rm = TRUE),
      q25   = stats::quantile(x2_km, 0.25, na.rm = TRUE, names = FALSE),
      q75   = stats::quantile(x2_km, 0.75, na.rm = TRUE, names = FALSE),
      n     = dplyr::n(),
      .groups = "drop"
    ) %>%
    dplyr::mutate(indicator_id = "x2", region = "Estuary-wide")

  # 2. Water Quality (Regional: secchi, temp, chla, salinity)
  # Rename `value` -> `.raw_val` before summarise() to prevent scalar shadowing of sd/q25/q75,
  # and require >= 2 distinct months so 1-month December-only samples cannot publish a partial Winter.
  wq_ind <- wq_res$data %>%
    dplyr::filter(indicator_id %in% c("secchi", "temp", "chla", "salinity"),
                  season_year >= 1975L) %>%
    dplyr::rename(.raw_val = value) %>%
    dplyr::group_by(indicator_id, season = as.character(season), region = as.character(region), year = season_year) %>%
    dplyr::filter(dplyr::n_distinct(month) >= 2L) %>%
    dplyr::summarise(
      value = mean(.raw_val, na.rm = TRUE),
      sd    = stats::sd(.raw_val, na.rm = TRUE),
      q25   = stats::quantile(.raw_val, 0.25, na.rm = TRUE, names = FALSE),
      q75   = stats::quantile(.raw_val, 0.75, na.rm = TRUE, names = FALSE),
      n     = dplyr::n(),
      .groups = "drop"
    )

  # 3. Microcystis (Summer Delta severity proportions + composite high-bloom index)
  mvi_raw <- wq_res$data %>%
    dplyr::filter(indicator_id == "mvi", as.character(season) == "Summer",
                  as.character(region) == "Delta", season_year >= 2007L) %>%
    dplyr::mutate(sev_num = as.integer(round(value))) %>%
    dplyr::filter(sev_num %in% 1:5)

  mvi_detail <- mvi_raw %>%
    dplyr::group_by(year = season_year) %>%
    dplyr::mutate(n_total = dplyr::n()) %>%
    dplyr::group_by(year, n_total, sev_num) %>%
    dplyr::summarise(n_sev = dplyr::n(), .groups = "drop") %>%
    dplyr::mutate(
      severity = factor(dplyr::case_when(
        sev_num == 1L ~ "Absent",
        sev_num == 2L ~ "Low",
        sev_num == 3L ~ "Medium",
        sev_num == 4L ~ "High",
        sev_num == 5L ~ "Very High"
      ), levels = c("Very High", "High", "Medium", "Low", "Absent")),
      frequency = n_sev / n_total
    )

  # Composite indicator for scorecard: fraction of Summer Delta observations with Microcystis present (MVI >= 2)
  mvi_ind <- mvi_detail %>%
    dplyr::group_by(year, n = n_total) %>%
    dplyr::summarise(value = sum(frequency[severity != "Absent"], na.rm = TRUE) * 100, .groups = "drop") %>%
    dplyr::mutate(indicator_id = "microcystis", season = "Summer", region = "Delta",
                  sd = NA_real_, q25 = NA_real_, q75 = NA_real_)

  # 4. Zooplankton (Regional stacked taxon detail + total biomass summary; require >= 2 months per season)
  zoop_detail <- zoop_res$data %>%
    dplyr::group_by(season = as.character(season), region = as.character(region), year = season_year) %>%
    dplyr::filter(dplyr::n_distinct(month) >= 2L) %>%
    dplyr::group_by(season, region, year, taxon_group) %>%
    dplyr::summarise(bpue_mg = mean(bpue_mg, na.rm = TRUE), n = dplyr::n(), .groups = "drop")

  zoop_ind <- zoop_detail %>%
    dplyr::group_by(season, region, year) %>%
    dplyr::summarise(value = sum(bpue_mg, na.rm = TRUE), n = max(n, na.rm = TRUE), .groups = "drop") %>%
    dplyr::mutate(indicator_id = "zoop_total", sd = NA_real_, q25 = NA_real_, q75 = NA_real_)

  # 5. Aquatic Vegetation (Detail SAV/FAV + total % wetted area)
  veg_detail <- veg_res$data
  veg_ind <- veg_detail %>%
    dplyr::group_by(year) %>%
    dplyr::summarise(value = sum(value, na.rm = TRUE), .groups = "drop") %>%
    dplyr::mutate(indicator_id = "aquatic_veg", season = "Summer", region = "Delta",
                  sd = NA_real_, q25 = NA_real_, q75 = NA_real_, n = NA_integer_)

  # 6. Fishes & Salmonids
  fish_salmon <- dplyr::bind_rows(fish_res$data, sacpass_res$data) %>%
    dplyr::mutate(q25 = NA_real_, q75 = NA_real_)

  # Combine all scalar indicators
  all_ind <- dplyr::bind_rows(
    outflow_ind, x2_ind, wq_ind, mvi_ind, zoop_ind, veg_ind, fish_salmon
  )

  # Auto-detect report year (or use config override)
  report_year <- detect_report_year(all_ind$year, override = config$settings$report_year)

  # Truncate to report_year & attach Water Year classification + units/metadata
  units_map <- vapply(config$indicators, function(x) as.character(x$units %||% ""), character(1))
  status_map <- vapply(config$indicators, function(x) as.character(x$survey_status %||% "active"), character(1))

  all_ind <- all_ind %>%
    dplyr::filter(!is.na(year), year <= report_year, !is.na(value)) %>%
    dplyr::left_join(sac_wy, by = "year") %>%
    dplyr::mutate(
      units = unname(units_map[indicator_id]),
      survey_status = unname(status_map[indicator_id])
    ) %>%
    dplyr::arrange(indicator_id, season, region, year)

  # Compute per-series summary table (Dual Long-Term + Recent 15-Year Baselines, Percentiles, 10-Yr Trend)
  recent_win <- as.integer(config$settings$recent_window_years %||% 15L)

  summary_tbl <- all_ind %>%
    dplyr::group_by(indicator_id, season, region, units, survey_status) %>%
    dplyr::group_modify(function(df, keys) {
      df <- dplyr::arrange(df, year)
      max_yr <- max(df$year)
      min_yr <- min(df$year)
      latest_val <- df$value[df$year == max_yr][1]

      lt_mean   <- mean(df$value, na.rm = TRUE)
      lt_median <- stats::median(df$value, na.rm = TRUE)
      lt_sd     <- stats::sd(df$value, na.rm = TRUE)

      rec_df <- dplyr::filter(df, year >= (max_yr - recent_win + 1L))
      rec_mean   <- mean(rec_df$value, na.rm = TRUE)
      rec_median <- stats::median(rec_df$value, na.rm = TRUE)

      # Empirical percentile (0-100)
      pct_rank <- round(mean(df$value <= latest_val, na.rm = TRUE) * 100, 1)
      rec_pct_diff <- if (!is.na(rec_mean) && rec_mean != 0) ((latest_val - rec_mean) / abs(rec_mean)) * 100 else NA_real_

      recent_status <- dplyr::case_when(
        keys$survey_status == "discontinued" ~ "Discontinued",
        is.na(rec_pct_diff) ~ "No recent baseline",
        rec_pct_diff >= 15  ~ "Above Recent Norm",
        rec_pct_diff <= -15 ~ "Below Recent Norm",
        TRUE                ~ "Near Recent Norm"
      )

      tr <- compute_trend_10yr(df$year, df$value)

      dplyr::tibble(
        start_year       = as.integer(min_yr),
        latest_year      = as.integer(max_yr),
        n_years          = nrow(df),
        latest_value     = latest_val,
        lt_mean          = lt_mean,
        lt_median        = lt_median,
        lt_sd            = lt_sd,
        recent_mean      = rec_mean,
        recent_median    = rec_median,
        hist_percentile  = pct_rank,
        recent_pct_diff  = round(rec_pct_diff, 1),
        recent_status    = recent_status,
        trend_10yr_slope = tr$slope,
        trend_direction  = tr$direction,
        is_current       = (max_yr >= report_year)
      )
    }) %>%
    dplyr::ungroup()

  # Run Automated QA/QC Completeness Assertions (fail-fast before writing outputs)
  validate_indicators(
    all_ind     = all_ind,
    summary_tbl = summary_tbl,
    wy_df       = wy_df,
    zoop_detail = zoop_detail,
    mvi_detail  = mvi_detail,
    veg_detail  = veg_detail,
    config      = config,
    data_mode   = data_mode
  )

  # Combine Provenance Table
  provenance_df <- dplyr::bind_rows(
    wy_res$provenance,
    dayflow_res$provenance,
    wq_res$provenance,
    zoop_res$provenance,
    fish_res$provenance,
    sacpass_res$provenance,
    veg_res$provenance
  )

  # Write lightweight tidy artifacts for Quarto & 1-click user CSV downloads
  readr::write_csv(all_ind,       file.path(out_dir, "indicators_all.csv"))
  readr::write_csv(summary_tbl,   file.path(out_dir, "indicator_summary.csv"))
  readr::write_csv(wy_df,         file.path(out_dir, "water_years.csv"))
  readr::write_csv(zoop_detail,   file.path(out_dir, "zooplankton_detail.csv"))
  readr::write_csv(mvi_detail,    file.path(out_dir, "microcystis_detail.csv"))
  readr::write_csv(veg_detail,    file.path(out_dir, "aquatic_veg_detail.csv"))
  jsonlite::write_json(
    list(
      report_year = report_year,
      generated_at = format(Sys.time(), "%Y-%m-%d %H:%M UTC", tz = "UTC"),
      streams = provenance_df
    ),
    path = file.path(out_dir, "provenance.json"),
    pretty = TRUE, auto_unbox = TRUE
  )

  list(
    report_year    = report_year,
    indicators_all = all_ind,
    summary        = summary_tbl,
    water_years    = wy_df,
    zoop_detail    = zoop_detail,
    mvi_detail     = mvi_detail,
    veg_detail     = veg_detail,
    provenance     = provenance_df
  )
}

#' Automated QA/QC Completeness Assertions on Processed Indicator Data
#'
#' Fails fast (throws an error before writing outputs or rendering Quarto) if any
#' configured indicator, required season, required region, or supporting detail
#' table is missing or empty.
validate_indicators <- function(all_ind, summary_tbl, wy_df, zoop_detail,
                                mvi_detail, veg_detail, config,
                                data_mode = "live") {
  # 1. No duplicate primary keys
  dups <- all_ind %>%
    dplyr::count(indicator_id, season, region, year) %>%
    dplyr::filter(n > 1L)
  if (nrow(dups) > 0L) {
    stop("QA FAILED: Duplicate (indicator_id, season, region, year) rows detected: ",
         paste(unique(dups$indicator_id), collapse = ", "), call. = FALSE)
  }

  # 2. All configured indicators present
  configured_ids <- names(config$indicators)
  if (identical(data_mode, "offline")) {
    required_ids <- setdiff(configured_ids, "edsm_dsm")
    if (!"edsm_dsm" %in% unique(all_ind$indicator_id)) {
      message("QA NOTE (offline mode): 'edsm_dsm' has no local offline snapshot and requires live deltafish / EDI edi.415.")
    }
  } else {
    required_ids <- configured_ids
  }

  missing_ids <- setdiff(required_ids, unique(all_ind$indicator_id))
  if (length(missing_ids) > 0L) {
    stop("QA FAILED: Missing required indicator(s): ",
         paste(missing_ids, collapse = ", "), call. = FALSE)
  }

  # 3. Every required indicator covers all configured seasons
  missing_seasons <- character(0)
  for (id in required_ids) {
    exp_seasons <- unlist(config$indicators[[id]]$seasons, use.names = FALSE)
    obs_seasons <- unique(all_ind$season[all_ind$indicator_id == id])
    miss <- setdiff(exp_seasons, obs_seasons)
    if (length(miss) > 0L) {
      missing_seasons <- c(missing_seasons, paste0(id, " [", paste(miss, collapse = "/"), "]"))
    }
  }
  if (length(missing_seasons) > 0L) {
    stop("QA FAILED: Missing required indicator-season component(s): ",
         paste(missing_seasons, collapse = ", "), call. = FALSE)
  }

  # 4. Every regional indicator covers all configured regions
  exp_regions <- vapply(config$regions, function(r) as.character(r$id), character(1))
  missing_regions <- character(0)
  for (id in required_ids) {
    if (isTRUE(config$indicators[[id]]$regional)) {
      obs_regions <- unique(all_ind$region[all_ind$indicator_id == id])
      miss <- setdiff(exp_regions, obs_regions)
      if (length(miss) > 0L) {
        missing_regions <- c(missing_regions, paste0(id, " [", paste(miss, collapse = "/"), "]"))
      }
    }
  }
  if (length(missing_regions) > 0L) {
    stop("QA FAILED: Missing required regional component(s): ",
         paste(missing_regions, collapse = ", "), call. = FALSE)
  }

  # 5. Supporting detail tables complete and non-empty
  req_valleys <- c("Sacramento Valley", "San Joaquin Valley")
  miss_valleys <- setdiff(req_valleys, unique(wy_df$valley))
  if (nrow(wy_df) == 0L || length(miss_valleys) > 0L) {
    stop("QA FAILED: Water year index table is incomplete (missing: ",
         paste(miss_valleys, collapse = ", "), ").", call. = FALSE)
  }

  req_seasons <- c("Winter", "Spring", "Summer", "Fall")
  if (nrow(zoop_detail) == 0L ||
      length(setdiff(req_seasons, unique(zoop_detail$season))) > 0L ||
      length(setdiff(exp_regions, unique(zoop_detail$region))) > 0L) {
    stop("QA FAILED: Zooplankton detail table is missing required season(s) or region(s).", call. = FALSE)
  }

  if (nrow(mvi_detail) == 0L) {
    stop("QA FAILED: Microcystis detail table is empty.", call. = FALSE)
  }

  miss_veg <- setdiff(c("Submerged", "Floating"), unique(veg_detail$veg_type))
  if (nrow(veg_detail) == 0L || length(miss_veg) > 0L) {
    stop("QA FAILED: Aquatic vegetation detail table is incomplete (missing: ",
         paste(miss_veg, collapse = ", "), ").", call. = FALSE)
  }

  # 6. Physical sanity checks
  bad_sal <- all_ind %>% dplyr::filter(indicator_id == "salinity", value < 0 | value > 40)
  if (nrow(bad_sal) > 0L) {
    warning("QA NOTE: Salinity values outside [0, 40] PSU detected (", nrow(bad_sal), " rows).")
  }

  message("QA PASSED (", data_mode, " mode): ", nrow(all_ind), " seasonal indicator records across ",
          dplyr::n_distinct(all_ind$indicator_id), " indicators (",
          nrow(summary_tbl), " series); all required components verified.")
  invisible(TRUE)
}

`%||%` <- function(a, b) if (!is.null(a)) a else b
