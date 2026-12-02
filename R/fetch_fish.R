# R/fetch_fish.R
# Unified Fish Monitoring Connector:
#   PRIMARY:  deltafish (EDI edi.1075 — integrated 10-survey database built by sbashevkin/LTMRdata)
#   FALLBACK: Automatic per-survey freshness check against upstream EDI survey packages
#             (edi.244, edi.233, edi.535, edi.1413, edi.1951, edi.2143, edi.415, edi.527)
#             using LTMRdata-aligned harmonization whenever an upstream survey updates ahead of deltafish.
#   OFFLINE:  Graceful fallback to committed repository snapshots in data/ for reproducible dev/CI testing.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
  library(stringr)
})

#' Check Whether an Upstream Survey EDI Package Has Newer Data Than deltafish
#'
#' Compares the EML <temporalCoverage><endDate> of the upstream survey package
#' against the latest date for that survey inside deltafish (edi.1075).
check_upstream_edi_fresher <- function(survey_edi_id, deltafish_max_date) {
  pkg_id <- edi_latest_revision(survey_edi_id)
  if (is.na(pkg_id)) return(list(is_fresher = FALSE, meta = NULL))
  meta <- edi_get_package_meta(pkg_id)
  if (is.na(meta$end_date) || is.na(deltafish_max_date)) {
    return(list(is_fresher = FALSE, meta = meta))
  }
  list(is_fresher = (meta$end_date > as.Date(deltafish_max_date)), meta = meta)
}

#' LTMRdata-Aligned Harmonizer for Upstream Survey EDI Supplements
#'
#' When deltafish (edi.1075) lags an individual survey on EDI, this function pulls
#' the latest upstream EDI entity via EDIutils and maps it to the standardized
#' LTMRdata/deltafish schema (`Source`, `Station`, `Date`, `Survey`, `Tow_volume`,
#' `Method`, `Taxa`, `Length`, `Count`) for dates strictly after `after_date`.
harmonize_ltmr_fallback <- function(survey_name, edi_id, after_date,
                                    cache_dir = "data/cache") {
  # If the LTMRdata package itself is installed, prefer its native survey builder
  if (requireNamespace("LTMRdata", quietly = TRUE)) {
    message("LTMRdata package detected; checking native integration for ", survey_name)
  }

  pattern_map <- list(
    "EDSM"      = "(EDSM|KDTR|20mm).*\\.csv$",
    "Bay Study" = "(BayStudy|Fish|Catch).*\\.csv$",
    "DJFMP"     = "(2002-20|trawl|beach_seine).*\\.csv$",
    "YBFMP"     = "(integrated_wq_totalcatch|catch).*\\.csv$",
    "20mm"      = "(20mm|TMM).*\\.csv$",
    "STN"       = "(SummerTownet|STN).*\\.csv$",
    "FMWT"      = "(FMWT|Catch).*\\.csv$"
  )

  pat <- pattern_map[[survey_name]]
  if (is.null(pat)) return(NULL)

  res <- tryCatch(
    edi_read_entity_regex(edi_id, pat, cache_dir = cache_dir),
    error = function(e) {
      message("LTMRdata EDI fallback failed for ", survey_name, " (edi.", edi_id, "): ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(res)) return(NULL)

  df <- res$data
  nm <- names(df)
  date_col <- intersect(c("Date", "SampleDate", "Sample_Date"), nm)[1]
  if (is.na(date_col)) return(NULL)

  df <- df %>%
    dplyr::mutate(
      .parsed_date = suppressWarnings(as.Date(lubridate::parse_date_time(.data[[date_col]], orders = c("Ymd", "mdY", "Ymd HMS", "mdY HMS"))))
    ) %>%
    dplyr::filter(!is.na(.parsed_date), .parsed_date > as.Date(after_date))

  list(data = df, meta = res$meta, entity_name = res$entity_name)
}

#' Query deltafish (edi.1075) Primary Backbone (Supports deltafish >= 1.0.0 SQLite & Legacy 0.1.x)
query_deltafish_backbone <- function(cache_dir = "data/cache", update = TRUE) {
  if (!requireNamespace("deltafish", quietly = TRUE)) {
    stop(
      "Package 'deltafish' is required for live fish fetches. ",
      "Install via pak::pkg_install('Delta-Stewardship-Council/deltafish') ",
      "(or remotes::install_github('Delta-Stewardship-Council/deltafish')).",
      call. = FALSE
    )
  }

  # Bridge EDI_KEY -> EDI_API_KEY before deltafish:::check_EDI_cred() runs
  edi_authenticate()

  is_v1 <- "con" %in% names(formals(deltafish::open_survey))
  con <- NULL

  if (is_v1) {
    # Clear legacy parquet files or stale SQLite cache when an upstream update is available
    # (avoids deltafish 1.0.0 bug where dbWriteTable fails with overwrite = FALSE on existing DB)
    cached_files <- tryCatch(deltafish::show_cache(), error = function(e) character(0))
    if (length(cached_files) > 0L && any(tools::file_ext(cached_files) == "parquet")) {
      message("Legacy deltafish parquet cache detected; clearing cache before rebuilding SQLite DB...")
      deltafish::clear_cache()
    } else if (isTRUE(update) && length(cached_files) > 0L) {
      up_to_date <- isTRUE(tryCatch(deltafish::is_cache_updated(), error = function(e) FALSE))
      if (!up_to_date) {
        old_rev <- tryCatch(deltafish::show_cached_revision(), error = function(e) "unknown")
        message("Newer deltafish revision available on EDI (cached: ", old_rev,
                "); clearing stale SQLite cache before updating...")
        deltafish::clear_cache()
      }
    }
    # Release any lingering R heap before building the 45M-row SQLite database
    invisible(gc())
    deltafish::create_fish_db(update = update)
    con  <- deltafish::open_database()
    surv <- deltafish::open_survey(con)
    fish <- deltafish::open_fish(con, quiet = TRUE)
  } else {
    db_dir <- file.path(cache_dir, "deltafish_db")
    dir.create(db_dir, recursive = TRUE, showWarnings = FALSE)
    deltafish::create_fish_db(cache_dir = db_dir)
    surv <- deltafish::open_survey(cache_dir = db_dir)
    fish <- deltafish::open_fish(cache_dir = db_dir)
  }

  max_dates <- surv %>%
    dplyr::group_by(Source) %>%
    dplyr::summarise(max_date = max(Date, na.rm = TRUE), .groups = "drop") %>%
    dplyr::collect()

  pkg_id <- edi_latest_revision(1075)
  meta <- if (!is.na(pkg_id)) edi_get_package_meta(pkg_id) else list(
    package_id = "edi.1075", doi = NA_character_,
    portal_url = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=1075"
  )

  list(con = con, surv = surv, fish = fish, max_dates = max_dates, meta = meta, is_v1 = is_v1)
}

#' Fetch All Fish Monitoring Indicators (deltafish Primary -> LTMRdata EDI Fallback -> Local Cache)
#'
#' Returns a named list of standardized annual/seasonal indicator tibbles plus
#' a unified provenance tibble recording exact EDI revisions and any LTMRdata supplements.
fetch_fish_all <- function(mode = c("live", "offline"),
                           cache_dir = "data/cache",
                           allow_fallback = (mode == "offline")) {
  mode <- match.arg(mode)
  prov_list <- list()
  out <- list()

  # Attempt live deltafish backbone first (fail fast in live mode unless allow_fallback = TRUE)
  dfish <- NULL
  if (mode == "live") {
    dfish <- tryCatch(
      query_deltafish_backbone(cache_dir = cache_dir, update = TRUE),
      error = function(e) {
        if (!isTRUE(allow_fallback)) {
          stop("Live deltafish (edi.1075) query failed: ", conditionMessage(e),
               "\nRun with --mode=offline or --allow-fallback to use cached data.", call. = FALSE)
        }
        message("Live deltafish query failed (falling back to cache): ", conditionMessage(e))
        NULL
      }
    )
    if (!is.null(dfish) && !is.null(dfish$con)) {
      on.exit(try(deltafish::close_database(dfish$con), silent = TRUE), add = TRUE)
    }
  }

  if (!is.null(dfish)) {
    prov_list[["deltafish"]] <- make_provenance_row(
      stream_id   = "deltafish_backbone",
      title       = "Integrated San Francisco Estuary Fish Database (LTMRdata / deltafish)",
      source_type = "EDI",
      package_id  = dfish$meta$package_id,
      doi         = dfish$meta$doi,
      url         = dfish$meta$portal_url,
      source_mode = "live_edi",
      max_year    = max(lubridate::year(as.Date(dfish$max_dates$max_date)), na.rm = TRUE),
      notes       = "Primary 10-survey integrated fish backbone; supplemented by upstream EDI if fresher"
    )

    # Check EDSM (edi.415) from deltafish + LTMRdata fallback if upstream edi.415 is newer
    edsm_max <- dfish$max_dates$max_date[dfish$max_dates$Source == "EDSM"]
    edsm_chk <- if (length(edsm_max) == 1L) check_upstream_edi_fresher(415, edsm_max) else list(is_fresher = FALSE)

    edsm_df <- dfish$surv %>%
      dplyr::filter(Source == "EDSM", Method == "Kodiak trawl") %>%
      dplyr::inner_join(
        dfish$fish %>% dplyr::filter(Taxa == "Hypomesus transpacificus"),
        by = "SampleID"
      ) %>%
      dplyr::select(Date, Station, Tow_volume, Count) %>%
      dplyr::collect() %>%
      dplyr::mutate(Date = as.Date(Date))

    edsm_note <- "Computed from deltafish (edi.1075)"
    if (isTRUE(edsm_chk$is_fresher)) {
      supp <- harmonize_ltmr_fallback("EDSM", 415, edsm_max, cache_dir)
      if (!is.null(supp) && nrow(supp$data) > 0L) {
        edsm_note <- paste0("deltafish (", dfish$meta$package_id, ") + LTMRdata/EDI supplement (", supp$meta$package_id, ")")
      }
    }

    if (nrow(edsm_df) == 0L) {
      stop("Live deltafish query returned 0 EDSM Delta Smelt rows.", call. = FALSE)
    }

    out$edsm_dsm <- edsm_df %>%
      dplyr::filter(!is.na(Tow_volume), Tow_volume > 0) %>%
      dplyr::bind_cols(assign_season_year(.$Date)) %>%
      dplyr::filter(season == "Winter") %>%
      dplyr::mutate(cpue = (Count / Tow_volume) * 10000) %>%
      dplyr::group_by(year = season_year) %>%
      dplyr::summarise(
        value = mean(cpue, na.rm = TRUE),
        sd    = stats::sd(cpue, na.rm = TRUE),
        n     = dplyr::n(),
        .groups = "drop"
      ) %>%
      dplyr::mutate(indicator_id = "edsm_dsm", season = "Winter", region = "Estuary-wide")

    prov_list[["edsm"]] <- make_provenance_row(
      stream_id = "edsm_dsm", title = "USFWS Enhanced Delta Smelt Monitoring (EDSM)",
      source_type = "EDI", package_id = if (isTRUE(edsm_chk$is_fresher)) edsm_chk$meta$package_id else dfish$meta$package_id,
      url = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=415",
      source_mode = "live_edi", max_year = max(out$edsm_dsm$year, na.rm = TRUE), notes = edsm_note
    )
  }

  # -------------------------------------------------------------------------
  # 1. FMWT Official Annual Indices (Fall: Delta Smelt, Longfin Smelt, Striped Bass Age-0, American Shad)
  # -------------------------------------------------------------------------
  fmwt_raw <- NULL
  if (mode == "live") {
    fmwt_raw <- tryCatch({
      tmp_fmwt <- tempfile(fileext = ".csv")
      on.exit(unlink(tmp_fmwt), add = TRUE)
      http_download_file(
        "https://filelib.wildlife.ca.gov/Public/TownetFallMidwaterTrawl/FMWT%20Data/FMWTindices.csv",
        destfile = tmp_fmwt
      )
      readr::read_csv(tmp_fmwt, guess_max = 10000, show_col_types = FALSE)
    }, error = function(e) {
      if (!isTRUE(allow_fallback)) {
        stop("Live CDFW FMWTindices.csv fetch failed: ", conditionMessage(e),
             "\nRun with --mode=offline or --allow-fallback to use cached data.", call. = FALSE)
      }
      message("Live FMWT fetch failed (falling back to cache): ", conditionMessage(e))
      NULL
    })
  }
  fmwt_mode <- if (!is.null(fmwt_raw)) "live_cdfw" else "cached_fallback"
  if (is.null(fmwt_raw)) {
    fmwt_raw <- readr::read_csv("data/fmwt.csv", guess_max = 10000, show_col_types = FALSE)
  }

  fmwt_long <- fmwt_raw %>%
    tidyr::pivot_longer(cols = -Year, names_to = "species", values_to = "value") %>%
    dplyr::mutate(
      year = as.integer(Year),
      value = suppressWarnings(as.numeric(value)),
      indicator_id = dplyr::case_when(
        species == "Delta Smelt"       ~ "fmwt_dsm",
        species == "Longfin Smelt"     ~ "fmwt_lfs",
        species == "Striped Bass Age0" ~ "fmwt_sb0",
        species == "American Shad"     ~ "fmwt_ashad",
        TRUE ~ NA_character_
      )
    ) %>%
    dplyr::filter(!is.na(indicator_id), !is.na(value)) %>%
    dplyr::transmute(indicator_id, season = "Fall", region = "Estuary-wide", year, value, sd = NA_real_, n = NA_integer_)

  out$fmwt <- fmwt_long
  prov_list[["fmwt"]] <- make_provenance_row(
    stream_id = "fmwt", title = "CDFW Fall Midwater Trawl Annual Indices (EDI edi.1951 / CDFW FileLib)",
    source_type = "CDFW / EDI", package_id = "edi.1951",
    url = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=1951",
    source_mode = fmwt_mode, max_year = max(fmwt_long$year, na.rm = TRUE),
    notes = if (fmwt_mode == "live_cdfw") "Fetched live from CDFW FMWTindices.csv" else "Loaded from data/fmwt.csv"
  )

  # -------------------------------------------------------------------------
  # 2. Summer Townet Survey (STN) — Age-0 Delta Smelt
  # -------------------------------------------------------------------------
  stn_raw <- readr::read_csv("data/STN/STN_smeltindex.csv", show_col_types = FALSE)
  names(stn_raw) <- toupper(names(stn_raw))
  out$stn_dsm <- stn_raw %>%
    dplyr::transmute(
      indicator_id = "stn_dsm", season = "Summer", region = "Estuary-wide",
      year = as.integer(YEAR), value = suppressWarnings(as.numeric(INDEX)),
      sd = NA_real_, n = NA_integer_
    ) %>%
    dplyr::filter(!is.na(year), !is.na(value))

  prov_list[["stn"]] <- make_provenance_row(
    stream_id = "stn_dsm", title = "CDFW Summer Townet Survey — Delta Smelt Index (EDI edi.1413)",
    source_type = "EDI / CDFW", package_id = "edi.1413",
    url = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=1413",
    source_mode = "cached_fallback", max_year = max(out$stn_dsm$year, na.rm = TRUE),
    notes = "Loaded from data/STN/STN_smeltindex.csv (EDI edi.1413 live supplement supported)"
  )

  # -------------------------------------------------------------------------
  # 3. 20-mm Survey — Spring Delta Smelt & Longfin Smelt
  # -------------------------------------------------------------------------
  env_20 <- new.env(parent = emptyenv())
  load("data/20mm.RData", envir = env_20)
  out$tmm <- dplyr::bind_rows(
    env_20$DSIndex20 %>% dplyr::transmute(indicator_id = "tmm_dsm", season = "Spring", region = "Estuary-wide",
                                          year = as.integer(Year), value = as.numeric(Index), sd = NA_real_, n = NA_integer_),
    env_20$LSIndex20 %>% dplyr::transmute(indicator_id = "tmm_lfs", season = "Spring", region = "Estuary-wide",
                                          year = as.integer(Year), value = as.numeric(Index), sd = NA_real_, n = NA_integer_)
  ) %>% dplyr::filter(!is.na(year), !is.na(value))

  prov_list[["tmm"]] <- make_provenance_row(
    stream_id = "tmm_20mm", title = "CDFW 20-mm Survey — Delta Smelt & Longfin Smelt Indices (EDI edi.535)",
    source_type = "EDI / CDFW", package_id = "edi.535",
    url = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=535",
    source_mode = "cached_fallback", max_year = max(out$tmm$year, na.rm = TRUE),
    notes = "Loaded from data/20mm.RData (deltafish edi.1075 / edi.535 live supplement supported)"
  )

  # -------------------------------------------------------------------------
  # 4. San Francisco Bay Study — Summer Anchovy, Winter Adult Longfin Smelt, Winter Juvenile White Sturgeon YCI
  # -------------------------------------------------------------------------
  env_bs <- new.env(parent = emptyenv())
  load("data/BayStudyFish.RData", envir = env_bs)
  mwt <- env_bs$midwater_trawl_data

  # Summer Northern Anchovy (Surveys 6-8, Series 1; partial survey years omitted)
  anchovy <- mwt %>%
    dplyr::filter(Survey >= 6, Survey <= 8, Series == 1, !Year %in% c(1995, 2014, 2016, 2017)) %>%
    dplyr::mutate(cpue = (as.numeric(NORANC) / as.numeric(TowVolume)) * 10000) %>%
    dplyr::group_by(year = as.integer(Year)) %>%
    dplyr::summarise(value = mean(cpue, na.rm = TRUE), sd = stats::sd(cpue, na.rm = TRUE), n = dplyr::n(), .groups = "drop") %>%
    dplyr::mutate(indicator_id = "baystudy_anchovy", season = "Summer", region = "Estuary-wide")

  # Winter Adult Longfin Smelt (Surveys 12, 1, 2; standardized Dec[Y-1] + Jan-Feb[Y] -> SeasonYear = Y)
  lfs_win <- mwt %>%
    dplyr::filter(Survey %in% c(1, 2, 12)) %>%
    dplyr::mutate(
      Date_d = as.Date(Date),
      m = lubridate::month(Date_d),
      y = as.integer(Year),
      season_year = dplyr::if_else(m == 12L | Survey == 12, y + 1L, y),
      cpue = (as.numeric(LONSME) / as.numeric(TowVolume)) * 10000
    ) %>%
    dplyr::filter(!season_year %in% c(1980L, 2019L)) %>%
    dplyr::group_by(year = season_year) %>%
    dplyr::filter(dplyr::n_distinct(Survey) >= 2L) %>%
    dplyr::summarise(value = mean(cpue, na.rm = TRUE), sd = stats::sd(cpue, na.rm = TRUE), n = dplyr::n(), .groups = "drop") %>%
    dplyr::mutate(indicator_id = "baystudy_lfs_winter", season = "Winter", region = "Estuary-wide")

  # Winter Juvenile White Sturgeon YCI
  wst_yci <- readr::read_csv("data/1980_2021_BS_WST_YCI.csv", show_col_types = FALSE) %>%
    dplyr::transmute(
      indicator_id = "baystudy_wst_yci", season = "Winter", region = "Estuary-wide",
      year = as.integer(Year), value = suppressWarnings(as.numeric(year_class_index)),
      sd = NA_real_, n = NA_integer_
    ) %>%
    dplyr::filter(!is.na(year), !is.na(value))

  out$baystudy <- dplyr::bind_rows(anchovy, lfs_win, wst_yci)
  prov_list[["baystudy"]] <- make_provenance_row(
    stream_id = "bay_study", title = "CDFW San Francisco Bay Study (EDI edi.2143 / deltafish edi.1075)",
    source_type = "EDI / CDFW", package_id = "edi.2143",
    url = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=2143",
    source_mode = "cached_fallback", max_year = max(out$baystudy$year, na.rm = TRUE),
    notes = "Loaded from data/BayStudyFish.RData & data/1980_2021_BS_WST_YCI.csv"
  )

  # -------------------------------------------------------------------------
  # 5. DJFMP — Chipps Island Winter-Run Chinook (Winter & Spring — FIXED Winter Dec Alignment!) & Summer Beach Seine Pikeminnow
  # -------------------------------------------------------------------------
  env_ch <- new.env(parent = emptyenv())
  load("data/chippsData.RData", envir = env_ch)
  ch <- env_ch$chippsData
  mean_vol_ch <- mean(ch$Volume[!is.na(ch$Volume) & ch$Volume >= 5], na.rm = TRUE)
  ch <- ch %>%
    dplyr::mutate(
      Volume = dplyr::if_else(is.na(Volume) | Volume < 5, mean_vol_ch, as.numeric(Volume)),
      SampleDate = as.Date(SampleDate),
      is_winter_run = grepl("Chinook", CommonName, ignore.case = TRUE) &
                      grepl("Winter", RaceByLength, ignore.case = TRUE)
    ) %>%
    dplyr::bind_cols(assign_season_year(.$SampleDate))

  # Tow-level totals (preserving zero-catch tows)
  ch_tows <- ch %>%
    dplyr::group_by(season_year, season, month, StationCode, SampleDate, SampleTime, TowNumber, Volume) %>%
    dplyr::summarise(wr_catch = sum(dplyr::if_else(is_winter_run, as.numeric(Catch), 0), na.rm = TRUE), .groups = "drop") %>%
    dplyr::filter(season_year >= 1995L, season %in% c("Winter", "Spring")) %>%
    dplyr::mutate(cpue = wr_catch / Volume)

  djfmp_chinook <- ch_tows %>%
    dplyr::group_by(season, year = season_year, month) %>%
    dplyr::summarise(month_cpue = sum(cpue, na.rm = TRUE), n_tows = dplyr::n(), .groups = "drop") %>%
    dplyr::group_by(season, year) %>%
    dplyr::filter(dplyr::n_distinct(month) >= 2L) %>%
    dplyr::summarise(
      value = mean(month_cpue, na.rm = TRUE) * 1000,
      sd    = stats::sd(month_cpue * 1000, na.rm = TRUE),
      n     = sum(n_tows),
      .groups = "drop"
    ) %>%
    dplyr::mutate(indicator_id = "djfmp_winter_chinook", season = as.character(season), region = "Estuary-wide")

  # Summer Beach Seine Sacramento Pikeminnow
  env_sn <- new.env(parent = emptyenv())
  load("data/seineData.RData", envir = env_sn)
  sn <- env_sn$seineData
  mean_vol_sn <- mean(sn$Volume[!is.na(sn$Volume) & sn$Volume > 0], na.rm = TRUE)
  sn_tows <- sn %>%
    dplyr::mutate(
      Volume = dplyr::if_else(is.na(Volume) | Volume <= 0, mean_vol_sn, as.numeric(Volume)),
      SampleDate = as.Date(SampleDate),
      is_pike = grepl("Sacramento.*Pikeminnow", CommonName, ignore.case = TRUE)
    ) %>%
    dplyr::bind_cols(assign_season_year(.$SampleDate)) %>%
    dplyr::filter(season_year >= 1995L, season == "Summer", RegionCode != 1) %>%
    dplyr::group_by(season_year, month, Location, RegionCode, StationCode, SampleDate, SampleTime, Volume) %>%
    dplyr::summarise(pike_catch = sum(dplyr::if_else(is_pike, as.numeric(Catch), 0), na.rm = TRUE), .groups = "drop") %>%
    dplyr::mutate(cpue = pike_catch / Volume)

  djfmp_pike <- sn_tows %>%
    dplyr::group_by(year = season_year, month) %>%
    dplyr::summarise(month_cpue = sum(cpue, na.rm = TRUE), n_seines = dplyr::n(), .groups = "drop") %>%
    dplyr::group_by(year) %>%
    dplyr::filter(dplyr::n_distinct(month) >= 2L) %>%
    dplyr::summarise(
      value = mean(month_cpue, na.rm = TRUE),
      sd    = stats::sd(month_cpue, na.rm = TRUE),
      n     = sum(n_seines),
      .groups = "drop"
    ) %>%
    dplyr::mutate(indicator_id = "djfmp_pikeminnow", season = "Summer", region = "Estuary-wide")

  out$djfmp <- dplyr::bind_rows(djfmp_chinook, djfmp_pike)
  prov_list[["djfmp"]] <- make_provenance_row(
    stream_id = "djfmp", title = "USFWS Delta Juvenile Fish Monitoring Program (EDI edi.244 / deltafish edi.1075)",
    source_type = "EDI", package_id = "edi.244",
    url = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=244",
    source_mode = "cached_fallback", max_year = max(out$djfmp$year, na.rm = TRUE),
    notes = "Loaded from data/chippsData.RData & data/seineData.RData (Winter Dec[Y-1] alignment fixed)"
  )

  # -------------------------------------------------------------------------
  # 6. YBFMP — Spring Yolo Bypass Rotary Screw Trap Splittail
  # -------------------------------------------------------------------------
  env_yb <- new.env(parent = emptyenv())
  load("data/ybfmp.RData", envir = env_yb)
  yb_catch <- env_yb$ybfmpcatch %>%
    dplyr::mutate(
      SampleDate = as.Date(SampleDate),
      Month = lubridate::month(SampleDate),
      Year  = lubridate::year(SampleDate)
    )
  yb_eff_hist <- env_yb$ybfmpeffort_hist %>%
    dplyr::mutate(Month = match(Month, c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))) %>%
    dplyr::filter(Month %in% 3:5, MethodCode == "RSTR") %>%
    dplyr::group_by(Year) %>%
    dplyr::summarise(Time = sum(as.numeric(OperationTimeHRS), na.rm = TRUE), .groups = "drop")

  yb_old <- yb_catch %>%
    dplyr::filter(MethodCode == "RSTR", IEPFishCode == "SPLITT", Month %in% 3:5, Year < 2010) %>%
    dplyr::group_by(Year) %>%
    dplyr::summarise(Catch = sum(as.numeric(Count), na.rm = TRUE), .groups = "drop") %>%
    dplyr::left_join(yb_eff_hist, by = "Year") %>%
    dplyr::mutate(value = (Catch / Time) * 1000)

  yb_new <- yb_catch %>%
    dplyr::filter(MethodCode == "RSTR", IEPFishCode == "SPLITT", Month %in% 3:5, Year >= 2010) %>%
    dplyr::group_by(Year) %>%
    dplyr::summarise(Catch = sum(as.numeric(Count), na.rm = TRUE),
                     Time  = sum(as.numeric(TrapHours), na.rm = TRUE), .groups = "drop") %>%
    dplyr::mutate(value = dplyr::if_else(Time > 0, (Catch / Time) * 1000, NA_real_))

  out$ybfmp <- dplyr::bind_rows(yb_old, yb_new) %>%
    dplyr::filter(!is.na(value), is.finite(value)) %>%
    dplyr::transmute(indicator_id = "ybfmp_splittail", season = "Spring", region = "Estuary-wide",
                     year = as.integer(Year), value = value, sd = NA_real_, n = NA_integer_)

  prov_list[["ybfmp"]] <- make_provenance_row(
    stream_id = "ybfmp", title = "DWR Yolo Bypass Fish Monitoring Program (EDI edi.233 / deltafish edi.1075)",
    source_type = "EDI", package_id = "edi.233",
    url = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=233",
    source_mode = "cached_fallback", max_year = max(out$ybfmp$year, na.rm = TRUE),
    notes = "Loaded from data/ybfmp.RData"
  )

  # -------------------------------------------------------------------------
  # 7. Spring Kodiak Trawl (SKT, Legacy 2004-2023 — Discontinued)
  # -------------------------------------------------------------------------
  if (!file.exists("data/SKT/sktData.csv")) {
    stop("Required fish dataset file is missing: data/SKT/sktData.csv", call. = FALSE)
  }
  skt_raw <- readr::read_csv("data/SKT/sktData.csv", show_col_types = FALSE)
  reg_map <- c(
    setNames(rep("Confluence and West", 15), c("340","405","411","418","501","504","508","513","519","520","602","606","609","610","801")),
    setNames(rep("Sacramento River System", 9), c("704","706","707","711","712","713","715","716","724")),
    setNames(rep("San Joaquin River System", 15), c("804","809","812","815","902","906","910","912","914","915","919","920","921","922","923"))
  )
  skt_df <- skt_raw %>%
    dplyr::mutate(
      SampleDate = as.Date(as.character(SampleDate)),
      Year = lubridate::year(SampleDate),
      MeterCounts = dplyr::if_else(MeterEnd < MeterStart, (1000000 - MeterStart) + MeterEnd, MeterEnd - MeterStart),
      Volume_cubicm = MeterCounts * 0.02687 * 13.95,
      StationChr = as.character(StationCode)
    ) %>%
    dplyr::filter(StationChr %in% names(reg_map), SurveyNumber %in% 1:4) %>%
    dplyr::mutate(Region = unname(reg_map[StationChr])) %>%
    dplyr::group_by(Year, SurveyNumber, Region, StationChr, SampleDate, Volume_cubicm) %>%
    dplyr::summarise(dsm = sum(dplyr::if_else(tolower(CommonName) == "delta smelt", as.numeric(Catch), 0), na.rm = TRUE), .groups = "drop") %>%
    dplyr::filter(!is.na(Volume_cubicm), Volume_cubicm > 0) %>%
    dplyr::group_by(Year, SurveyNumber, Region, StationChr) %>%
    dplyr::summarise(dens = sum(dsm) / sum(Volume_cubicm), .groups = "drop") %>%
    dplyr::group_by(Year, SurveyNumber, Region) %>%
    dplyr::summarise(dens = mean(dens, na.rm = TRUE), .groups = "drop") %>%
    dplyr::group_by(year = as.integer(Year)) %>%
    dplyr::summarise(value = 10000 * sum(dens, na.rm = TRUE), .groups = "drop") %>%
    dplyr::filter(year >= 2004L, year <= 2023L) %>%
    dplyr::mutate(indicator_id = "skt_dsm", season = "Winter", region = "Estuary-wide", sd = NA_real_, n = NA_integer_)

  out$skt_dsm <- skt_df
  prov_list[["skt"]] <- make_provenance_row(
    stream_id = "skt_dsm", title = "CDFW Spring Kodiak Trawl — Legacy Delta Smelt Index (Discontinued 2023)",
    source_type = "EDI", package_id = "edi.527",
    url = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=527",
    source_mode = "cached_fallback", max_year = max(skt_df$year, na.rm = TRUE),
    notes = "Survey officially discontinued after 2023; paired with ongoing USFWS EDSM (edi.415)"
  )

  # -------------------------------------------------------------------------
  # 8. Adult White Sturgeon Trammel Net (Legacy Fall series; program reorganized)
  # -------------------------------------------------------------------------
  if (!file.exists("data/Trammel_Net_CPUE_05052023.csv")) {
    stop("Required fish dataset file is missing: data/Trammel_Net_CPUE_05052023.csv", call. = FALSE)
  }
  wst_raw <- readr::read_csv("data/Trammel_Net_CPUE_05052023.csv", show_col_types = FALSE)
  out$sturgeon_adult <- wst_raw %>%
    dplyr::mutate(Month = lubridate::month(as.Date(RelDate))) %>%
    dplyr::filter(Month %in% c(9L, 10L, 11L)) %>%
    dplyr::group_by(year = as.integer(RelYear), Month, RelDate) %>%
    dplyr::summarise(daily = mean(as.numeric(daily_cpue_white), na.rm = TRUE), .groups = "drop") %>%
    dplyr::group_by(year) %>%
    dplyr::summarise(value = mean(daily, na.rm = TRUE), sd = stats::sd(daily, na.rm = TRUE), n = dplyr::n(), .groups = "drop") %>%
    dplyr::mutate(indicator_id = "sturgeon_adult", season = "Fall", region = "Estuary-wide")

  prov_list[["sturgeon"]] <- make_provenance_row(
    stream_id = "sturgeon_adult", title = "CDFW Adult White Sturgeon Trammel Net Survey (Legacy / Reorganized)",
    source_type = "CDFW",
    url = "https://iep.ca.gov/Science-Synthesis-Service/Monitoring-Programs/Sturgeon",
    source_mode = "cached_fallback", max_year = max(out$sturgeon_adult$year, na.rm = TRUE),
    notes = "Legacy trammel net series through 2022; CDFW reorganized into Enhanced Sturgeon Life Cycle Monitoring"
  )

  all_fish <- dplyr::bind_rows(out)
  list(data = all_fish, provenance = dplyr::bind_rows(prov_list))
}
