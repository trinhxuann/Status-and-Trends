# R/fetch_water_quality.R
# Discrete Water Quality & Microcystis Visual Index (MVI) connector.
# Primary: EDI discretewq (edi.731) + live EMP DWQ (edi.458) + STN (edi.1413) MVI.
# Standardizes canonical indicator IDs: secchi, temp, chla, salinity (PSS-78), mvi.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
})

#' Harmonize EMP Long-Format Discrete Water Quality CSV (edi.458 schema)
harmonize_emp_dwq <- function(emp_raw, stations_df) {
  nm <- names(emp_raw)

  # Handle newer long format (Station, Date, Analyte, Result_Value) vs older wide format
  if (all(c("Station", "Date", "Analyte", "Result_Value") %in% nm)) {
    wq_long <- emp_raw %>%
      dplyr::filter(Analyte %in% c(
        "Secchi Depth", "Water Temperature", "Chlorophyll a",
        "Specific Conductance", "MVI"
      )) %>%
      dplyr::transmute(
        station = as.character(Station),
        date    = as.Date(Date),
        indicator_id = dplyr::case_when(
          Analyte == "Secchi Depth"         ~ "secchi",
          Analyte == "Water Temperature"    ~ "temp",
          Analyte == "Chlorophyll a"        ~ "chla",
          Analyte == "Specific Conductance" ~ "salinity",
          Analyte == "MVI"                  ~ "mvi",
          TRUE ~ NA_character_
        ),
        raw_value = suppressWarnings(as.numeric(Result_Value))
      ) %>%
      dplyr::mutate(
        value = dplyr::if_else(indicator_id == "salinity", ec_to_salinity_pss78(raw_value), raw_value)
      ) %>%
      dplyr::select(station, date, indicator_id, value)
  } else {
    # Wide format (e.g. discretewq or pre-2024 EMP)
    sc_col <- intersect(c("SpCndSurface", "Conductivity", "SpecificConductance"), nm)[1]
    sal_col <- intersect(c("Salinity", "SalSurf"), nm)[1]
    sec_col <- intersect(c("Secchi", "SecchiDepth"), nm)[1]
    tmp_col <- intersect(c("WaterTempSurface", "Temperature"), nm)[1]
    chl_col <- intersect(c("Chla", "Chlorophyll"), nm)[1]
    mvi_col <- intersect(c("Microcystis", "MVI"), nm)[1]

    base_df <- dplyr::tibble(
      station = as.character(emp_raw$Station),
      date    = as.Date(emp_raw$Date),
      secchi  = if (!is.na(sec_col)) suppressWarnings(as.numeric(emp_raw[[sec_col]])) else NA_real_,
      temp    = if (!is.na(tmp_col)) suppressWarnings(as.numeric(emp_raw[[tmp_col]])) else NA_real_,
      chla    = if (!is.na(chl_col)) suppressWarnings(as.numeric(emp_raw[[chl_col]])) else NA_real_,
      salinity = if (!is.na(sal_col)) {
        suppressWarnings(as.numeric(emp_raw[[sal_col]]))
      } else if (!is.na(sc_col)) {
        ec_to_salinity_pss78(emp_raw[[sc_col]])
      } else {
        NA_real_
      },
      mvi     = if (!is.na(mvi_col)) suppressWarnings(as.numeric(emp_raw[[mvi_col]])) else NA_real_
    )

    wq_long <- base_df %>%
      tidyr::pivot_longer(cols = c(secchi, temp, chla, salinity, mvi),
                          names_to = "indicator_id", values_to = "value")
  }

  emp_stns <- stations_df %>%
    dplyr::filter(source %in% c("EMP_WQ", "EMP")) %>%
    dplyr::group_by(station) %>%
    dplyr::summarise(
      latitude  = mean(latitude, na.rm = TRUE),
      longitude = mean(longitude, na.rm = TRUE),
      .groups   = "drop"
    )

  wq_long %>%
    dplyr::filter(!is.na(date), !is.na(value), !is.na(indicator_id),
                  !grepl("^(NZ)?EZ", station, ignore.case = TRUE)) %>%
    dplyr::left_join(emp_stns, by = "station") %>%
    dplyr::filter(!is.na(longitude)) %>%
    dplyr::mutate(region = assign_region_lon(longitude)) %>%
    dplyr::bind_cols(assign_season_year(.$date))
}

#' Fetch Discrete Water Quality & Microcystis Data (Live EDI; Fail-Fast in Live Mode by Default)
fetch_water_quality <- function(mode = c("live", "offline"),
                                fallback_emp = "data/DWQ_DWR_EDI_2025.csv",
                                stations_csv = "data/lookup/stations_regions.csv",
                                cache_dir = "data/cache",
                                allow_fallback = (mode == "offline")) {
  mode <- match.arg(mode)
  stations_df <- readr::read_csv(stations_csv, show_col_types = FALSE)
  prov_rows <- list()

  wq_df <- NULL

  if (mode == "live") {
    # Pull latest EMP DWQ directly from EDI edi.458 (canonical source for IEP report)
    live_emp <- tryCatch(
      edi_read_entity_regex(458, "(EMP_DWQ|DWQ).*\\.csv$", cache_dir = cache_dir),
      error = function(e) {
        message("Live EDI edi.458 fetch failed: ", conditionMessage(e))
        NULL
      }
    )

    if (!is.null(live_emp)) {
      wq_df <- harmonize_emp_dwq(live_emp$data, stations_df) %>%
        dplyr::mutate(source = "EMP")

      prov_rows[[1]] <- make_provenance_row(
        stream_id   = "water_quality_emp",
        title       = "DWR Environmental Monitoring Program — Discrete Water Quality",
        source_type = "EDI",
        package_id  = live_emp$meta$package_id,
        doi         = live_emp$meta$doi,
        url         = live_emp$meta$portal_url,
        source_mode = "live_edi",
        max_year    = max(wq_df$season_year, na.rm = TRUE),
        notes       = paste("Entity:", live_emp$entity_name)
      )

      # Supplement Summer Microcystis from STN (edi.1413) if available
      live_stn <- tryCatch(
        edi_read_entity_regex(1413, "(SummerTownet|STN|CatchPerTow).*\\.csv$", cache_dir = cache_dir),
        error = function(e) NULL
      )
      if (!is.null(live_stn) && "Microcystis" %in% names(live_stn$data)) {
        stn_stns <- stations_df %>%
          dplyr::filter(source == "TNS") %>%
          dplyr::group_by(station) %>%
          dplyr::summarise(latitude = mean(latitude, na.rm = TRUE),
                           longitude = mean(longitude, na.rm = TRUE), .groups = "drop")

        stn_mvi <- live_stn$data %>%
          dplyr::transmute(
            station = as.character(StationCode),
            date    = suppressWarnings(as.Date(lubridate::parse_date_time(SampleDate, orders = c("mdY", "Ymd")))),
            indicator_id = "mvi",
            value   = suppressWarnings(as.numeric(Microcystis)),
            source  = "TNS"
          ) %>%
          dplyr::filter(!is.na(date), !is.na(value)) %>%
          dplyr::left_join(stn_stns, by = "station") %>%
          dplyr::filter(!is.na(longitude)) %>%
          dplyr::mutate(region = assign_region_lon(longitude)) %>%
          dplyr::bind_cols(assign_season_year(.$date))

        wq_df <- dplyr::bind_rows(wq_df, stn_mvi)
        prov_rows[[2]] <- make_provenance_row(
          stream_id   = "microcystis_stn",
          title       = "CDFW Summer Townet Survey — Microcystis Visual Index",
          source_type = "EDI",
          package_id  = live_stn$meta$package_id,
          doi         = live_stn$meta$doi,
          url         = live_stn$meta$portal_url,
          source_mode = "live_edi",
          max_year    = max(stn_mvi$season_year, na.rm = TRUE),
          notes       = paste("Entity:", live_stn$entity_name)
        )
      }
    } else if (!allow_fallback) {
      stop("Live EDI water quality fetch failed and fallback disabled.")
    }
  }

  if (is.null(wq_df)) {
    emp_raw <- readr::read_csv(fallback_emp, guess_max = 100000, show_col_types = FALSE)
    wq_df <- harmonize_emp_dwq(emp_raw, stations_df) %>%
      dplyr::mutate(source = "EMP")

    prov_rows[[1]] <- make_provenance_row(
      stream_id   = "water_quality_emp",
      title       = "DWR Environmental Monitoring Program — Discrete Water Quality (EDI edi.458)",
      source_type = "EDI",
      package_id  = "edi.458 (cached 2025)",
      url         = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=458",
      source_mode = "cached_fallback",
      max_year    = max(wq_df$season_year, na.rm = TRUE),
      notes       = paste("Loaded from local cache:", fallback_emp)
    )
  }

  list(data = wq_df, provenance = dplyr::bind_rows(prov_rows))
}
