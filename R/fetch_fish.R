# R/fetch_fish.R
# Unified Live Fish Monitoring Connector:
#   PRIMARY:  deltafish (EDI edi.1075 — integrated 10-survey database built by sbashevkin/LTMRdata)
#             powers EDSM, SKT (through final 2023 season), 20-mm (DSM & LFS), STN extension,
#             San Francisco Bay Study (Anchovy, Winter LFS, White Sturgeon YCI extension),
#             and DJFMP Beach Seine Pikeminnow.
#   DIRECT:   Upstream EDI packages edi.244 (DJFMP Chipps Island unmarked Winter-Run Chinook),
#             edi.233 (YBFMP Spring Splittail), edi.415 (EDSM Kodiak Trawl fresher supplement),
#             and CDFW FileLib (official FMWTindices.csv).
#   STATIC:   Adult White Sturgeon trammel net (frozen 1968-2022 legacy series; program reorganized).
#   OFFLINE:  Graceful fallback to committed repository snapshots in data/ for --mode=offline.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
  library(stringr)
})

# Canonical core station lists (matching official CDFW/USFWS index protocols)
BAYSTUDY_SERIES1_STNS <- c(
  "101","102","103","104","105","106","107","108","109","110",
  "211","212","213","214","215","216",
  "317","318","319","320","321","322","323","324","325","326",
  "427","428","429","430","431","432","433",
  "534","535","736","837"
)

TMM_CORE_STNS <- c(
  "346","345","344","343","342","340","323","405","418","411",
  "602","501","504","519","606","609","610","508","513","520",
  "801","804","703","704","706","705","707","809","812","815",
  "901","902","906","919","910","912","914","915","918","711","716"
)

SKT_REG_MAP <- c(
  stats::setNames(rep("Confluence and West", 15),
                  c("340","405","411","418","501","504","508","513","519","520","602","606","609","610","801")),
  stats::setNames(rep("Sacramento River System", 9),
                  c("704","706","707","711","712","713","715","716","724")),
  stats::setNames(rep("San Joaquin River System", 15),
                  c("804","809","812","815","902","906","910","912","914","915","919","920","921","922","923"))
)

#' Check Whether an Upstream Survey EDI Package Has Newer Data Than deltafish
check_upstream_edi_fresher <- function(survey_edi_id, deltafish_max_date) {
  pkg_id <- edi_latest_revision(survey_edi_id)
  if (is.na(pkg_id)) return(list(is_fresher = FALSE, meta = NULL))
  meta <- edi_get_package_meta(pkg_id)
  if (is.na(meta$end_date) || is.na(deltafish_max_date)) {
    return(list(is_fresher = FALSE, meta = meta))
  }
  list(is_fresher = (meta$end_date > as.Date(deltafish_max_date)), meta = meta)
}

#' Pull and Harmonize Newer EDSM Kodiak Trawl Rows Directly From EDI edi.415
#'
#' When upstream edi.415 has dates strictly newer than deltafish (edi.1075),
#' downloads EDSM_KDTR.csv (selecting only the 5 needed columns) and maps it to
#' the exact (Date, Station, Tow_volume, Count) schema for direct binding.
supplement_edsm_from_edi415 <- function(after_date, cache_dir = "data/cache") {
  res <- tryCatch(
    edi_read_entity_regex(
      identifier   = 415,
      name_pattern = "^EDSM_KDTR\\.csv$",
      cache_dir    = cache_dir,
      col_select   = c("SampleDate", "StationCode", "Volume", "CommonName", "Count")
    ),
    error = function(e) {
      message("Upstream EDI edi.415 EDSM supplement failed: ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(res) || nrow(res$data) == 0L) return(NULL)

  df <- res$data %>%
    dplyr::mutate(
      Date       = suppressWarnings(as.Date(lubridate::parse_date_time(SampleDate, orders = c("Ymd", "mdY")))),
      Station    = as.character(StationCode),
      Tow_volume = suppressWarnings(as.numeric(Volume)),
      is_dsm     = grepl("Delta Smelt", CommonName, ignore.case = TRUE),
      cnt        = dplyr::if_else(is_dsm, suppressWarnings(as.numeric(Count)), 0)
    ) %>%
    dplyr::filter(!is.na(Date), Date > as.Date(after_date), !is.na(Tow_volume), Tow_volume > 0) %>%
    dplyr::group_by(Date, Station, Tow_volume) %>%
    dplyr::summarise(Count = sum(cnt, na.rm = TRUE), .groups = "drop")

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

#' Fetch All Fish Monitoring Indicators (Live deltafish + Direct EDI + CDFW -> Offline Fallback)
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
      notes       = "Primary 10-survey integrated fish backbone powering EDSM, SKT, 20-mm, STN extension, Bay Study, and DJFMP Beach Seine"
    )

    # -------------------------------------------------------------------------
    # 0. USFWS EDSM — Winter Delta Smelt (deltafish + real edi.415 supplement)
    # -------------------------------------------------------------------------
    edsm_max <- dfish$max_dates$max_date[dfish$max_dates$Source == "EDSM"]
    edsm_chk <- if (length(edsm_max) == 1L) check_upstream_edi_fresher(415, edsm_max) else list(is_fresher = FALSE)

    edsm_surv <- dfish$surv %>%
      dplyr::filter(Source == "EDSM", Method == "Kodiak trawl") %>%
      dplyr::select(SampleID, Date, Station, Tow_volume) %>%
      dplyr::collect() %>%
      dplyr::mutate(Date = as.Date(Date), Station = as.character(Station))

    edsm_dsm_cnt <- dfish$fish %>%
      dplyr::filter(Taxa == "Hypomesus transpacificus") %>%
      dplyr::group_by(SampleID) %>%
      dplyr::summarise(Count = sum(Count, na.rm = TRUE), .groups = "drop") %>%
      dplyr::collect()

    edsm_df <- edsm_surv %>%
      dplyr::left_join(edsm_dsm_cnt, by = "SampleID") %>%
      dplyr::transmute(Date, Station, Tow_volume, Count = dplyr::coalesce(as.numeric(Count), 0))

    edsm_note <- paste0("Computed live from deltafish (", dfish$meta$package_id, ")")
    edsm_pkg  <- dfish$meta$package_id
    if (isTRUE(edsm_chk$is_fresher)) {
      supp <- supplement_edsm_from_edi415(edsm_max, cache_dir = cache_dir)
      if (!is.null(supp) && nrow(supp$data) > 0L) {
        edsm_df   <- dplyr::bind_rows(edsm_df, supp$data)
        edsm_pkg  <- supp$meta$package_id
        edsm_note <- paste0("deltafish (", dfish$meta$package_id, ") + EDI edi.415 supplement (",
                            supp$meta$package_id, ", +", nrow(supp$data), " tows)")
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
      stream_id   = "edsm_dsm",
      title       = "USFWS Enhanced Delta Smelt Monitoring (EDSM)",
      source_type = "EDI",
      package_id  = edsm_pkg,
      doi         = dfish$meta$doi,
      url         = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=415",
      source_mode = "live_edi",
      max_year    = max(out$edsm_dsm$year, na.rm = TRUE),
      notes       = edsm_note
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
    stream_id   = "fmwt",
    title       = "CDFW Fall Midwater Trawl Annual Indices (EDI edi.1951 / CDFW FileLib)",
    source_type = "CDFW / EDI",
    package_id  = "edi.1951",
    url         = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=1951",
    source_mode = fmwt_mode,
    max_year    = max(fmwt_long$year, na.rm = TRUE),
    notes       = if (fmwt_mode == "live_cdfw") "Fetched live from CDFW FMWTindices.csv" else "Loaded from data/fmwt.csv"
  )

  # -------------------------------------------------------------------------
  # 2. Summer Townet Survey (STN) — Age-0 Delta Smelt
  #    Official CDFW volume-weighted baseline (1959-2025) + live deltafish auto-extension
  # -------------------------------------------------------------------------
  stn_raw <- readr::read_csv("data/STN/STN_smeltindex.csv", show_col_types = FALSE)
  names(stn_raw) <- toupper(names(stn_raw))
  stn_base <- stn_raw %>%
    dplyr::transmute(
      indicator_id = "stn_dsm", season = "Summer", region = "Estuary-wide",
      year = as.integer(YEAR), value = suppressWarnings(as.numeric(INDEX)),
      sd = NA_real_, n = NA_integer_
    ) %>%
    dplyr::filter(!is.na(year), !is.na(value))

  stn_mode <- "cached_fallback"
  stn_pkg  <- "edi.1413"
  stn_note <- "Loaded from official CDFW baseline data/STN/STN_smeltindex.csv"

  if (!is.null(dfish)) {
    stn_surv <- dfish$surv %>%
      dplyr::filter(Source == "STN", Survey %in% 1:2) %>%
      dplyr::select(SampleID, Date, Survey, Station) %>%
      dplyr::collect() %>%
      dplyr::mutate(year = as.integer(lubridate::year(as.Date(Date))))

    stn_dsm_f <- dfish$fish %>%
      dplyr::filter(Taxa == "Hypomesus transpacificus") %>%
      dplyr::group_by(SampleID) %>%
      dplyr::summarise(Count = sum(Count, na.rm = TRUE), .groups = "drop") %>%
      dplyr::collect()

    stn_df <- stn_surv %>%
      dplyr::left_join(stn_dsm_f, by = "SampleID") %>%
      dplyr::mutate(Count = dplyr::coalesce(as.numeric(Count), 0)) %>%
      dplyr::group_by(year, Survey, Station) %>%
      dplyr::summarise(c_mean = mean(Count, na.rm = TRUE), .groups = "drop") %>%
      dplyr::group_by(year) %>%
      dplyr::summarise(df_val = mean(c_mean, na.rm = TRUE), .groups = "drop")

    ovlp <- dplyr::inner_join(stn_df, stn_base, by = "year") %>%
      dplyr::filter(df_val > 0, value > 0)
    cal_ratio <- if (nrow(ovlp) > 0L) stats::median(ovlp$value / ovlp$df_val, na.rm = TRUE) else 3.39

    max_base_yr <- max(stn_base$year, na.rm = TRUE)
    stn_ext <- stn_df %>%
      dplyr::filter(year > max_base_yr) %>%
      dplyr::transmute(
        indicator_id = "stn_dsm", season = "Summer", region = "Estuary-wide",
        year = as.integer(year),
        value = round(df_val * cal_ratio, 2),
        sd = NA_real_, n = NA_integer_
      )
    if (nrow(stn_ext) > 0L) {
      stn_base <- dplyr::bind_rows(stn_base, stn_ext)
    }
    stn_mode <- "live_edi"
    stn_pkg  <- dfish$meta$package_id
    stn_note <- paste0("Official CDFW weighted index (1959-", max_base_yr,
                       ") verified & auto-extended live via deltafish (", dfish$meta$package_id, ")")
  }

  out$stn_dsm <- stn_base
  prov_list[["stn"]] <- make_provenance_row(
    stream_id   = "stn_dsm",
    title       = "CDFW Summer Townet Survey — Delta Smelt Index (EDI edi.1413 / deltafish)",
    source_type = "EDI / CDFW",
    package_id  = stn_pkg,
    doi         = if (!is.null(dfish)) dfish$meta$doi else NA_character_,
    url         = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=1413",
    source_mode = stn_mode,
    max_year    = max(out$stn_dsm$year, na.rm = TRUE),
    notes       = stn_note
  )

  # -------------------------------------------------------------------------
  # 3. 20-mm Survey — Spring Delta Smelt & Longfin Smelt (Live from deltafish -> Offline fallback)
  # -------------------------------------------------------------------------
  if (!is.null(dfish)) {
    tmm_surv <- dfish$surv %>%
      dplyr::filter(Source == "20mm") %>%
      dplyr::select(SampleID, Date, Survey, Station, Tow_volume) %>%
      dplyr::collect() %>%
      dplyr::mutate(
        Year       = as.integer(lubridate::year(as.Date(Date))),
        StationChr = as.character(Station)
      ) %>%
      dplyr::filter(StationChr %in% TMM_CORE_STNS, !is.na(Tow_volume), Tow_volume > 0)

    # Longfin Smelt (Surveys 1-4 geometric mean sum)
    tmm_lfs_cnt <- dfish$fish %>%
      dplyr::filter(Taxa == "Spirinchus thaleichthys", is.na(Length) | Length < 60) %>%
      dplyr::group_by(SampleID) %>%
      dplyr::summarise(Count = sum(Count, na.rm = TRUE), .groups = "drop") %>%
      dplyr::collect()

    tmm_lfs <- tmm_surv %>%
      dplyr::filter(Survey %in% 1:4) %>%
      dplyr::left_join(tmm_lfs_cnt, by = "SampleID") %>%
      dplyr::mutate(cpue = (dplyr::coalesce(as.numeric(Count), 0) / Tow_volume) * 10000) %>%
      dplyr::group_by(Year, Survey, StationChr) %>%
      dplyr::summarise(cpue = mean(cpue, na.rm = TRUE), .groups = "drop") %>%
      dplyr::group_by(Year, Survey) %>%
      dplyr::summarise(gm = 10^mean(log10(cpue + 1), na.rm = TRUE) - 1, .groups = "drop") %>%
      dplyr::group_by(year = as.integer(Year)) %>%
      dplyr::summarise(value = sum(gm, na.rm = TRUE), .groups = "drop") %>%
      dplyr::mutate(indicator_id = "tmm_lfs", season = "Spring", region = "Estuary-wide",
                    sd = NA_real_, n = NA_integer_)

    # Delta Smelt (4 surveys bracketing 20 mm mean length; fallback Surveys 3-6 in zero-catch years)
    tmm_dsm_len <- dfish$fish %>%
      dplyr::filter(Taxa == "Hypomesus transpacificus", is.na(Length) | Length < 60) %>%
      dplyr::select(SampleID, Length, Count) %>%
      dplyr::collect()

    dsm_by_surv <- tmm_surv %>%
      dplyr::left_join(tmm_dsm_len, by = "SampleID", relationship = "many-to-many") %>%
      dplyr::group_by(Year, Survey) %>%
      dplyr::summarise(
        mean_len = if (sum(Count[!is.na(Length)], na.rm = TRUE) > 0) {
          stats::weighted.mean(Length, Count, na.rm = TRUE)
        } else {
          NA_real_
        },
        .groups = "drop"
      ) %>%
      dplyr::arrange(Year, Survey) %>%
      dplyr::group_by(Year) %>%
      dplyr::mutate(
        use_idx = (!is.na(mean_len) & mean_len < 20 & (dplyr::lead(mean_len, 1) >= 20 | dplyr::lead(mean_len, 2) >= 20)) |
                  (!is.na(mean_len) & mean_len >= 20 & (dplyr::lag(mean_len, 1) < 20 | dplyr::lag(mean_len, 2) < 20)),
        use_idx = dplyr::coalesce(use_idx, FALSE)
      ) %>%
      dplyr::mutate(use_idx = if (sum(use_idx) == 0L) Survey %in% 3:6 else use_idx) %>%
      dplyr::ungroup()

    tmm_dsm_cnt <- tmm_dsm_len %>%
      dplyr::group_by(SampleID) %>%
      dplyr::summarise(Count = sum(Count, na.rm = TRUE), .groups = "drop")

    tmm_dsm <- tmm_surv %>%
      dplyr::inner_join(dplyr::filter(dsm_by_surv, use_idx), by = c("Year", "Survey")) %>%
      dplyr::left_join(tmm_dsm_cnt, by = "SampleID") %>%
      dplyr::mutate(cpue = (dplyr::coalesce(as.numeric(Count), 0) / Tow_volume) * 10000) %>%
      dplyr::group_by(Year, Survey, StationChr) %>%
      dplyr::summarise(cpue = mean(cpue, na.rm = TRUE), .groups = "drop") %>%
      dplyr::group_by(Year, Survey) %>%
      dplyr::summarise(gm = 10^mean(log10(cpue + 1), na.rm = TRUE) - 1, .groups = "drop") %>%
      dplyr::group_by(year = as.integer(Year)) %>%
      dplyr::summarise(value = sum(gm, na.rm = TRUE), .groups = "drop") %>%
      dplyr::mutate(indicator_id = "tmm_dsm", season = "Spring", region = "Estuary-wide",
                    sd = NA_real_, n = NA_integer_)

    out$tmm <- dplyr::bind_rows(tmm_dsm, tmm_lfs) %>% dplyr::filter(!is.na(year), !is.na(value))
    prov_list[["tmm"]] <- make_provenance_row(
      stream_id   = "tmm_20mm",
      title       = "CDFW 20-mm Survey — Delta Smelt & Longfin Smelt Indices (EDI edi.535 / deltafish)",
      source_type = "EDI / CDFW",
      package_id  = dfish$meta$package_id,
      doi         = dfish$meta$doi,
      url         = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=535",
      source_mode = "live_edi",
      max_year    = max(out$tmm$year, na.rm = TRUE),
      notes       = paste0("Computed live from deltafish (", dfish$meta$package_id, ") across 41 core CDFW stations")
    )
  } else {
    env_20 <- new.env(parent = emptyenv())
    load("data/20mm.RData", envir = env_20)
    out$tmm <- dplyr::bind_rows(
      env_20$DSIndex20 %>% dplyr::transmute(indicator_id = "tmm_dsm", season = "Spring", region = "Estuary-wide",
                                            year = as.integer(Year), value = as.numeric(Index), sd = NA_real_, n = NA_integer_),
      env_20$LSIndex20 %>% dplyr::transmute(indicator_id = "tmm_lfs", season = "Spring", region = "Estuary-wide",
                                            year = as.integer(Year), value = as.numeric(Index), sd = NA_real_, n = NA_integer_)
    ) %>% dplyr::filter(!is.na(year), !is.na(value))

    prov_list[["tmm"]] <- make_provenance_row(
      stream_id   = "tmm_20mm",
      title       = "CDFW 20-mm Survey — Delta Smelt & Longfin Smelt Indices (EDI edi.535)",
      source_type = "EDI / CDFW",
      package_id  = "edi.535",
      url         = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=535",
      source_mode = "cached_fallback",
      max_year    = max(out$tmm$year, na.rm = TRUE),
      notes       = "Loaded from local cache data/20mm.RData"
    )
  }

  # -------------------------------------------------------------------------
  # 4. San Francisco Bay Study — Summer Anchovy, Winter Adult Longfin Smelt, Winter Juvenile White Sturgeon YCI
  # -------------------------------------------------------------------------
  wst_yci_base <- readr::read_csv("data/1980_2021_BS_WST_YCI.csv", show_col_types = FALSE) %>%
    dplyr::transmute(
      indicator_id = "baystudy_wst_yci", season = "Winter", region = "Estuary-wide",
      year = as.integer(Year), value = suppressWarnings(as.numeric(year_class_index)),
      sd = NA_real_, n = NA_integer_
    ) %>%
    dplyr::filter(!is.na(year), !is.na(value))

  if (!is.null(dfish)) {
    bs_mwt <- dfish$surv %>%
      dplyr::filter(Source == "Bay Study", Method == "Midwater trawl") %>%
      dplyr::select(SampleID, Date, Survey, Station, Tow_volume) %>%
      dplyr::collect() %>%
      dplyr::mutate(
        Date       = as.Date(Date),
        Year       = as.integer(lubridate::year(Date)),
        Month      = as.integer(lubridate::month(Date)),
        StationChr = as.character(Station)
      ) %>%
      dplyr::filter(!is.na(Tow_volume), Tow_volume > 0)

    bs_anc_cnt <- dfish$fish %>%
      dplyr::filter(Taxa == "Engraulis mordax") %>%
      dplyr::group_by(SampleID) %>%
      dplyr::summarise(Count = sum(Count, na.rm = TRUE), .groups = "drop") %>%
      dplyr::collect()

    anchovy <- bs_mwt %>%
      dplyr::filter(Survey >= 6, Survey <= 8, StationChr %in% BAYSTUDY_SERIES1_STNS,
                    !Year %in% c(1995L, 2014L, 2016L, 2017L)) %>%
      dplyr::left_join(bs_anc_cnt, by = "SampleID") %>%
      dplyr::mutate(cpue = (dplyr::coalesce(as.numeric(Count), 0) / Tow_volume) * 10000) %>%
      dplyr::group_by(year = Year) %>%
      dplyr::summarise(value = mean(cpue, na.rm = TRUE), sd = stats::sd(cpue, na.rm = TRUE),
                       n = dplyr::n(), .groups = "drop") %>%
      dplyr::mutate(indicator_id = "baystudy_anchovy", season = "Summer", region = "Estuary-wide")

    bs_lfs_cnt <- dfish$fish %>%
      dplyr::filter(Taxa == "Spirinchus thaleichthys") %>%
      dplyr::group_by(SampleID) %>%
      dplyr::summarise(Count = sum(Count, na.rm = TRUE), .groups = "drop") %>%
      dplyr::collect()

    lfs_win <- bs_mwt %>%
      dplyr::filter(Survey %in% c(1, 2, 12)) %>%
      dplyr::mutate(season_year = dplyr::if_else(Month == 12L | Survey == 12, Year + 1L, Year)) %>%
      dplyr::filter(!season_year %in% c(1980L, 2019L)) %>%
      dplyr::left_join(bs_lfs_cnt, by = "SampleID") %>%
      dplyr::mutate(cpue = (dplyr::coalesce(as.numeric(Count), 0) / Tow_volume) * 10000) %>%
      dplyr::group_by(year = season_year) %>%
      dplyr::filter(dplyr::n_distinct(Survey) >= 2L) %>%
      dplyr::summarise(value = mean(cpue, na.rm = TRUE), sd = stats::sd(cpue, na.rm = TRUE),
                       n = dplyr::n(), .groups = "drop") %>%
      dplyr::mutate(indicator_id = "baystudy_lfs_winter", season = "Winter", region = "Estuary-wide")

    # Extend official Fish (2010) White Sturgeon YCI (1980-2020) live via Bay Study Otter Trawl
    bs_ot <- dfish$surv %>%
      dplyr::filter(Source == "Bay Study", Method == "Otter trawl") %>%
      dplyr::select(SampleID, Date, Survey, Station, Tow_area) %>%
      dplyr::collect() %>%
      dplyr::mutate(
        Date  = as.Date(Date),
        Year  = as.integer(lubridate::year(Date)),
        Month = as.integer(lubridate::month(Date))
      ) %>%
      dplyr::filter(!is.na(Tow_area), Tow_area > 0)

    bs_wst_len <- dfish$fish %>%
      dplyr::filter(Taxa == "Acipenser transmontanus") %>%
      dplyr::select(SampleID, Length, Count) %>%
      dplyr::collect()

    ot_joined <- bs_ot %>%
      dplyr::left_join(bs_wst_len, by = "SampleID", relationship = "many-to-many")

    age0 <- ot_joined %>%
      dplyr::filter(Month %in% 8:10) %>%
      dplyr::mutate(c0 = dplyr::if_else(!is.na(Length) & Length <= 300, dplyr::coalesce(as.numeric(Count), 0), 0)) %>%
      dplyr::group_by(SampleID, Year, Tow_area) %>%
      dplyr::summarise(c0 = sum(c0, na.rm = TRUE), .groups = "drop") %>%
      dplyr::group_by(year = Year) %>%
      dplyr::summarise(cpue0 = mean((c0 / Tow_area) * 10000, na.rm = TRUE), .groups = "drop")

    age1 <- ot_joined %>%
      dplyr::filter(Month %in% 2:10) %>%
      dplyr::mutate(c1 = dplyr::if_else(!is.na(Length) & Length > 180 & Length <= 460, dplyr::coalesce(as.numeric(Count), 0), 0)) %>%
      dplyr::group_by(SampleID, Year, Tow_area) %>%
      dplyr::summarise(c1 = sum(c1, na.rm = TRUE), .groups = "drop") %>%
      dplyr::group_by(year = Year - 1L) %>%
      dplyr::summarise(cpue1 = mean((c1 / Tow_area) * 10000, na.rm = TRUE), .groups = "drop")

    yci_live <- dplyr::inner_join(age0, age1, by = "year") %>%
      dplyr::mutate(est = cpue0 + cpue1)

    ovlp_yci <- dplyr::inner_join(yci_live, wst_yci_base, by = "year") %>%
      dplyr::filter(est > 0, value > 0)
    yci_scale <- if (nrow(ovlp_yci) > 0L) stats::median(ovlp_yci$value / ovlp_yci$est, na.rm = TRUE) else 157.0

    max_yci_yr <- max(wst_yci_base$year, na.rm = TRUE)
    wst_ext <- yci_live %>%
      dplyr::filter(year > max_yci_yr) %>%
      dplyr::transmute(
        indicator_id = "baystudy_wst_yci", season = "Winter", region = "Estuary-wide",
        year = as.integer(year),
        value = round(est * yci_scale, 1),
        sd = NA_real_, n = NA_integer_
      )
    wst_yci <- dplyr::bind_rows(wst_yci_base, wst_ext)

    out$baystudy <- dplyr::bind_rows(anchovy, lfs_win, wst_yci)
    prov_list[["baystudy"]] <- make_provenance_row(
      stream_id   = "bay_study",
      title       = "CDFW San Francisco Bay Study (EDI edi.2143 / deltafish)",
      source_type = "EDI / CDFW",
      package_id  = dfish$meta$package_id,
      doi         = dfish$meta$doi,
      url         = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=2143",
      source_mode = "live_edi",
      max_year    = max(out$baystudy$year, na.rm = TRUE),
      notes       = paste0("Anchovy & Winter LFS computed live from deltafish (", dfish$meta$package_id,
                           "); WST YCI = Fish (2010) 1980-", max_yci_yr, " + live otter trawl extension through ", max(wst_yci$year))
    )
  } else {
    env_bs <- new.env(parent = emptyenv())
    load("data/BayStudyFish.RData", envir = env_bs)
    mwt <- env_bs$midwater_trawl_data

    anchovy <- mwt %>%
      dplyr::filter(Survey >= 6, Survey <= 8, Series == 1, !Year %in% c(1995, 2014, 2016, 2017)) %>%
      dplyr::mutate(cpue = (as.numeric(NORANC) / as.numeric(TowVolume)) * 10000) %>%
      dplyr::group_by(year = as.integer(Year)) %>%
      dplyr::summarise(value = mean(cpue, na.rm = TRUE), sd = stats::sd(cpue, na.rm = TRUE), n = dplyr::n(), .groups = "drop") %>%
      dplyr::mutate(indicator_id = "baystudy_anchovy", season = "Summer", region = "Estuary-wide")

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

    out$baystudy <- dplyr::bind_rows(anchovy, lfs_win, wst_yci_base)
    prov_list[["baystudy"]] <- make_provenance_row(
      stream_id   = "bay_study",
      title       = "CDFW San Francisco Bay Study (EDI edi.2143 / deltafish)",
      source_type = "EDI / CDFW",
      package_id  = "edi.2143",
      url         = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=2143",
      source_mode = "cached_fallback",
      max_year    = max(out$baystudy$year, na.rm = TRUE),
      notes       = "Loaded from local cache data/BayStudyFish.RData & data/1980_2021_BS_WST_YCI.csv"
    )
  }

  # -------------------------------------------------------------------------
  # 5. DJFMP — Chipps Island Unmarked Winter-Run Chinook (Live EDI edi.244 + 1995-2001 history)
  #            & Summer Beach Seine Pikeminnow (Live deltafish -> Offline fallback)
  # -------------------------------------------------------------------------
  # 5a. Chipps Island Winter-Run Chinook (Winter & Spring)
  env_ch <- new.env(parent = emptyenv())
  load("data/chippsData.RData", envir = env_ch)
  ch_hist_all <- env_ch$chippsData

  djfmp_ch_res <- NULL
  if (mode == "live") {
    djfmp_ch_res <- tryCatch({
      res_244 <- edi_read_entity_regex(
        identifier   = 244,
        name_pattern = "^2002-.*trawl.*\\.csv$",
        cache_dir    = cache_dir,
        col_select   = c("Location", "StationCode", "SampleDate", "SampleTime",
                         "MethodCode", "GearConditionCode", "TowNumber", "Volume",
                         "CommonName", "MarkCode", "RaceByLength", "Count")
      )
      df_244 <- res_244$data %>%
        dplyr::filter(Location == "Chipps Island", MethodCode == "MWTR", GearConditionCode %in% 1:3) %>%
        dplyr::mutate(
          SampleDate    = suppressWarnings(as.Date(lubridate::parse_date_time(SampleDate, orders = c("Ymd", "mdY")))),
          Volume        = suppressWarnings(as.numeric(Volume)),
          is_winter_run = grepl("Chinook", CommonName, ignore.case = TRUE) &
                          grepl("Winter", RaceByLength, ignore.case = TRUE) &
                          (is.na(MarkCode) | MarkCode == "None"),
          Catch         = suppressWarnings(as.numeric(Count))
        ) %>%
        dplyr::select(StationCode, SampleDate, SampleTime, TowNumber, Volume, is_winter_run, Catch)
      list(data = df_244, meta = res_244$meta)
    }, error = function(e) {
      if (!isTRUE(allow_fallback)) {
        stop("Live EDI edi.244 (DJFMP Chipps Island) fetch failed: ", conditionMessage(e),
             "\nRun with --mode=offline or --allow-fallback to use cached data.", call. = FALSE)
      }
      message("Live EDI edi.244 fetch failed (falling back to cache): ", conditionMessage(e))
      NULL
    })
  }

  if (!is.null(djfmp_ch_res) && nrow(djfmp_ch_res$data) > 0L) {
    # Combine immutable pre-2002 history (1995-2001) with live 2002+ EDI edi.244 unmarked records
    ch_pre2002 <- ch_hist_all %>%
      dplyr::mutate(
        SampleDate    = as.Date(SampleDate),
        Volume        = suppressWarnings(as.numeric(Volume)),
        is_winter_run = grepl("Chinook", CommonName, ignore.case = TRUE) &
                        grepl("Winter", RaceByLength, ignore.case = TRUE),
        Catch         = suppressWarnings(as.numeric(Catch))
      ) %>%
      dplyr::filter(SampleDate < as.Date("2002-01-01")) %>%
      dplyr::select(StationCode, SampleDate, SampleTime, TowNumber, Volume, is_winter_run, Catch)

    ch_combined <- dplyr::bind_rows(
      ch_pre2002,
      dplyr::filter(djfmp_ch_res$data, SampleDate >= as.Date("2002-01-01"))
    )
    djfmp_ch_mode <- "live_edi"
    djfmp_ch_pkg  <- djfmp_ch_res$meta$package_id
    djfmp_ch_doi  <- djfmp_ch_res$meta$doi
    djfmp_ch_note <- paste0("Unmarked Winter-Run Chinook (MarkCode == None) from live EDI ",
                            djfmp_ch_res$meta$package_id, " (2002+) + 1995-2001 archive; Winter Dec[Y-1] aligned")
  } else {
    ch_combined <- ch_hist_all %>%
      dplyr::mutate(
        SampleDate    = as.Date(SampleDate),
        Volume        = suppressWarnings(as.numeric(Volume)),
        is_winter_run = grepl("Chinook", CommonName, ignore.case = TRUE) &
                        grepl("Winter", RaceByLength, ignore.case = TRUE),
        Catch         = suppressWarnings(as.numeric(Catch))
      ) %>%
      dplyr::select(StationCode, SampleDate, SampleTime, TowNumber, Volume, is_winter_run, Catch)
    djfmp_ch_mode <- "cached_fallback"
    djfmp_ch_pkg  <- "edi.244"
    djfmp_ch_doi  <- NA_character_
    djfmp_ch_note <- "Loaded from local cache data/chippsData.RData (Winter Dec[Y-1] alignment fixed)"
  }

  mean_vol_ch <- mean(ch_combined$Volume[!is.na(ch_combined$Volume) & ch_combined$Volume >= 5], na.rm = TRUE)
  ch_tows <- ch_combined %>%
    dplyr::mutate(Volume = dplyr::if_else(is.na(Volume) | Volume < 5, mean_vol_ch, Volume)) %>%
    dplyr::bind_cols(assign_season_year(.$SampleDate)) %>%
    dplyr::group_by(season_year, season, month, StationCode, SampleDate, SampleTime, TowNumber, Volume) %>%
    dplyr::summarise(wr_catch = sum(dplyr::if_else(is_winter_run, Catch, 0), na.rm = TRUE), .groups = "drop") %>%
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

  # 5b. Summer Beach Seine Sacramento Pikeminnow (Live from deltafish -> Offline fallback)
  if (!is.null(dfish)) {
    dj_surv <- dfish$surv %>%
      dplyr::filter(Source == "DJFMP", Method == "Beach seine") %>%
      dplyr::select(SampleID, Date, Station, Tow_volume) %>%
      dplyr::collect() %>%
      dplyr::mutate(
        Date  = as.Date(Date),
        Year  = as.integer(lubridate::year(Date)),
        Month = as.integer(lubridate::month(Date))
      ) %>%
      dplyr::filter(Year >= 1995L, Month %in% 6:8, !grepl("^SR(0[7-9]\\d|1\\d\\d)", Station))

    mean_vol_sn <- mean(dj_surv$Tow_volume[!is.na(dj_surv$Tow_volume) & dj_surv$Tow_volume > 0], na.rm = TRUE)
    dj_pike_cnt <- dfish$fish %>%
      dplyr::filter(Taxa == "Ptychocheilus grandis") %>%
      dplyr::group_by(SampleID) %>%
      dplyr::summarise(Count = sum(Count, na.rm = TRUE), .groups = "drop") %>%
      dplyr::collect()

    djfmp_pike <- dj_surv %>%
      dplyr::mutate(Tow_volume = dplyr::if_else(is.na(Tow_volume) | Tow_volume <= 0, mean_vol_sn, Tow_volume)) %>%
      dplyr::left_join(dj_pike_cnt, by = "SampleID") %>%
      dplyr::mutate(cpue = dplyr::coalesce(as.numeric(Count), 0) / Tow_volume) %>%
      dplyr::group_by(year = Year, Month) %>%
      dplyr::summarise(month_cpue = sum(cpue, na.rm = TRUE), n_seines = dplyr::n(), .groups = "drop") %>%
      dplyr::group_by(year) %>%
      dplyr::filter(dplyr::n_distinct(Month) >= 2L) %>%
      dplyr::summarise(
        value = mean(month_cpue, na.rm = TRUE),
        sd    = stats::sd(month_cpue, na.rm = TRUE),
        n     = sum(n_seines),
        .groups = "drop"
      ) %>%
      dplyr::mutate(indicator_id = "djfmp_pikeminnow", season = "Summer", region = "Estuary-wide")
  } else {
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
  }

  out$djfmp <- dplyr::bind_rows(djfmp_chinook, djfmp_pike)
  prov_list[["djfmp"]] <- make_provenance_row(
    stream_id   = "djfmp",
    title       = "USFWS Delta Juvenile Fish Monitoring Program (EDI edi.244 / deltafish)",
    source_type = "EDI",
    package_id  = djfmp_ch_pkg,
    doi         = djfmp_ch_doi,
    url         = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=244",
    source_mode = djfmp_ch_mode,
    max_year    = max(out$djfmp$year, na.rm = TRUE),
    notes       = paste0(djfmp_ch_note, if (!is.null(dfish)) paste0("; Pikeminnow live from deltafish (", dfish$meta$package_id, ")") else "")
  )

  # -------------------------------------------------------------------------
  # 6. YBFMP — Spring Yolo Bypass Rotary Screw Trap Splittail (Live EDI edi.233 -> Offline fallback)
  # -------------------------------------------------------------------------
  yb_live <- NULL
  if (mode == "live") {
    yb_live <- tryCatch({
      res_catch <- edi_read_entity_regex(
        identifier   = 233,
        name_pattern = "^integrated_wq_totalcatch\\.csv$",
        cache_dir    = cache_dir,
        col_select   = c("SampleDate", "MethodCode", "IEPFishCode", "Count", "TrapHours")
      )
      res_eff <- edi_read_entity_regex(
        identifier   = 233,
        name_pattern = "^monthly_trap_effort1\\.csv$",
        cache_dir    = cache_dir,
        col_select   = c("MethodCode", "Year", "Month", "OperationTimeHRS")
      )
      list(catch = res_catch$data, eff_hist = res_eff$data, meta = res_catch$meta)
    }, error = function(e) {
      if (!isTRUE(allow_fallback)) {
        stop("Live EDI edi.233 (YBFMP) fetch failed: ", conditionMessage(e),
             "\nRun with --mode=offline or --allow-fallback to use cached data.", call. = FALSE)
      }
      message("Live EDI edi.233 fetch failed (falling back to cache): ", conditionMessage(e))
      NULL
    })
  }

  if (!is.null(yb_live)) {
    yb_catch_raw <- yb_live$catch
    yb_eff_raw   <- yb_live$eff_hist
    yb_mode <- "live_edi"
    yb_pkg  <- yb_live$meta$package_id
    yb_doi  <- yb_live$meta$doi
    yb_note <- paste0("Fetched live from EDI ", yb_live$meta$package_id, " (integrated_wq_totalcatch + monthly_trap_effort1)")
  } else {
    env_yb <- new.env(parent = emptyenv())
    load("data/ybfmp.RData", envir = env_yb)
    yb_catch_raw <- env_yb$ybfmpcatch
    yb_eff_raw   <- env_yb$ybfmpeffort_hist
    yb_mode <- "cached_fallback"
    yb_pkg  <- "edi.233"
    yb_doi  <- NA_character_
    yb_note <- "Loaded from local cache data/ybfmp.RData"
  }

  yb_catch <- yb_catch_raw %>%
    dplyr::mutate(
      SampleDate = suppressWarnings(as.Date(lubridate::parse_date_time(SampleDate, orders = c("Ymd", "mdY")))),
      Month = lubridate::month(SampleDate),
      Year  = lubridate::year(SampleDate)
    )
  yb_eff_hist <- yb_eff_raw %>%
    dplyr::mutate(
      Month_num = suppressWarnings(as.integer(Month)),
      Month = dplyr::coalesce(
        Month_num,
        match(Month, c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))
      )
    ) %>%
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
    stream_id   = "ybfmp",
    title       = "DWR Yolo Bypass Fish Monitoring Program (EDI edi.233)",
    source_type = "EDI",
    package_id  = yb_pkg,
    doi         = yb_doi,
    url         = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=233",
    source_mode = yb_mode,
    max_year    = max(out$ybfmp$year, na.rm = TRUE),
    notes       = yb_note
  )

  # -------------------------------------------------------------------------
  # 7. Spring Kodiak Trawl (SKT, Legacy 2004-2023 — Discontinued after 2023)
  #    Live from deltafish (complete through 2023!) -> Offline fallback
  # -------------------------------------------------------------------------
  if (!is.null(dfish)) {
    skt_surv <- dfish$surv %>%
      dplyr::filter(Source == "SKT", Survey %in% 1:4) %>%
      dplyr::select(SampleID, Date, Survey, Station, Tow_volume) %>%
      dplyr::collect() %>%
      dplyr::mutate(
        Year       = as.integer(lubridate::year(as.Date(Date))),
        StationChr = as.character(Station)
      ) %>%
      dplyr::filter(StationChr %in% names(SKT_REG_MAP), !is.na(Tow_volume), Tow_volume > 0)

    skt_dsm_cnt <- dfish$fish %>%
      dplyr::filter(Taxa == "Hypomesus transpacificus") %>%
      dplyr::group_by(SampleID) %>%
      dplyr::summarise(Count = sum(Count, na.rm = TRUE), .groups = "drop") %>%
      dplyr::collect()

    skt_df <- skt_surv %>%
      dplyr::left_join(skt_dsm_cnt, by = "SampleID") %>%
      dplyr::mutate(
        Count  = dplyr::coalesce(as.numeric(Count), 0),
        Region = unname(SKT_REG_MAP[StationChr])
      ) %>%
      dplyr::group_by(Year, Survey, Region, StationChr) %>%
      dplyr::summarise(dens = sum(Count) / sum(Tow_volume), .groups = "drop") %>%
      dplyr::group_by(Year, Survey, Region) %>%
      dplyr::summarise(dens = mean(dens, na.rm = TRUE), .groups = "drop") %>%
      dplyr::group_by(year = as.integer(Year)) %>%
      dplyr::summarise(value = 10000 * sum(dens, na.rm = TRUE), .groups = "drop") %>%
      dplyr::filter(year >= 2004L, year <= 2023L) %>%
      dplyr::mutate(indicator_id = "skt_dsm", season = "Winter", region = "Estuary-wide", sd = NA_real_, n = NA_integer_)

    out$skt_dsm <- skt_df
    prov_list[["skt"]] <- make_provenance_row(
      stream_id   = "skt_dsm",
      title       = "CDFW Spring Kodiak Trawl — Legacy Delta Smelt Index (Discontinued 2023)",
      source_type = "EDI",
      package_id  = dfish$meta$package_id,
      doi         = dfish$meta$doi,
      url         = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=527",
      source_mode = "live_edi",
      max_year    = max(skt_df$year, na.rm = TRUE),
      notes       = paste0("Complete 2004-2023 record computed from deltafish (", dfish$meta$package_id, "); survey discontinued after 2023")
    )
  } else {
    if (!file.exists("data/SKT/sktData.csv")) {
      stop("Required fish dataset file is missing: data/SKT/sktData.csv", call. = FALSE)
    }
    skt_raw <- readr::read_csv("data/SKT/sktData.csv", show_col_types = FALSE)
    skt_df <- skt_raw %>%
      dplyr::mutate(
        SampleDate = as.Date(as.character(SampleDate)),
        Year = lubridate::year(SampleDate),
        MeterCounts = dplyr::if_else(MeterEnd < MeterStart, (1000000 - MeterStart) + MeterEnd, MeterEnd - MeterStart),
        Volume_cubicm = MeterCounts * 0.02687 * 13.95,
        StationChr = as.character(StationCode)
      ) %>%
      dplyr::filter(StationChr %in% names(SKT_REG_MAP), SurveyNumber %in% 1:4) %>%
      dplyr::mutate(Region = unname(SKT_REG_MAP[StationChr])) %>%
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
      stream_id   = "skt_dsm",
      title       = "CDFW Spring Kodiak Trawl — Legacy Delta Smelt Index (Discontinued 2023)",
      source_type = "EDI",
      package_id  = "edi.527",
      url         = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=527",
      source_mode = "cached_fallback",
      max_year    = max(skt_df$year, na.rm = TRUE),
      notes       = "Loaded from local cache data/SKT/sktData.csv (live mode pulls complete 2004-2023 record from deltafish)"
    )
  }

  # -------------------------------------------------------------------------
  # 8. Adult White Sturgeon Trammel Net (Frozen Legacy Fall series; program reorganized 2022)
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
    stream_id   = "sturgeon_adult",
    title       = "CDFW Adult White Sturgeon Trammel Net Survey (Legacy / Reorganized)",
    source_type = "CDFW",
    url         = "https://iep.ca.gov/Science-Synthesis-Service/Monitoring-Programs/Sturgeon",
    source_mode = "static_legacy",
    max_year    = max(out$sturgeon_adult$year, na.rm = TRUE),
    notes       = "Frozen legacy trammel net series through 2022; CDFW reorganized into Enhanced Sturgeon Life Cycle Monitoring"
  )

  all_fish <- dplyr::bind_rows(out)
  list(data = all_fish, provenance = dplyr::bind_rows(prov_list))
}
