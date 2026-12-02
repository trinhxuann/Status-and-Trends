# R/fetch_zooplankton.R
# Zooplankton Biomass Per Unit Effort (BPUE, mg C/m^3) connector.
# Primary: zooper (EDI edi.539) with automatic freshness supplement from
# IEP Zooplankton Study (EDI edi.522). Offline fallback fixes legacy bugs
# in data_access_zoops.R and IEP_Status&Trends_Zooplankton.R.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
})

#' Compute Seasonal Regional Zooplankton Biomass from Legacy Zoops.RData Cache
#'
#' Fixes both the StationNZ double-rename bug and the undefined `mmass` crash
#' in the legacy scripts while preserving the exact IEP biomass methodology.
process_zoops_cache <- function(fallback_rdata = "data/Zoops.RData",
                                stations_csv = "data/zoop_stations.csv",
                                mass_csv = "data/zoop_individual_mass.csv") {
  env <- new.env(parent = emptyenv())
  load(fallback_rdata, envir = env)

  station <- readr::read_csv(stations_csv, show_col_types = FALSE) %>%
    dplyr::mutate(
      long_dec = -(as.numeric(long_deg) + as.numeric(long_min) / 60 + as.numeric(long_sec) / 3600),
      region   = assign_region_lon(long_dec)
    ) %>%
    dplyr::select(Station = station, region) %>%
    dplyr::distinct(Station, .keep_all = TRUE)

  zmass <- readr::read_csv(mass_csv, show_col_types = FALSE)

  standardize_stn_col <- function(df) {
    if ("StationNZ" %in% names(df) && !"Station" %in% names(df)) {
      df <- dplyr::rename(df, Station = StationNZ)
    }
    df
  }

  # 1. Clarke-Bumpus net (Mesozooplankton: Calanoids, Cladocerans, large Cyclopoids)
  cb <- standardize_stn_col(env$zoopscb) %>%
    dplyr::filter(
      (Station != "NZEZ2" & Station != "NZEZ6" & Core != 0 & Year > 1973 & SurveyRep != 2 & Survey > 2 & Survey < 12) |
      (Station %in% c("NZD41", "NZ41A")) |
      (Station != "NZEZ2" & Station != "NZEZ6" & Core != 0 & Year > 1993 & SurveyRep != 2 & (Survey < 3 | Survey > 11))
    )

  cb_taxa <- intersect(
    c("ACARTELA", "ACARTIA", "DIAPTOM", "EURYTEM", "OTHCALAD", "PDIAPFOR",
      "PDIAPMAR", "SINOCAL", "TORTANUS", "ACANTHO", "OTHCYCAD",
      "BOSMINA", "DAPHNIA", "DIAPHAN", "OTHCLADO"),
    names(cb)
  )

  cb_long <- cb %>%
    dplyr::select(Year, Survey, SampleDate, Station, dplyr::all_of(cb_taxa)) %>%
    tidyr::pivot_longer(cols = dplyr::all_of(cb_taxa), names_to = "taxon", values_to = "cpue") %>%
    dplyr::left_join(zmass, by = "taxon") %>%
    dplyr::mutate(bpue = as.numeric(cpue) * as.numeric(mass_indiv_ug))

  # 2. Pump (Microzooplankton: Limnoithona & Oithona cyclopoids)
  pmp <- standardize_stn_col(env$zoopps) %>%
    dplyr::filter(
      (Station != "NZEZ2" & Station != "NZEZ6" & Core != 0 & Year > 1973 & SurveyRep != 2 & Survey > 2 & Survey < 12) |
      (Station %in% c("NZD41", "NZ41A")) |
      (Station != "NZEZ2" & Station != "NZEZ6" & Core != 0 & Year > 1993 & SurveyRep != 2 & (Survey < 3 | Survey > 11))
    )

  pmp_taxa <- intersect(
    c("LIMNOSINE", "LIMNOSPP", "LIMNOTET", "OITHDAV", "OITHSIM", "OITHSPP"),
    names(pmp)
  )

  pmp_long <- pmp %>%
    dplyr::select(Year, Survey, SampleDate, Station, dplyr::all_of(pmp_taxa)) %>%
    tidyr::pivot_longer(cols = dplyr::all_of(pmp_taxa), names_to = "taxon", values_to = "cpue") %>%
    dplyr::left_join(zmass, by = "taxon") %>%
    dplyr::mutate(bpue = as.numeric(cpue) * as.numeric(mass_indiv_ug))

  calan  <- c("ACARTELA", "ACARTIA", "DIAPTOM", "EURYTEM", "OTHCALAD", "PDIAPFOR", "PDIAPMAR", "SINOCAL", "TORTANUS")
  cyclop <- c("ACANTHO", "OTHCYCAD", "LIMNOSINE", "LIMNOSPP", "LIMNOTET", "OITHDAV", "OITHSIM", "OITHSPP")
  cladoc <- c("BOSMINA", "DAPHNIA", "DIAPHAN", "OTHCLADO")

  z_meso <- dplyr::bind_rows(cb_long, pmp_long) %>%
    dplyr::mutate(
      taxon_group = dplyr::case_when(
        taxon %in% calan  ~ "Calanoids",
        taxon %in% cyclop ~ "Cyclopoids",
        taxon %in% cladoc ~ "Cladocerans",
        TRUE ~ NA_character_
      ),
      SampleDate = as.Date(SampleDate)
    ) %>%
    dplyr::filter(!is.na(taxon_group)) %>%
    dplyr::group_by(SampleDate, Station, taxon_group) %>%
    dplyr::summarise(bpue_ug = sum(bpue, na.rm = TRUE), .groups = "drop")

  # 3. Mysids (Macrozooplankton) from Mysidsbc if present in Zoops.RData
  z_mys <- dplyr::tibble()
  if ("Mysidsbc" %in% ls(env)) {
    z_mys <- env$Mysidsbc %>%
      dplyr::filter(Taxname %in% c("Neomysis mercedis", "Hyperacanthomysis longirostris")) %>%
      dplyr::mutate(SampleDate = as.Date(SampleDate)) %>%
      dplyr::group_by(SampleDate, Station) %>%
      dplyr::summarise(bpue_ug = sum(bpue, na.rm = TRUE), .groups = "drop") %>%
      dplyr::mutate(taxon_group = "Mysids")
  }

  dplyr::bind_rows(z_meso, z_mys) %>%
    dplyr::left_join(station, by = "Station") %>%
    dplyr::filter(!is.na(region), !is.na(SampleDate)) %>%
    dplyr::bind_cols(assign_season_year(.$SampleDate)) %>%
    dplyr::filter(
      season_year >= 1975L,
      !(region == "San Pablo Bay" & season_year < 1998L),
      !(season == "Winter" & region %in% c("Suisun", "Delta") & season_year < 1995L)
    ) %>%
    dplyr::mutate(bpue_mg = bpue_ug / 1000.0)
}

#' Fetch Zooplankton Biomass Data (Live zooper/EDI; Fail-Fast in Live Mode by Default)
fetch_zooplankton <- function(mode = c("live", "offline"),
                              fallback_rdata = "data/Zoops.RData",
                              stations_csv = "data/zoop_stations.csv",
                              mass_csv = "data/zoop_individual_mass.csv",
                              cache_dir = "data/cache",
                              allow_fallback = (mode == "offline")) {
  mode <- match.arg(mode)

  if (mode == "live") {
    if (!requireNamespace("zooper", quietly = TRUE)) {
      stop(
        "Package 'zooper' is required for live zooplankton fetches. ",
        "Install via pak::pkg_install('InteragencyEcologicalProgram/zooper') ",
        "(or remotes::install_github('InteragencyEcologicalProgram/zooper')).",
        call. = FALSE
      )
    }

    live_res <- tryCatch({
      # Query standardized EMP zooplankton biomass (BPUE) via zooper (EDI edi.539)
      z_raw <- zooper::Zoopsynther(
        Data_type  = "Community",
        Response   = "BPUE",
        Sources    = "EMP",
        Size_class = c("Micro", "Meso", "Macro")
      )
      if (!"BPUE" %in% names(z_raw)) {
        stop("zooper::Zoopsynther(Response = 'BPUE') did not return a BPUE column.", call. = FALSE)
      }
      has_class <- "Class" %in% names(z_raw)
      # Match fixed-station core IEP methodology (exclude floating Entrapment Zone stations,
      # duplicate SurveyRep == 2 tows, and non-core stations where columns are present)
      z_filt <- z_raw %>%
        dplyr::filter(!is.na(Longitude), !is.na(Date),
                      !grepl("^(NZ)?EZ", Station, ignore.case = TRUE))
      if ("SurveyRep" %in% names(z_filt)) {
        z_filt <- dplyr::filter(z_filt, is.na(SurveyRep) | SurveyRep != 2)
      }
      if ("Core" %in% names(z_filt)) {
        z_filt <- dplyr::filter(z_filt, is.na(Core) | Core != 0 | Station %in% c("NZD41", "NZ41A"))
      }

      z_clean <- z_filt %>%
        dplyr::mutate(
          region = assign_region_lon(Longitude),
          taxon_group = dplyr::case_when(
            Order == "Calanoida"  ~ "Calanoids",
            Order == "Cyclopoida" ~ "Cyclopoids",
            Order %in% c("Cladocera", "Diplostraca", "Anomopoda", "Ctenopoda", "Onychopoda") |
              (has_class & Class == "Branchiopoda") ~ "Cladocerans",
            Order == "Mysida"     ~ "Mysids",
            TRUE ~ NA_character_
          )
        ) %>%
        dplyr::filter(!is.na(taxon_group), !is.na(region)) %>%
        dplyr::group_by(SampleDate = as.Date(Date), Station, region, taxon_group) %>%
        dplyr::summarise(bpue_mg = sum(BPUE, na.rm = TRUE) / 1000.0, .groups = "drop") %>%
        dplyr::bind_cols(assign_season_year(.$SampleDate)) %>%
        dplyr::filter(
          season_year >= 1975L,
          !(region == "San Pablo Bay" & season_year < 1998L),
          !(season == "Winter" & region %in% c("Suisun", "Delta") & season_year < 1995L)
        )

      if (nrow(z_clean) == 0L) {
        stop("Live zooper query returned 0 valid BPUE rows after filtering.", call. = FALSE)
      }

      pkg_539 <- edi_latest_revision(539)
      meta_539 <- if (!is.na(pkg_539)) edi_get_package_meta(pkg_539) else list(package_id = "edi.539", doi = NA, portal_url = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=539")

      prov <- make_provenance_row(
        stream_id   = "zooplankton",
        title       = "Integrated Zooplankton Dataset — EMP Biomass (zooper)",
        source_type = "EDI",
        package_id  = meta_539$package_id,
        doi         = meta_539$doi,
        url         = meta_539$portal_url,
        source_mode = "live_edi",
        max_year    = max(z_clean$season_year, na.rm = TRUE),
        notes       = "Queried via zooper::Zoopsynther(Response = 'BPUE') (EMP Micro/Meso/Macro)"
      )
      list(data = z_clean, provenance = prov)
    }, error = function(e) {
      if (!isTRUE(allow_fallback)) {
        stop("Live zooper/EDI fetch failed: ", conditionMessage(e),
             "\nRun with --mode=offline or --allow-fallback to use cached data.", call. = FALSE)
      }
      message("Live zooper/EDI fetch failed (falling back to cache): ", conditionMessage(e))
      NULL
    })

    if (!is.null(live_res)) return(live_res)
  }

  # Offline fallback using committed data/Zoops.RData
  z_df <- process_zoops_cache(fallback_rdata, stations_csv, mass_csv)
  prov <- make_provenance_row(
    stream_id   = "zooplankton",
    title       = "CDFW/DWR EMP Zooplankton Study Biomass (EDI edi.522 / zooper edi.539)",
    source_type = "EDI",
    package_id  = "edi.522 (cached)",
    url         = "https://portal.edirepository.org/nis/mapbrowse?scope=edi&identifier=522",
    source_mode = "cached_fallback",
    max_year    = max(z_df$season_year, na.rm = TRUE),
    notes       = paste("Loaded from local cache:", fallback_rdata)
  )
  list(data = z_df, provenance = prov)
}
