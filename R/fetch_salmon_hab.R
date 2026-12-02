# R/fetch_salmon_hab.R
# Automated connectors for:
#   1. CBR SacPAS Chinook Salmon (GrandTab Spring/Fall adult escapement + Red Bluff Juvenile Winter-Run passage)
#   2. UC Davis CSTARS / CDFW Delta Invasive Aquatic Vegetation (SAV & FAV)
# Uses httr::GET() (Windows Schannel SSL) and strips trailing "Notes:" footer lines
# before CSV parsing so readr/vroom emits zero parsing warnings.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(lubridate)
})

#' Download and Clean SacPAS CSV (Strips Trailing "Notes:" Footer Rows)
read_sacpas_csv <- function(url, query = NULL) {
  txt <- http_get_text(url, query = query)
  lines <- strsplit(txt, "\\r?\\n")[[1]]
  if (length(lines) > 0L && grepl("^\\s*<!DOCTYPE html|<html", lines[1], ignore.case = TRUE)) {
    stop("SacPAS returned an HTML error page instead of CSV for: ", url, call. = FALSE)
  }
  # Drop trailing Notes / disclaimer section that has fewer columns than the header
  note_idx <- which(grepl('^"?Notes:', trimws(lines), ignore.case = TRUE))
  if (length(note_idx) > 0L && note_idx[1] > 1L) {
    lines <- lines[seq_len(note_idx[1] - 1L)]
  }
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) < 2L) return(dplyr::tibble())
  readr::read_csv(I(lines), show_col_types = FALSE)
}

#' Fetch GrandTab Adult Escapement & Red Bluff Juvenile Passage from CBR SacPAS
fetch_sacpass <- function(mode = c("live", "offline"),
                          fallback_rdata = "data/Grantab.RData",
                          allow_fallback = (mode == "offline")) {
  mode <- match.arg(mode)
  prov_list <- list()
  out <- list()

  if (mode == "live") {
    # 1. GrandTab Adult Escapement (Spring & Fall)
    gt_live <- tryCatch({
      gt_base <- "https://www.cbr.washington.edu/sacramento/data/php/rpt/grandtab_graph.php"

      parse_gt <- function(sp_val, ind_id, seas) {
        df <- read_sacpas_csv(gt_base, query = list(
          outputFormat = "csv",
          species      = sp_val,
          type         = "In-River",
          locType      = "location",
          location     = "Sacramento and San Joaquin River Systems:All:All"
        ))
        if (nrow(df) == 0L) stop("Empty SacPAS GrandTab CSV returned for ", ind_id, call. = FALSE)
        df %>%
          dplyr::mutate(
            year  = suppressWarnings(as.integer(stringr::str_sub(`End Year of Monitoring Period`, 1, 4))),
            value = suppressWarnings(as.numeric(`Population Estimate`))
          ) %>%
          dplyr::filter(!is.na(year), !is.na(value)) %>%
          dplyr::transmute(indicator_id = ind_id, season = seas, region = "Estuary-wide",
                           year, value, sd = NA_real_, n = NA_integer_)
      }

      dplyr::bind_rows(
        parse_gt("Chinook:Spring", "grandtab_spring", "Spring"),
        parse_gt("Chinook:Fall",   "grandtab_fall",   "Fall")
      )
    }, error = function(e) {
      if (!isTRUE(allow_fallback)) {
        stop("Live SacPAS GrandTab fetch failed: ", conditionMessage(e),
             "\nRun with --mode=offline or --allow-fallback to use cached data.", call. = FALSE)
      }
      message("Live SacPAS GrandTab fetch failed (falling back to cache): ", conditionMessage(e))
      NULL
    })

    # 2. Red Bluff Diversion Dam Winter-Run Juvenile Passage (2004:current_year)
    rb_live <- tryCatch({
      rb_base <- "https://www.cbr.washington.edu/sacramento/data/php/rpt/redbluff_daily.php"
      cur_yr <- lubridate::year(Sys.Date())
      yrs <- 2004L:cur_yr
      rb_tables <- lapply(yrs, function(y) {
        q_rb <- list(
          sc           = 1,
          outputFormat = "csv",
          esttype      = "weekly",
          year         = y,
          span         = "no",
          startdate    = "1/1",
          enddate      = "12/31"
        )
        # Do not silently swallow HTTP/network errors for historical years (y < cur_yr);
        # only allow empty/pending responses for the current incomplete calendar year.
        df <- if (y == cur_yr) {
          tryCatch(read_sacpas_csv(rb_base, query = q_rb), error = function(e) NULL)
        } else {
          read_sacpas_csv(rb_base, query = q_rb)
        }
        if (is.null(df) || nrow(df) == 0L) return(NULL)
        names(df) <- make.names(names(df))
        if (!all(c("Winter.Chinook.BroodYear", "Winter.Chinook.PassageEstimate") %in% names(df))) return(NULL)
        dplyr::tibble(
          year = suppressWarnings(as.integer(df$Winter.Chinook.BroodYear)),
          pass = suppressWarnings(as.numeric(df$Winter.Chinook.PassageEstimate))
        )
      })
      rb_all <- dplyr::bind_rows(rb_tables)
      if (nrow(rb_all) == 0L) stop("No Red Bluff passage tables retrieved from SacPAS.", call. = FALSE)

      rb_all %>%
        dplyr::filter(!is.na(year), !is.na(pass)) %>%
        dplyr::group_by(year) %>%
        dplyr::summarise(value = sum(pass, na.rm = TRUE), sd = NA_real_, n = dplyr::n(), .groups = "drop") %>%
        dplyr::mutate(indicator_id = "redbluff_winter_chinook", season = "Winter", region = "Estuary-wide")
    }, error = function(e) {
      if (!isTRUE(allow_fallback)) {
        stop("Live SacPAS Red Bluff fetch failed: ", conditionMessage(e),
             "\nRun with --mode=offline or --allow-fallback to use cached data.", call. = FALSE)
      }
      message("Live SacPAS Red Bluff fetch failed (falling back to cache): ", conditionMessage(e))
      NULL
    })

    if (!is.null(gt_live) && nrow(gt_live) > 10L) {
      out$grandtab <- gt_live
      prov_list[["grandtab"]] <- make_provenance_row(
        stream_id = "sacpas_grandtab", title = "CDFW GrandTab Chinook Salmon Adult Escapement (CBR SacPAS)",
        source_type = "SacPAS", url = "https://www.cbr.washington.edu/sacramento/data/query_adult_grandtab.html",
        source_mode = "live_sacpas", max_year = max(gt_live$year, na.rm = TRUE),
        notes = "Queried dynamically via SacPAS CSV API (httr, footer-stripped)"
      )
    }
    if (!is.null(rb_live) && nrow(rb_live) > 5L) {
      out$redbluff <- rb_live
      prov_list[["redbluff"]] <- make_provenance_row(
        stream_id = "sacpas_redbluff", title = "USFWS Red Bluff Diversion Dam Juvenile Winter-Run Passage (CBR SacPAS)",
        source_type = "SacPAS", url = "https://www.cbr.washington.edu/sacramento/data/query_redbluff_daily.html",
        source_mode = "live_sacpas", max_year = max(rb_live$year, na.rm = TRUE),
        notes = "Queried dynamically for brood years 2004-present (httr, footer-stripped)"
      )
    }
  }

  # Offline / explicit fallback to committed data/Grantab.RData
  if (is.null(out$grandtab) || is.null(out$redbluff)) {
    env_gt <- new.env(parent = emptyenv())
    load(fallback_rdata, envir = env_gt)

    if (is.null(out$grandtab)) {
      out$grandtab <- dplyr::bind_rows(
        env_gt$Spring %>% dplyr::transmute(indicator_id = "grandtab_spring", season = "Spring", region = "Estuary-wide",
                                           year = as.integer(Year), value = as.numeric(Spring), sd = NA_real_, n = NA_integer_),
        env_gt$Fall   %>% dplyr::transmute(indicator_id = "grandtab_fall", season = "Fall", region = "Estuary-wide",
                                           year = as.integer(Year), value = as.numeric(Fall), sd = NA_real_, n = NA_integer_)
      ) %>% dplyr::filter(!is.na(year), !is.na(value))

      prov_list[["grandtab"]] <- make_provenance_row(
        stream_id = "sacpas_grandtab", title = "CDFW GrandTab Chinook Salmon Adult Escapement (CBR SacPAS)",
        source_type = "SacPAS", url = "https://www.cbr.washington.edu/sacramento/data/query_adult_grandtab.html",
        source_mode = "cached_fallback", max_year = max(out$grandtab$year, na.rm = TRUE),
        notes = paste("Loaded from local cache:", fallback_rdata)
      )
    }

    if (is.null(out$redbluff)) {
      rb_obj <- if ("redlong" %in% ls(env_gt)) env_gt$redlong else readr::read_csv("data/redbluff_all.csv", show_col_types = FALSE)
      out$redbluff <- rb_obj %>%
        dplyr::filter(RunType == "Winter") %>%
        dplyr::transmute(indicator_id = "redbluff_winter_chinook", season = "Winter", region = "Estuary-wide",
                         year = as.integer(BroodYear), value = as.numeric(Passage), sd = NA_real_, n = NA_integer_) %>%
        dplyr::filter(!is.na(year), !is.na(value))

      prov_list[["redbluff"]] <- make_provenance_row(
        stream_id = "sacpas_redbluff", title = "USFWS Red Bluff Diversion Dam Juvenile Winter-Run Passage (CBR SacPAS)",
        source_type = "SacPAS", url = "https://www.cbr.washington.edu/sacramento/data/query_redbluff_daily.html",
        source_mode = "cached_fallback", max_year = max(out$redbluff$year, na.rm = TRUE),
        notes = paste("Loaded from local cache:", fallback_rdata)
      )
    }
  }

  list(data = dplyr::bind_rows(out), provenance = dplyr::bind_rows(prov_list))
}

#' Fetch Delta Invasive Aquatic Vegetation (SAV & FAV) Coverage
fetch_aquatic_veg <- function(mode = c("live", "offline"),
                              fallback_csv = "data/AquaticVegCoverage_CSTARS_2022.csv",
                              allow_fallback = (mode == "offline")) {
  mode <- match.arg(mode)
  veg_raw <- readr::read_csv(fallback_csv, show_col_types = FALSE)

  veg_long <- veg_raw %>%
    dplyr::transmute(
      year = as.integer(year),
      Submerged = as.numeric(perc_sav),
      Floating  = as.numeric(perc_flt)
    ) %>%
    tidyr::pivot_longer(cols = c(Submerged, Floating), names_to = "veg_type", values_to = "value") %>%
    dplyr::mutate(
      indicator_id = "aquatic_veg",
      season = "Summer",
      region = "Delta"
    )

  prov <- make_provenance_row(
    stream_id   = "aquatic_veg",
    title       = "UC Davis CSTARS / CDFW Delta Hyperspectral Aquatic Vegetation Coverage (SAV & FAV)",
    source_type = "EDI / CSTARS",
    url         = "https://portal.edirepository.org/",
    source_mode = "static_published",
    max_year    = max(veg_long$year, na.rm = TRUE),
    notes       = paste("Periodic published hyperspectral release:", fallback_csv, "(North & Central Delta common footprint; no flights 2009-2013)")
  )

  list(data = veg_long, provenance = prov)
}
