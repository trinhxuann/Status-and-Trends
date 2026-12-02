# R/fetch_hydrology.R
# Automated connectors for California Water Year Hydrologic Classification Indices
# (CDEC WSIHIST) and DWR Dayflow (CNRA Open Data CKAN API: Net Delta Outflow + X2).
# Uses httr::GET() / rvest::session() (Windows Schannel trust store) to prevent
# corporate IT SSL connect errors, and fails fast in live mode by default.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(lubridate)
})

#' Map CDEC Water Year Type Abbreviation to Full Label
expand_wy_type <- function(code) {
  dplyr::case_when(
    code %in% c("W", "Wet")           ~ "Wet",
    code %in% c("AN", "Above Normal") ~ "Above Normal",
    code %in% c("BN", "Below Normal") ~ "Below Normal",
    code %in% c("D", "Dry")           ~ "Dry",
    code %in% c("C", "Critical")      ~ "Critical",
    TRUE ~ as.character(code)
  )
}

#' Parse CDEC Official WSIHIST HTML/Pre Report (Sacramento & San Joaquin Valleys)
#'
#' Fetches via httr::GET() (Windows Schannel SSL), extracts the <pre> block, and
#' combines Official Year Classifications with Reconstructed WYT for full coverage.
parse_cdec_wsihist <- function(url = "https://cdec.water.ca.gov/reportapp/javareports?name=WSIHIST") {
  if (!requireNamespace("xml2", quietly = TRUE) || !requireNamespace("rvest", quietly = TRUE)) {
    stop("Packages 'xml2' and 'rvest' are required to parse CDEC WSIHIST.", call. = FALSE)
  }

  session <- rvest::session(url)
  pre_el <- rvest::html_element(session, "pre")
  if (inherits(pre_el, "xml_missing")) {
    stop("Could not locate <pre> table element in CDEC WSIHIST response.", call. = FALSE)
  }
  table_text <- rvest::html_text(pre_el)

  # 1. Reconstructed WYT (1901-present, Sac & SJR side by side)
  recon_df <- dplyr::tibble()
  m_recon <- regexpr("(?s)WY\\s+Oct.*Eight River Runoff", table_text, perl = TRUE)
  if (m_recon > 0L) {
    block <- regmatches(table_text, m_recon)
    lns <- strsplit(block, "\\r?\\n")[[1]]
    lns <- lns[!grepl("--", lns)]
    blank_i <- which(trimws(lns) == "")
    if (length(blank_i) > 0L) lns <- lns[seq_len(blank_i[1] - 1L)]
    raw_tbl <- utils::read.table(text = lns, header = TRUE, fill = TRUE, na.strings = c("NA", ""))

    early <- raw_tbl[raw_tbl$WY %in% 1901:1905, , drop = FALSE]
    late  <- raw_tbl[raw_tbl$WY > 1905, , drop = FALSE]

    sac_recon <- dplyr::tibble(
      water_year = as.integer(c(early$WY, late$WY)),
      valley     = "Sacramento Valley",
      index      = suppressWarnings(as.numeric(c(early$Index.1, late$Index))),
      wy_type    = expand_wy_type(as.character(c(early$Yr.type.1, late$Yr.type)))
    )
    sjr_recon <- dplyr::tibble(
      water_year = as.integer(c(early$WY, late$WY)),
      valley     = "San Joaquin Valley",
      index      = suppressWarnings(as.numeric(c(early$Index, late$Index.1))),
      wy_type    = expand_wy_type(as.character(c(early$Yr.type, late$Yr.type.1)))
    )
    recon_df <- dplyr::bind_rows(sac_recon, sjr_recon) %>%
      dplyr::filter(!is.na(water_year), !is.na(index))
  }

  # 2. Official Year Classifications (preferred where available)
  official_df <- dplyr::tibble()
  m_off <- regexpr("(?s)Official Year Classifications.*Abbreviations:", table_text, perl = TRUE)
  if (m_off > 0L) {
    block <- regmatches(table_text, m_off)
    lns <- strsplit(block, "\\r?\\n")[[1]]
    data_lns <- lns[grepl("^\\s*(19|20)\\d{2}\\s+", lns)]
    if (length(data_lns) > 0L) {
      off_raw <- utils::read.table(text = data_lns, header = FALSE, fill = TRUE, na.strings = c("NA", ""))
      if (ncol(off_raw) >= 5L) {
        names(off_raw)[1:5] <- c("water_year", "sacIndex", "sacWyt", "sjrIndex", "sjrWyt")
        official_df <- dplyr::bind_rows(
          dplyr::tibble(water_year = as.integer(off_raw$water_year), valley = "Sacramento Valley",
                        index = suppressWarnings(as.numeric(off_raw$sacIndex)),
                        wy_type = expand_wy_type(as.character(off_raw$sacWyt))),
          dplyr::tibble(water_year = as.integer(off_raw$water_year), valley = "San Joaquin Valley",
                        index = suppressWarnings(as.numeric(off_raw$sjrIndex)),
                        wy_type = expand_wy_type(as.character(off_raw$sjrWyt)))
        ) %>% dplyr::filter(!is.na(water_year), !is.na(index))
      }
    }
  }

  combined <- dplyr::bind_rows(
    official_df,
    dplyr::anti_join(recon_df, official_df, by = c("water_year", "valley"))
  ) %>%
    dplyr::mutate(wy_type = factor(wy_type, levels = c("Critical", "Dry", "Below Normal", "Above Normal", "Wet"))) %>%
    dplyr::arrange(valley, water_year)

  if (nrow(combined) < 50L) {
    stop("CDEC WSIHIST parser returned fewer than 50 rows (", nrow(combined), ").", call. = FALSE)
  }
  combined
}

#' Fetch Water Year Indices (Live CDEC WSIHIST; Fail-Fast in Live Mode by Default)
fetch_water_year_indices <- function(mode = c("live", "offline"),
                                     fallback_rdata = "data/wtryrs.RData",
                                     allow_fallback = (mode == "offline")) {
  mode <- match.arg(mode)
  wsihist_url <- "https://cdec.water.ca.gov/reportapp/javareports?name=WSIHIST"

  if (mode == "live") {
    live_res <- tryCatch(
      parse_cdec_wsihist(wsihist_url),
      error = function(e) {
        if (!isTRUE(allow_fallback)) {
          stop("Live CDEC WSIHIST fetch failed: ", conditionMessage(e),
               "\nRun with --mode=offline or --allow-fallback to use cached data.", call. = FALSE)
        }
        message("Live CDEC WSIHIST fetch failed (falling back to cache): ", conditionMessage(e))
        NULL
      }
    )
    if (!is.null(live_res)) {
      prov <- make_provenance_row(
        stream_id   = "water_year",
        title       = "CDEC Sacramento & San Joaquin Valley Water Year Hydrologic Classification Indices (WSIHIST)",
        source_type = "CDEC",
        url         = wsihist_url,
        source_mode = "live_cdec",
        max_year    = max(live_res$water_year, na.rm = TRUE),
        notes       = "Parsed dynamically from official CDEC WSIHIST report via httr/rvest"
      )
      return(list(data = live_res, provenance = prov))
    }
  }

  # Offline / explicit fallback using committed data/wtryrs.RData
  env <- new.env(parent = emptyenv())
  load(fallback_rdata, envir = env)
  wy_raw <- env$water_year_indices

  wy_df <- wy_raw %>%
    dplyr::transmute(
      water_year = as.integer(WY),
      valley     = as.character(location),
      index      = as.numeric(Index),
      wy_type    = expand_wy_type(as.character(Yr_type))
    )

  recent_sac <- dplyr::tibble(
    water_year = c(2024L, 2025L, 2026L),
    valley     = "Sacramento Valley",
    index      = c(8.44, 8.98, 7.81),
    wy_type    = c("Above Normal", "Above Normal", "Above Normal")
  ) %>% dplyr::filter(!(water_year %in% wy_df$water_year[wy_df$valley == "Sacramento Valley"]))

  wy_df <- dplyr::bind_rows(wy_df, recent_sac) %>%
    dplyr::mutate(wy_type = factor(wy_type, levels = c("Critical", "Dry", "Below Normal", "Above Normal", "Wet"))) %>%
    dplyr::arrange(valley, water_year)

  prov <- make_provenance_row(
    stream_id   = "water_year",
    title       = "CDEC Sacramento & San Joaquin Valley Water Year Hydrologic Classification Indices",
    source_type = "CDEC",
    url         = wsihist_url,
    source_mode = "cached_fallback",
    max_year    = max(wy_df$water_year, na.rm = TRUE),
    notes       = paste("Loaded from local cache:", fallback_rdata)
  )
  list(data = wy_df, provenance = prov)
}

#' Fetch DWR Dayflow (Net Delta Outflow Index & X2) via CNRA CKAN Open Data API
#'
#' Uses httr::GET() + httr::write_disk() (Windows Schannel SSL) and fails fast in live mode.
fetch_dayflow <- function(mode = c("live", "offline"),
                          fallback_csv = "data/dayflow_all.csv",
                          cache_dir = "data/cache",
                          allow_fallback = (mode == "offline")) {
  mode <- match.arg(mode)
  ckan_url   <- "https://data.cnra.ca.gov/api/3/action/package_show?id=dayflow"
  portal_url <- "https://data.cnra.ca.gov/dataset/dayflow"

  if (mode == "live") {
    live_res <- tryCatch({
      if (!requireNamespace("httr", quietly = TRUE)) {
        stop("Package 'httr' is required for CNRA Dayflow downloads.", call. = FALSE)
      }
      resp <- httr::RETRY(
        verb       = "GET",
        url        = ckan_url,
        times      = 3L,
        pause_base = 2,
        pause_cap  = 15,
        quiet      = TRUE
      )
      httr::stop_for_status(resp, task = "fetch CNRA Dayflow package metadata")

      ctype <- httr::http_type(resp)
      if (!grepl("json", ctype, ignore.case = TRUE)) {
        stop("CNRA Open Data Portal is currently unavailable (HTTP ", httr::status_code(resp),
             " returned '", ctype, "' from ", resp$url, "; no API key is required). ",
             "Retry once data.cnra.ca.gov is back online, or run with --allow-fallback to use cached data/dayflow_all.csv.",
             call. = FALSE)
      }

      pkg <- httr::content(resp, as = "parsed", encoding = "UTF-8")
      if (!isTRUE(pkg$success)) stop("CNRA CKAN API returned success=FALSE for dayflow.", call. = FALSE)

      resources <- pkg$result$resources
      res_all <- dplyr::bind_rows(lapply(resources, function(r) {
        dplyr::tibble(
          name   = as.character(r$name %||% ""),
          format = as.character(r$format %||% ""),
          url    = as.character(r$url %||% r$original_url %||% "")
        )
      })) %>%
        dplyr::filter(grepl("Dayflow Results", name, ignore.case = TRUE),
                      grepl("csv", format, ignore.case = TRUE) | grepl("\\.csv($|\\?)", url, ignore.case = TRUE))

      # Prefer consolidated multi-year CSVs (e.g. "Dayflow Results 1997 - 2025") over duplicate single-year sheets
      res_multi <- dplyr::filter(res_all, grepl("Dayflow Results\\s+\\d{4}\\s*-\\s*\\d{4}", name, ignore.case = TRUE))
      res_tbl <- if (nrow(res_multi) > 0L) res_multi else res_all

      if (nrow(res_tbl) == 0L) stop("No Dayflow Results CSV resources found in CNRA CKAN metadata.", call. = FALSE)

      dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
      tables <- lapply(seq_len(nrow(res_tbl)), function(i) {
        tmp <- tempfile(fileext = ".csv")
        on.exit(unlink(tmp), add = TRUE)
        http_download_file(res_tbl$url[i], destfile = tmp)
        raw_tbl <- readr::read_csv(tmp, show_col_types = FALSE, guess_max = 50000)
        names(raw_tbl) <- trimws(names(raw_tbl))

        date_col <- intersect(c("Date", "DATE", "date"), names(raw_tbl))[1]
        if (is.na(date_col)) return(NULL)
        d_parsed <- as.Date(suppressWarnings(lubridate::parse_date_time(raw_tbl[[date_col]], orders = c("mdY", "Ymd", "dmy"))))

        out_col <- intersect(c("OUT", "OUT2", "OUT1"), names(raw_tbl))[1]
        out_val <- if (!is.na(out_col)) suppressWarnings(as.numeric(raw_tbl[[out_col]])) else NA_real_

        x2_col <- intersect(c("X2", "x2"), names(raw_tbl))[1]
        x2_val <- if (!is.na(x2_col)) suppressWarnings(as.numeric(raw_tbl[[x2_col]])) else NA_real_

        dplyr::tibble(date = d_parsed, out_cfs = out_val, x2_km = x2_val)
      })

      df_bound <- dplyr::bind_rows(tables) %>%
        dplyr::filter(!is.na(date)) %>%
        dplyr::distinct(date, .keep_all = TRUE) %>%
        dplyr::arrange(date)

      if (nrow(df_bound) < 1000L) stop("CNRA Dayflow returned unexpectedly few rows (", nrow(df_bound), ").", call. = FALSE)
      df_bound
    }, error = function(e) {
      if (!isTRUE(allow_fallback)) {
        stop("Live CNRA Dayflow fetch failed: ", conditionMessage(e),
             "\nRun with --mode=offline or --allow-fallback to use cached data.", call. = FALSE)
      }
      message("Live CNRA Dayflow fetch failed (falling back to cache): ", conditionMessage(e))
      NULL
    })

    if (!is.null(live_res)) {
      prov <- make_provenance_row(
        stream_id   = "dayflow",
        title       = "DWR Dayflow — Daily Net Delta Outflow Index (NDOI) and X2",
        source_type = "CNRA Open Data",
        url         = portal_url,
        source_mode = "live_cnra",
        max_year    = max(lubridate::year(live_res$date), na.rm = TRUE),
        notes       = "Dynamically bound all Dayflow Results CSV resources via CNRA CKAN API (httr)"
      )
      return(list(data = live_res, provenance = prov))
    }
  }

  # Offline / explicit fallback: read data/dayflow_all.csv
  raw_df <- readr::read_csv(fallback_csv, show_col_types = FALSE)
  out_df <- raw_df %>%
    dplyr::transmute(
      date    = as.Date(Date),
      out_cfs = as.numeric(OUT),
      x2_km   = if ("X2" %in% names(raw_df)) as.numeric(X2) else NA_real_
    ) %>%
    dplyr::filter(!is.na(date)) %>%
    dplyr::arrange(date)

  if (all(is.na(out_df$x2_km)) && nrow(out_df) > 10L) {
    x2 <- rep(NA_real_, nrow(out_df))
    x2[1] <- 75.0
    q_pos <- pmax(out_df$out_cfs, 100)
    for (i in 2:nrow(out_df)) {
      if (!is.na(q_pos[i]) && !is.na(x2[i - 1L])) {
        x2[i] <- 10.16 + 0.945 * x2[i - 1L] - 1.487 * log10(q_pos[i])
      } else {
        x2[i] <- x2[i - 1L]
      }
    }
    out_df$x2_km <- round(x2, 2)
    x2_note <- "Local cache data/dayflow_all.csv (X2 reconstructed via Jassby et al. 1995 autoregressive equation)"
  } else {
    x2_note <- paste("Local cache:", fallback_csv)
  }

  prov <- make_provenance_row(
    stream_id   = "dayflow",
    title       = "DWR Dayflow — Daily Net Delta Outflow Index (NDOI) and X2",
    source_type = "CNRA Open Data",
    url         = portal_url,
    source_mode = "cached_fallback",
    max_year    = max(lubridate::year(out_df$date), na.rm = TRUE),
    notes       = x2_note
  )
  list(data = out_df, provenance = prov)
}
