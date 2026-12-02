# R/utils_edi.R
# Programmatic Environmental Data Initiative (EDI) PASTA REST & EDIutils connector.
# Uses httr::GET() (Windows Schannel / OS trust store) to avoid corporate TLS/SSL
# errors, bridges EDI_KEY / EDI_API_KEY / EDI_TOKEN automatically, resolves newest
# revisions dynamically, and caches downloaded entities by package_id + entity_id.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
})

PASTA_BASE <- "https://pasta.lternet.edu/package"

#' Retrieve EDI API Key from Environment (Supports EDI_API_KEY, EDI_KEY, EDI_TOKEN)
get_edi_api_key <- function() {
  for (var in c("EDI_API_KEY", "EDI_KEY", "EDI_TOKEN")) {
    val <- Sys.getenv(var, unset = "")
    if (nzchar(val) && !identical(val, "foobar")) return(val)
  }
  ""
}

#' Windows-Schannel-Friendly HTTP GET Returning Text (With Automatic Retry/Backoff)
http_get_text <- function(url, query = NULL) {
  if (!requireNamespace("httr", quietly = TRUE)) {
    stop("Package 'httr' is required for SSL-safe HTTP requests. Please install.packages('httr').", call. = FALSE)
  }
  resp <- httr::RETRY(
    verb       = "GET",
    url        = url,
    query      = query,
    times      = 3L,
    pause_base = 2,
    pause_cap  = 15,
    quiet      = TRUE
  )
  httr::stop_for_status(resp, task = paste("GET", url))
  httr::content(resp, as = "text", encoding = "UTF-8")
}

#' Windows-Schannel-Friendly HTTP Download to Disk (Follows Redirects, With Retry/Backoff)
http_download_file <- function(url, destfile, query = NULL) {
  if (!requireNamespace("httr", quietly = TRUE)) {
    stop("Package 'httr' is required for SSL-safe file downloads. Please install.packages('httr').", call. = FALSE)
  }
  resp <- httr::RETRY(
    verb       = "GET",
    url        = url,
    query      = query,
    httr::write_disk(path = destfile, overwrite = TRUE),
    times      = 3L,
    pause_base = 2,
    pause_cap  = 15,
    quiet      = TRUE
  )
  httr::stop_for_status(resp, task = paste("download", basename(destfile)))

  # Guard against portals redirecting CSV downloads to HTML status/maintenance pages with HTTP 200
  ctype <- httr::http_type(resp)
  if (grepl("\\.csv$", destfile, ignore.case = TRUE) && grepl("text/html", ctype, ignore.case = TRUE)) {
    unlink(destfile)
    stop("Expected CSV download but server returned HTML (", ctype, ") from: ", resp$url, call. = FALSE)
  }
  invisible(destfile)
}

#' Authenticate with EDI and Bridge EDI_KEY -> EDI_API_KEY for deltafish 1.0+ & EDIutils
edi_authenticate <- function() {
  api_key <- get_edi_api_key()
  user_id <- Sys.getenv("EDI_USER", unset = "")
  user_pw <- Sys.getenv("EDI_PASS", unset = "")

  # Bridge EDI_KEY into EDI_API_KEY so deltafish::create_fish_db() & EDIutils see it
  if (nzchar(api_key) && !nzchar(Sys.getenv("EDI_API_KEY", unset = ""))) {
    Sys.setenv(EDI_API_KEY = api_key)
  }

  if (requireNamespace("EDIutils", quietly = TRUE)) {
    if (nzchar(api_key)) {
      tryCatch(
        EDIutils::login(key = api_key),
        error = function(e) message("EDIutils API key login note: ", conditionMessage(e))
      )
      return(invisible(TRUE))
    }
    if (nzchar(user_id) && nzchar(user_pw)) {
      tryCatch(
        EDIutils::login(userId = user_id, userPass = user_pw),
        error = function(e) message("EDIutils credential login note: ", conditionMessage(e))
      )
      return(invisible(TRUE))
    }
  }
  invisible(FALSE)
}

#' Resolve the Newest Revision Number for an EDI Package Identifier
edi_latest_revision <- function(identifier, scope = "edi") {
  id_chr <- as.character(identifier)
  key <- get_edi_api_key()
  q <- if (nzchar(key)) list(key = key) else NULL

  # Prefer httr::GET against PASTA REST (works cleanly with Windows Schannel + EDI_KEY)
  rev_url <- sprintf("%s/eml/%s/%s", PASTA_BASE, scope, id_chr)
  rev_txt <- tryCatch(http_get_text(rev_url, query = q), error = function(e) NA_character_)
  if (!is.na(rev_txt) && nzchar(trimws(rev_txt))) {
    revs <- suppressWarnings(as.integer(scan(text = rev_txt, quiet = TRUE)))
    revs <- revs[!is.na(revs)]
    if (length(revs) > 0L) {
      return(paste(scope, id_chr, max(revs), sep = "."))
    }
  }

  # Fallback to EDIutils
  if (requireNamespace("EDIutils", quietly = TRUE)) {
    rev_num <- tryCatch(
      EDIutils::list_data_package_revisions(scope = scope, identifier = id_chr, filter = "newest"),
      error = function(e) NA_character_
    )
    if (!is.na(rev_num) && length(rev_num) >= 1L && nzchar(rev_num[1])) {
      return(paste(scope, id_chr, rev_num[1], sep = "."))
    }
  }

  NA_character_
}

#' Parse EML <calendarDate> Safely (Handles YYYY-MM-DD, YYYY-MM, and YYYY)
parse_eml_end_date <- function(x) {
  vals <- trimws(as.character(x))
  out <- rep(as.Date(NA), length(vals))
  for (i in seq_along(vals)) {
    v <- vals[i]
    if (is.na(v) || !nzchar(v)) next
    if (grepl("^\\d{4}-\\d{2}-\\d{2}$", v)) {
      out[i] <- suppressWarnings(as.Date(v, format = "%Y-%m-%d"))
    } else if (grepl("^\\d{4}-\\d{2}$", v)) {
      d1 <- suppressWarnings(as.Date(paste0(v, "-01"), format = "%Y-%m-%d"))
      if (!is.na(d1)) out[i] <- lubridate::ceiling_date(d1, "month") - 1L
    } else if (grepl("^\\d{4}$", v)) {
      out[i] <- suppressWarnings(as.Date(paste0(v, "-12-31"), format = "%Y-%m-%d"))
    }
  }
  out
}

#' Retrieve Package Metadata, DOI, Temporal Coverage, and Entity Manifest from EDI EML
edi_get_package_meta <- function(package_id) {
  parts <- strsplit(package_id, "\\.", fixed = FALSE)[[1]]
  if (length(parts) != 3L) stop("Invalid EDI package_id: ", package_id, call. = FALSE)
  scope <- parts[1]; id <- parts[2]; rev <- parts[3]

  portal_url <- sprintf("https://portal.edirepository.org/nis/mapbrowse?packageid=%s", package_id)
  eml_url <- sprintf("%s/metadata/eml/%s/%s/%s", PASTA_BASE, scope, id, rev)
  key <- get_edi_api_key()
  q <- if (nzchar(key)) list(key = key) else NULL

  eml_doc <- NULL
  if (requireNamespace("xml2", quietly = TRUE)) {
    eml_doc <- tryCatch({
      txt <- http_get_text(eml_url, query = q)
      xml2::read_xml(txt)
    }, error = function(e) NULL)
  }
  if (is.null(eml_doc) && requireNamespace("EDIutils", quietly = TRUE)) {
    eml_doc <- tryCatch(EDIutils::read_metadata(packageId = package_id), error = function(e) NULL)
  }

  doi <- NA_character_
  pub_date <- NA_character_
  end_date <- as.Date(NA)
  entities <- dplyr::tibble(entity_id = character(), entity_name = character(), url = character())

  if (!is.null(eml_doc) && requireNamespace("xml2", quietly = TRUE)) {
    alt_ids <- xml2::xml_text(xml2::xml_find_all(eml_doc, ".//alternateIdentifier"))
    doi_hit <- alt_ids[grepl("doi:", alt_ids, ignore.case = TRUE)]
    if (length(doi_hit) > 0L) {
      doi <- sub("^doi:", "https://doi.org/", doi_hit[1], ignore.case = TRUE)
    }

    pd <- xml2::xml_text(xml2::xml_find_first(eml_doc, ".//dataset/pubDate"))
    if (length(pd) == 1L && !is.na(pd) && nzchar(pd)) pub_date <- trimws(pd)

    ed <- xml2::xml_text(xml2::xml_find_all(eml_doc, ".//temporalCoverage//endDate/calendarDate"))
    ed_parsed <- parse_eml_end_date(ed)
    if (any(!is.na(ed_parsed))) end_date <- max(ed_parsed, na.rm = TRUE)

    dt_nodes <- xml2::xml_find_all(eml_doc, ".//dataTable | .//otherEntity")
    if (length(dt_nodes) > 0L) {
      ent_names <- xml2::xml_text(xml2::xml_find_first(dt_nodes, "./physical/objectName"))
      ent_alt   <- xml2::xml_text(xml2::xml_find_first(dt_nodes, "./entityName"))
      ent_names <- dplyr::coalesce(dplyr::na_if(ent_names, ""), ent_alt)
      ent_urls  <- xml2::xml_text(xml2::xml_find_first(dt_nodes, ".//distribution/online/url"))
      ent_ids   <- basename(ent_urls)
      entities <- dplyr::tibble(
        entity_id   = ent_ids,
        entity_name = ent_names,
        url         = ent_urls
      ) %>% dplyr::filter(!is.na(entity_id), nzchar(entity_id))
    }
  }

  if (nrow(entities) == 0L && requireNamespace("EDIutils", quietly = TRUE)) {
    e_tbl <- tryCatch(EDIutils::read_data_entity_names(packageId = package_id), error = function(e) NULL)
    if (!is.null(e_tbl) && nrow(e_tbl) > 0L) {
      entities <- dplyr::tibble(
        entity_id = e_tbl$entityId,
        entity_name = e_tbl$entityName,
        url = sprintf("%s/data/eml/%s/%s/%s/%s", PASTA_BASE, scope, id, rev, e_tbl$entityId)
      )
    }
  }

  list(
    package_id = package_id,
    doi        = doi,
    pub_date   = pub_date,
    end_date   = end_date,
    portal_url = portal_url,
    entities   = entities
  )
}

#' Download and Read EDI Entity Matching Regex Pattern (With Revision-Keyed Cache)
edi_read_entity_regex <- function(identifier, name_pattern, cache_dir = "data/cache",
                                  scope = "edi", guess_max = 100000L, col_select = NULL) {
  edi_authenticate()
  pkg_id <- edi_latest_revision(identifier, scope = scope)
  if (is.na(pkg_id)) stop("Could not resolve newest EDI revision for ", scope, ".", identifier, call. = FALSE)

  meta <- edi_get_package_meta(pkg_id)
  hits <- meta$entities %>%
    dplyr::filter(grepl(name_pattern, entity_name, ignore.case = TRUE))

  if (nrow(hits) == 0L) {
    stop("No entity matching '", name_pattern, "' in ", pkg_id,
         ". Available: ", paste(meta$entities$entity_name, collapse = ", "), call. = FALSE)
  }

  ent <- hits[1, ]
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  safe_name <- gsub("[^A-Za-z0-9._-]", "_", ent$entity_name)
  cache_file <- file.path(cache_dir, paste0(pkg_id, "_", substr(ent$entity_id, 1, 8), "_", safe_name))

  if (!file.exists(cache_file)) {
    key <- get_edi_api_key()
    q <- if (nzchar(key)) list(key = key) else NULL
    http_download_file(ent$url, destfile = cache_file, query = q)
  }

  df <- if (!is.null(col_select)) {
    readr::read_csv(cache_file, col_select = dplyr::any_of(col_select),
                    guess_max = guess_max, show_col_types = FALSE)
  } else {
    readr::read_csv(cache_file, guess_max = guess_max, show_col_types = FALSE)
  }
  list(data = df, meta = meta, entity_name = ent$entity_name)
}
