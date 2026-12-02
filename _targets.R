# _targets.R
# Declarative end-to-end {targets} pipeline for the IEP Seasonal Monitoring Report.
# Fails fast on any target error (error = "stop"); live mode disables silent cache
# fallback by default unless IEP_ALLOW_FALLBACK=true is explicitly set.

library(targets)

tar_option_set(
  packages           = c("dplyr", "tidyr", "readr", "lubridate", "stringr", "purrr",
                         "yaml", "jsonlite", "httr", "rvest", "xml2"),
  format             = "rds",
  error              = "stop",
  memory             = "transient",
  garbage_collection = TRUE
)

# Load modular pipeline functions
tar_source("R")

data_mode <- Sys.getenv("IEP_DATA_MODE", unset = "live")
allow_fallback <- tolower(Sys.getenv(
  "IEP_ALLOW_FALLBACK",
  unset = if (identical(data_mode, "offline")) "true" else "false"
)) %in% c("true", "1", "yes")

live_cue <- tar_cue(mode = if (identical(data_mode, "live")) "always" else "thorough")

list(
  tar_target(config_file, "config/indicators.yml", format = "file"),
  tar_target(config, yaml::read_yaml(config_file)),

  # Upstream EDI revision freshness sentinel
  tar_target(
    edi_revisions,
    {
      if (identical(data_mode, "offline")) return(list(mode = "offline"))
      edi_authenticate()
      ids <- c(
        deltafish  = 1075, zooper = 539, discretewq = 731,
        emp_dwq    = 458,  emp_zoop = 522,
        djfmp      = 244,  ybfmp = 233,  tmm_20mm = 535,
        stn        = 1413, fmwt = 1951,  bay_study = 2143,
        skt        = 527,  edsm = 415
      )
      revs <- vapply(ids, edi_latest_revision, character(1))
      if (!isTRUE(allow_fallback) && all(is.na(revs))) {
        stop("Could not reach EDI PASTA API to resolve any package revisions.", call. = FALSE)
      }
      revs
    },
    cue = tar_cue(mode = "always")
  ),

  # Fetch streams (fail fast in live mode unless IEP_ALLOW_FALLBACK=true)
  tar_target(wy_res,      fetch_water_year_indices(mode = data_mode, allow_fallback = allow_fallback), cue = live_cue),
  tar_target(dayflow_res, fetch_dayflow(mode = data_mode, allow_fallback = allow_fallback), cue = live_cue),
  tar_target(wq_res,      { force(edi_revisions); fetch_water_quality(mode = data_mode, allow_fallback = allow_fallback) }),
  tar_target(zoop_res,    { force(edi_revisions); fetch_zooplankton(mode = data_mode, allow_fallback = allow_fallback) }),
  tar_target(fish_res,    { force(edi_revisions); fetch_fish_all(mode = data_mode, allow_fallback = allow_fallback) }),
  tar_target(sacpass_res, fetch_sacpass(mode = data_mode, allow_fallback = allow_fallback), cue = live_cue),
  tar_target(veg_res,     fetch_aquatic_veg(mode = data_mode, allow_fallback = allow_fallback)),

  # Compute standardized indicators, dual baselines, trends, QA assertions, and write data/processed/*
  tar_target(
    processed_bundle,
    compute_all_indicators(
      wy_res      = wy_res,
      dayflow_res = dayflow_res,
      wq_res      = wq_res,
      zoop_res    = zoop_res,
      fish_res    = fish_res,
      sacpass_res = sacpass_res,
      veg_res     = veg_res,
      config      = config,
      out_dir     = config$settings$processed_dir,
      data_mode   = data_mode
    )
  )
)
