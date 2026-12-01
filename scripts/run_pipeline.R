#!/usr/bin/env Rscript
# scripts/run_pipeline.R
# Fail-fast single-command runner for the IEP Status & Trends pipeline and Quarto report.
# Safe to run via CLI (`Rscript scripts/run_pipeline.R`) OR interactively in RStudio (`source("scripts/run_pipeline.R")`).
# Any error in data ingestion, QA assertions, or targets execution halts immediately
# before Quarto rendering so a compromised webpage is never built.
#
# CLI Flags:
#   --mode=live|offline   Data fetch mode (default: live)
#   --allow-fallback      Allow falling back to local cache if a live API fails (default: FALSE in live mode)
#   --skip-render         Update processed data only without running Quarto

check_required_packages <- function(mode) {
  core_pkgs <- c(
    "dplyr", "tidyr", "readr", "lubridate", "stringr", "purrr",
    "ggplot2", "scales", "yaml", "jsonlite", "xml2", "httr", "rvest",
    "knitr", "rmarkdown", "htmltools", "targets",
    "ggiraph", "reactable", "leaflet"
  )
  live_pkgs <- if (identical(mode, "live")) c("EDIutils", "zooper", "deltafish") else character(0)
  required_pkgs <- c(core_pkgs, live_pkgs)

  missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_pkgs) > 0L) {
    gh_map <- c(
      deltafish = "Delta-Stewardship-Council/deltafish",
      zooper    = "InteragencyEcologicalProgram/zooper"
    )
    gh_missing <- intersect(missing_pkgs, names(gh_map))
    cran_missing <- setdiff(missing_pkgs, names(gh_map))
    hints <- character(0)
    if (length(cran_missing) > 0L) {
      hints <- c(hints, paste0("  CRAN:   install.packages(c(",
                               paste(sprintf('"%s"', cran_missing), collapse = ", "), "))"))
    }
    if (length(gh_missing) > 0L) {
      hints <- c(hints, paste0("  GitHub: pak::pkg_install(c(",
                               paste(sprintf('"%s"', unname(gh_map[gh_missing])), collapse = ", "), "))"))
    }
    stop(
      "Pipeline halted before execution: missing required R package(s) for mode = '", mode, "': ",
      paste(missing_pkgs, collapse = ", "), "\n",
      paste(hints, collapse = "\n"),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

verify_processed_outputs <- function(out_dir = "data/processed") {
  required_files <- c(
    "indicators_all.csv",
    "indicator_summary.csv",
    "water_years.csv",
    "zooplankton_detail.csv",
    "microcystis_detail.csv",
    "aquatic_veg_detail.csv",
    "provenance.json"
  )
  paths <- file.path(out_dir, required_files)
  exists_ok <- file.exists(paths)
  sizes <- ifelse(exists_ok, file.info(paths)$size, 0)
  bad <- required_files[!exists_ok | is.na(sizes) | sizes <= 0]
  if (length(bad) > 0L) {
    stop("Pipeline halted before Quarto render: missing or empty processed file(s) in ",
         out_dir, ": ", paste(bad, collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}

run_iep_pipeline <- function(mode = "live",
                             allow_fallback = (mode == "offline"),
                             skip_render = FALSE) {
  if (!mode %in% c("live", "offline")) {
    stop("Invalid mode: '", mode, "'. Expected 'live' or 'offline'.", call. = FALSE)
  }

  check_required_packages(mode)

  message("=== IEP Status & Trends Pipeline (mode = ", mode,
          ", allow_fallback = ", allow_fallback, ") ===")

  Sys.setenv(
    IEP_DATA_MODE      = mode,
    IEP_ALLOW_FALLBACK = if (isTRUE(allow_fallback)) "true" else "false"
  )

  if (requireNamespace("targets", quietly = TRUE) && file.exists("_targets.R")) {
    message("Running declarative {targets} pipeline (fail-fast)...")
    targets::tar_make()

    # Explicitly verify zero target errors and surface any warnings before rendering
    meta <- targets::tar_meta(fields = c(name, error, warnings), complete_only = TRUE)
    if (nrow(meta) > 0L) {
      errs <- meta[!is.na(meta$error) & nzchar(meta$error), , drop = FALSE]
      if (nrow(errs) > 0L) {
        stop("Pipeline halted: ", nrow(errs), " target(s) failed (",
             paste(errs$name, collapse = ", "), "). Quarto render aborted.", call. = FALSE)
      }
      warns <- meta[!is.na(meta$warnings) & nzchar(meta$warnings), , drop = FALSE]
      if (nrow(warns) > 0L) {
        message("Note: ", nrow(warns), " target(s) reported warnings:")
        for (i in seq_len(nrow(warns))) {
          message("  - [", warns$name[i], "] ", warns$warnings[i])
        }
      }
    }
  } else {
    message("{targets} not installed; running modular R/ pipeline directly (fail-fast)...")
    source("R/utils_seasons.R")
    source("R/utils_edi.R")
    source("R/fetch_hydrology.R")
    source("R/fetch_water_quality.R")
    source("R/fetch_zooplankton.R")
    source("R/fetch_fish.R")
    source("R/fetch_salmon_hab.R")
    source("R/compute_indicators.R")

    config      <- yaml::read_yaml("config/indicators.yml")
    wy_res      <- fetch_water_year_indices(mode = mode, allow_fallback = allow_fallback)
    dayflow_res <- fetch_dayflow(mode = mode, allow_fallback = allow_fallback)
    wq_res      <- fetch_water_quality(mode = mode, allow_fallback = allow_fallback)
    zoop_res    <- fetch_zooplankton(mode = mode, allow_fallback = allow_fallback)
    fish_res    <- fetch_fish_all(mode = mode, allow_fallback = allow_fallback)
    sacpass_res <- fetch_sacpass(mode = mode, allow_fallback = allow_fallback)
    veg_res     <- fetch_aquatic_veg(mode = mode, allow_fallback = allow_fallback)

    bundle <- compute_all_indicators(
      wy_res = wy_res, dayflow_res = dayflow_res, wq_res = wq_res,
      zoop_res = zoop_res, fish_res = fish_res, sacpass_res = sacpass_res,
      veg_res = veg_res, config = config, out_dir = config$settings$processed_dir,
      data_mode = mode
    )
    message("Processed indicators written for report_year = ", bundle$report_year)
  }

  verify_processed_outputs("data/processed")

  if (!isTRUE(skip_render)) {
    quarto_bin <- Sys.which("quarto")
    if (!nzchar(quarto_bin)) {
      win_default <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/quarto.exe"
      if (file.exists(win_default)) quarto_bin <- win_default
    }
    if (!nzchar(quarto_bin)) {
      stop("Quarto CLI not found on PATH. Install Quarto or run `quarto render report` manually.", call. = FALSE)
    }
    message("Rendering Quarto website to docs/ using: ", quarto_bin)
    status <- system2(quarto_bin, args = c("render", "report"))
    if (!identical(status, 0L)) {
      stop("Quarto render failed with exit status ", status, ". Build aborted.", call. = FALSE)
    }
    message("=== Build complete! Open docs/index.html to inspect the report. ===")
  }

  invisible(TRUE)
}

# Parse CLI flags (works cleanly both via Rscript and when sourced in RStudio)
.args <- commandArgs(trailingOnly = TRUE)
.mode <- "live"
.allow_fallback <- NULL
.skip_render <- FALSE

for (.a in .args) {
  if (grepl("^--mode=", .a)) .mode <- sub("^--mode=", "", .a)
  if (identical(.a, "--allow-fallback")) .allow_fallback <- TRUE
  if (identical(.a, "--skip-render")) .skip_render <- TRUE
}
if (is.null(.allow_fallback)) .allow_fallback <- (.mode == "offline")

run_iep_pipeline(mode = .mode, allow_fallback = .allow_fallback, skip_render = .skip_render)
