# report/_common.R
# Shared setup sourced by every Quarto page to load processed indicator summaries,
# configuration metadata, caption builders, and visualization helpers.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(scales)
  library(yaml)
  library(jsonlite)
  library(htmltools)
  library(purrr)
  library(knitr)
})

# Resolve repo root whether executed from repo root or report/
REPO_ROOT <- if (file.exists("config/indicators.yml")) "." else ".."
repo_path <- function(...) file.path(REPO_ROOT, ...)

source(repo_path("R", "utils_seasons.R"))
source(repo_path("R", "captions_scorecard.R"))
source(repo_path("R", "plots_viz.R"))

CONFIG          <- yaml::read_yaml(repo_path("config", "indicators.yml"))
PROC_DIR        <- repo_path(CONFIG$settings$processed_dir)
INDICATORS_ALL  <- readr::read_csv(file.path(PROC_DIR, "indicators_all.csv"), show_col_types = FALSE)
INDICATOR_SUM   <- readr::read_csv(file.path(PROC_DIR, "indicator_summary.csv"), show_col_types = FALSE)
WATER_YEARS     <- readr::read_csv(file.path(PROC_DIR, "water_years.csv"), show_col_types = FALSE)
ZOOP_DETAIL     <- readr::read_csv(file.path(PROC_DIR, "zooplankton_detail.csv"), show_col_types = FALSE)
MVI_DETAIL      <- readr::read_csv(file.path(PROC_DIR, "microcystis_detail.csv"), show_col_types = FALSE)
VEG_DETAIL      <- readr::read_csv(file.path(PROC_DIR, "aquatic_veg_detail.csv"), show_col_types = FALSE)
PROVENANCE_JSON <- jsonlite::read_json(file.path(PROC_DIR, "provenance.json"), simplifyVector = TRUE)
REPORT_YEAR     <- as.integer(PROVENANCE_JSON$report_year)

#' Emit an htmltools tag cleanly inside a Quarto `results: asis` chunk.
#' Wrapping in a Pandoc raw HTML fence (```{=html}) prevents Pandoc from
#' interpreting 4-space-indented nested HTML tags as Markdown code blocks.
emit_html <- function(x) {
  if (is.null(x)) return(invisible(NULL))
  cat("\n```{=html}\n", as.character(x), "\n```\n\n", sep = "")
}

#' Render Standardized Ecological & Management Context Card (Replaces Legacy Clipart)
render_context_card <- function(ind_id) {
  m <- CONFIG$indicators[[ind_id]]
  if (is.null(m)) return(invisible(NULL))

  status_badge <- switch(
    m$survey_status %||% "active",
    "discontinued" = htmltools::span(class = "status-pill status-legacy", "Discontinued Survey (Historical)"),
    "reorganized"  = htmltools::span(class = "status-pill status-legacy", "Program Reorganized"),
    htmltools::span(class = "status-pill status-near", "Active Monitoring")
  )

  htmltools::div(
    class = "context-card",
    htmltools::div(
      htmltools::span(class = "guild-badge", m$guild),
      status_badge,
      htmltools::span(style = "font-size:0.82rem; color:#5c7080; margin-left:6px;", m$source_program)
    ),
    htmltools::tags$p(style = "margin:0.45rem 0 0.25rem 0;", htmltools::strong("Management Relevance: "), m$management_relevance),
    htmltools::tags$p(style = "margin:0;", htmltools::strong("Ecological Context: "), m$ecological_context)
  )
}

#' Render Shared Legend Bar Explaining Dual Baselines, IQR Ribbon, and Missing Markers
render_baseline_legend <- function(include_iqr = TRUE) {
  htmltools::div(
    class = "baseline-legend",
    htmltools::span(htmltools::span(class = "legend-swatch-red"), "Long-term mean (full record)"),
    htmltools::span(htmltools::span(class = "legend-swatch-teal"), "Recent 15-year mean"),
    if (include_iqr) htmltools::span(htmltools::span(class = "legend-swatch-iqr"), "Inter-station / monthly IQR (25th–75th %ile)"),
    htmltools::span(htmltools::span(class = "legend-swatch-miss", "▲"), "Missing / pending survey")
  )
}

#' Render Reference Citation Footer + Collapsible Methods & Data Download Block
render_citation_drawer <- function(ind_id, season_name = NULL) {
  m <- CONFIG$indicators[[ind_id]]
  if (is.null(m)) return(invisible(NULL))

  sub_df <- INDICATORS_ALL %>%
    dplyr::filter(indicator_id == ind_id)
  if (!is.null(season_name)) sub_df <- dplyr::filter(sub_df, season == season_name)

  # Embed lightweight base64 CSV download link directly in HTML (works offline & on GitHub Pages)
  csv_txt <- paste(utils::capture.output(utils::write.csv(sub_df, row.names = FALSE)), collapse = "\n")
  dl_href <- paste0("data:text/csv;charset=utf-8,", utils::URLencode(csv_txt, reserved = TRUE))
  dl_name <- paste0("IEP_", ind_id, if (!is.null(season_name)) paste0("_", tolower(season_name)) else "", ".csv")

  htmltools::tags$details(
    style = "margin: 0.6rem 0 1.4rem 0; font-size: 0.88rem;",
    htmltools::tags$summary(style = "cursor:pointer; font-weight:600; color:#0f3d56;",
                            "Reference, Survey Notes & Download Plotted Data (CSV)"),
    htmltools::div(
      style = "padding: 0.65rem 0.9rem; background:#f8fafb; border:1px solid #e1eaef; border-radius:6px; margin-top:0.35rem;",
      htmltools::tags$p(style = "margin-bottom:0.35rem;",
                        htmltools::strong("Reference: "),
                        m$key_reference, " ",
                        if (!is.null(m$citation_url)) htmltools::tags$a(href = m$citation_url, target = "_blank", "[Link]")),
      htmltools::tags$a(
        href = dl_href, download = dl_name,
        class = "btn btn-sm btn-outline-primary",
        paste0("Download ", dl_name, " (", nrow(sub_df), " rows)")
      )
    )
  )
}

`%||%` <- function(a, b) if (!is.null(a)) a else b
