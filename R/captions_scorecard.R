# R/captions_scorecard.R
# Data-driven statistical caption generator, WCAG alt-text builder,
# seasonal executive synthesis generator, and interactive Estuary Status Scorecard.

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(htmltools)
})

#' Format Numeric Value(s) Cleanly Based on Magnitude (Vectorized)
fmt_val <- function(x) {
  vapply(as.numeric(x), function(val) {
    if (is.na(val)) return("NA")
    ax <- abs(val)
    if (ax >= 1000) return(formatC(round(val, 0), format = "d", big.mark = ","))
    if (ax >= 100)  return(formatC(val, format = "f", digits = 0))
    if (ax >= 10)   return(formatC(val, format = "f", digits = 1))
    if (ax >= 1)    return(formatC(val, format = "f", digits = 2))
    formatC(val, format = "f", digits = 2)
  }, character(1))
}

#' Format Ordinal Percentile(s) (e.g., 78 -> "78th") (Vectorized)
fmt_ordinal <- function(p) {
  vapply(as.numeric(p), function(val) {
    p_int <- as.integer(round(val))
    if (is.na(p_int)) return("NA")
    suf <- if (p_int %% 100 %in% 11:13) "th"
           else if (p_int %% 10 == 1) "st"
           else if (p_int %% 10 == 2) "nd"
           else if (p_int %% 10 == 3) "rd"
           else "th"
    paste0(p_int, suf)
  }, character(1))
}

#' Format Unit String Naturally for Prose Captions
format_caption_unit <- function(u) {
  if (is.null(u) || length(u) == 0L || is.na(u) || !nzchar(trimws(u))) return("")
  u_trim <- trimws(as.character(u))
  switch(
    u_trim,
    "1,000 cfs"                           = " thousand cfs",
    "km from Golden Gate"                 = " km",
    "Abundance Index"                     = "",
    "Year-Class Index (YCI)"              = "",
    "% of Delta observations"             = "%",
    "Relative frequency (Delta)"          = "%",
    "% wetted area (N. & Central Delta)"  = "%",
    "Adult escapement (fish)"             = " fish",
    "Estimated total passage (fish)"      = " fish",
    "Mean CPUE (fish / 10,000 m³)"        = " fish / 10,000 m³",
    "CPUE (fish / 1,000 trap hrs)"        = " fish / 1,000 trap hrs",
    "CPUE Index (unmarked fish)"          = " CPUE",
    "CPUE Index (fish / m³)"              = " fish / m³",
    "Mean daily CPUE"                     = " daily CPUE",
    paste0(" ", u_trim)
  )
}

#' Generate Rich Dual-Audience Statistical Caption for Any Indicator Series
#'
#' Replaces the legacy +/-10% smr_caption() rule with exact latest value,
#' historical percentile, long-term average, and recent 15-year norm comparison.
generate_rich_caption <- function(summary_row, label = NULL) {
  if (is.null(summary_row) || nrow(summary_row) == 0L) {
    return("Data pending for this indicator.")
  }
  r <- summary_row[1, ]
  nm <- if (!is.null(label)) label else paste(r$region, r$indicator_id)
  unit_str <- format_caption_unit(r$units)

  lt_rel <- dplyr::case_when(
    is.na(r$lt_mean) || r$lt_mean == 0 ~ "",
    r$latest_value > r$lt_mean * 1.10  ~ "above",
    r$latest_value < r$lt_mean * 0.90  ~ "below",
    TRUE ~ "near"
  )

  rec_rel <- dplyr::case_when(
    r$recent_status == "Above Recent Norm" ~ "above",
    r$recent_status == "Below Recent Norm" ~ "below",
    r$recent_status == "Near Recent Norm"  ~ "near",
    TRUE ~ NA_character_
  )

  status_note <- if (identical(r$survey_status, "discontinued")) {
    sprintf(" (Survey discontinued after %d.)", r$latest_year)
  } else if (identical(r$survey_status, "reorganized")) {
    sprintf(" (Legacy series through %d; program reorganized.)", r$latest_year)
  } else {
    ""
  }

  base_txt <- sprintf(
    "In %s %d, %s was **%s%s** (%s percentile since %d)—%s the long-term mean (%s%s)",
    r$season, r$latest_year, nm,
    fmt_val(r$latest_value), unit_str,
    fmt_ordinal(r$hist_percentile), r$start_year,
    lt_rel, fmt_val(r$lt_mean), unit_str
  )

  if (!is.na(rec_rel) && !is.na(r$recent_mean)) {
    paste0(base_txt, sprintf(" and %s the recent 15-year mean (%s%s).%s",
                             rec_rel, fmt_val(r$recent_mean), unit_str, status_note))
  } else {
    paste0(base_txt, ".", status_note)
  }
}

#' Generate WCAG-Compliant Alt Text
generate_alt_text <- function(series_df, title_label) {
  if (is.null(series_df) || nrow(series_df) == 0L) return(paste("Time series plot of", title_label))
  sprintf(
    "Time series of %s from %d to %d. Values range from %s to %s %s.",
    title_label,
    min(series_df$year, na.rm = TRUE),
    max(series_df$year, na.rm = TRUE),
    fmt_val(min(series_df$value, na.rm = TRUE)),
    fmt_val(max(series_df$value, na.rm = TRUE)),
    unique(stats::na.omit(series_df$units))[1]
  )
}

#' Auto-Generate 3-4 Executive Synthesis Bullets for Top of Each Seasonal Page
build_seasonal_highlights <- function(summary_df, wy_df, season_name, config) {
  s_df <- dplyr::filter(summary_df, season == season_name)
  bullets <- c()

  # 1. Hydrology bullet
  fl <- dplyr::filter(s_df, indicator_id == "outflow")
  x2 <- dplyr::filter(s_df, indicator_id == "x2")
  if (nrow(fl) > 0L) {
    wy_row <- wy_df %>%
      dplyr::filter(valley == "Sacramento Valley", water_year == fl$latest_year[1])
    wy_txt <- if (nrow(wy_row) > 0L) sprintf(" during a **%s** water year", wy_row$wy_type[1]) else ""
    x2_txt <- if (nrow(x2) > 0L) sprintf(", positioning the 2 PSU salinity isohaline (X2) at **%s km**", fmt_val(x2$latest_value[1])) else ""
    bullets <- c(bullets, sprintf(
      "**Hydrology:** %s %d Net Delta Outflow averaged **%s thousand cfs** (%s percentile since %d)%s%s.",
      season_name, fl$latest_year[1], fmt_val(fl$latest_value[1]),
      fmt_ordinal(fl$hist_percentile[1]), fl$start_year[1], wy_txt, x2_txt
    ))
  }

  # 2. Water quality bullet (Delta focus)
  dt_sec <- dplyr::filter(s_df, indicator_id == "secchi", region == "Delta")
  dt_tmp <- dplyr::filter(s_df, indicator_id == "temp", region == "Delta")
  dt_sal <- dplyr::filter(s_df, indicator_id == "salinity", region == "Delta")
  if (nrow(dt_sec) > 0L && nrow(dt_tmp) > 0L) {
    sal_txt <- if (nrow(dt_sal) > 0L) sprintf(" and salinity **%s PSU**", fmt_val(dt_sal$latest_value[1])) else ""
    bullets <- c(bullets, sprintf(
      "**Water Quality (Delta):** In %d, Secchi depth averaged **%s cm** (%s), water temperature **%s °C** (%s)%s.",
      dt_sec$latest_year[1],
      fmt_val(dt_sec$latest_value[1]), tolower(dt_sec$recent_status[1]),
      fmt_val(dt_tmp$latest_value[1]), tolower(dt_tmp$recent_status[1]),
      sal_txt
    ))
  }

  # 3. Food web bullet
  zp_ss <- dplyr::filter(s_df, indicator_id == "zoop_total", region == "Suisun")
  if (nrow(zp_ss) > 0L) {
    bullets <- c(bullets, sprintf(
      "**Lower Food Web (Suisun):** Total zooplankton biomass averaged **%s mg C/m³** in %d (%s percentile; %s).",
      fmt_val(zp_ss$latest_value[1]), zp_ss$latest_year[1],
      fmt_ordinal(zp_ss$hist_percentile[1]), tolower(zp_ss$recent_status[1])
    ))
  }

  # 4. Fish bullet (top active fish indicators in this season)
  fish_s <- s_df %>%
    dplyr::filter(!indicator_id %in% c("outflow", "x2", "salinity", "secchi", "temp", "chla",
                                       "zoop_total", "microcystis", "aquatic_veg"),
                  survey_status == "active")
  if (nrow(fish_s) > 0L) {
    n_below <- sum(fish_s$recent_status == "Below Recent Norm", na.rm = TRUE)
    n_above <- sum(fish_s$recent_status == "Above Recent Norm", na.rm = TRUE)
    n_near  <- sum(fish_s$recent_status == "Near Recent Norm", na.rm = TRUE)
    bullets <- c(bullets, sprintf(
      "**Fisheries Snapshot:** Across %d active %s fish indicators, **%d** are above, **%d** near, and **%d** below their recent 15-year averages.",
      nrow(fish_s), tolower(season_name), n_above, n_near, n_below
    ))
  }

  bullets
}

#' Render Interactive Executive Estuary Status Scorecard Table
#'
#' Uses `reactable` when installed, with a clean Bootstrap 5 HTML table fallback.
build_scorecard_table <- function(summary_df, config) {
  # Map indicator metadata & page links
  meta_tbl <- purrr::imap_dfr(config$indicators, function(m, id) {
    dplyr::tibble(
      indicator_id = id,
      Indicator    = as.character(m$short_title %||% m$title),
      Guild        = as.character(m$guild %||% "Other")
    )
  })

  # Select representative regional slice for regional metrics (Delta & Suisun) + all estuary-wide metrics
  sc_df <- summary_df %>%
    dplyr::filter(region %in% c("Estuary-wide", "Delta", "Suisun")) %>%
    dplyr::left_join(meta_tbl, by = "indicator_id") %>%
    dplyr::mutate(
      Page = paste0(tolower(season), ".html"),
      Display_Indicator = dplyr::if_else(
        region == "Estuary-wide", Indicator, paste0(Indicator, " (", region, ")")
      ),
      Latest = paste0(fmt_val(latest_value), " ", units, " (", latest_year, ")"),
      Trend  = dplyr::case_when(
        trend_direction == "Increasing" ~ "▲ Increasing",
        trend_direction == "Decreasing" ~ "▼ Decreasing",
        trend_direction == "Stable"     ~ "● Stable",
        TRUE ~ "—"
      )
    ) %>%
    dplyr::select(
      Season = season,
      Guild,
      Indicator = Display_Indicator,
      Latest,
      `Hist. Percentile` = hist_percentile,
      `vs. Recent 15-Yr` = recent_status,
      `10-Yr Trend` = Trend,
      Page
    ) %>%
    dplyr::arrange(factor(Season, levels = c("Spring", "Summer", "Fall", "Winter")), Guild, Indicator)

  badge_class <- function(status) {
    dplyr::case_when(
      status == "Above Recent Norm" ~ "status-pill status-above",
      status == "Near Recent Norm"  ~ "status-pill status-near",
      status == "Below Recent Norm" ~ "status-pill status-below",
      TRUE ~ "status-pill status-legacy"
    )
  }

  if (requireNamespace("reactable", quietly = TRUE)) {
    return(reactable::reactable(
      sc_df,
      filterable = TRUE,
      searchable = TRUE,
      defaultPageSize = 15,
      striped = TRUE,
      highlight = TRUE,
      compact = TRUE,
      columns = list(
        Page = reactable::colDef(show = FALSE),
        Season = reactable::colDef(maxWidth = 85),
        Guild  = reactable::colDef(maxWidth = 140),
        Indicator = reactable::colDef(
          minWidth = 200,
          cell = function(value, index) {
            htmltools::tags$a(href = sc_df$Page[index], value, style = "font-weight: 600;")
          }
        ),
        `Hist. Percentile` = reactable::colDef(
          maxWidth = 135,
          cell = function(value) {
            if (is.na(value)) return("—")
            pct <- round(value)
            htmltools::div(
              style = "display:flex; align-items:center; gap:6px;",
              htmltools::div(
                style = "flex:1; background:#e9ecef; height:8px; border-radius:4px; overflow:hidden;",
                htmltools::div(style = sprintf("width:%d%%; height:100%%; background:#006699;", pct))
              ),
              htmltools::span(style = "font-size:0.82rem; min-width:34px;", fmt_ordinal(pct))
            )
          }
        ),
        `vs. Recent 15-Yr` = reactable::colDef(
          maxWidth = 155,
          cell = function(value) {
            htmltools::span(class = badge_class(value), value)
          }
        ),
        `10-Yr Trend` = reactable::colDef(maxWidth = 115)
      )
    ))
  }

  # Clean Bootstrap 5 HTML fallback if reactable is not installed
  rows_html <- lapply(seq_len(nrow(sc_df)), function(i) {
    r <- sc_df[i, ]
    htmltools::tags$tr(
      htmltools::tags$td(r$Season),
      htmltools::tags$td(r$Guild),
      htmltools::tags$td(htmltools::tags$a(href = r$Page, r$Indicator)),
      htmltools::tags$td(r$Latest),
      htmltools::tags$td(fmt_ordinal(r$`Hist. Percentile`)),
      htmltools::tags$td(htmltools::span(class = badge_class(r$`vs. Recent 15-Yr`), r$`vs. Recent 15-Yr`)),
      htmltools::tags$td(r$`10-Yr Trend`)
    )
  })

  htmltools::div(
    class = "table-responsive",
    htmltools::tags$table(
      class = "table table-sm table-striped table-hover iep-scorecard-table",
      htmltools::tags$thead(htmltools::tags$tr(
        htmltools::tags$th("Season"), htmltools::tags$th("Guild"), htmltools::tags$th("Indicator"),
        htmltools::tags$th("Latest Value"), htmltools::tags$th("Hist. %ile"),
        htmltools::tags$th("vs. Recent 15-Yr"), htmltools::tags$th("10-Yr Trend")
      )),
      htmltools::tags$tbody(rows_html)
    )
  )
}
