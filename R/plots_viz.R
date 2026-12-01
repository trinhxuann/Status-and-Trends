# R/plots_viz.R
# Publication-grade IEP Status & Trends visualizations with interactive ggiraph
# tooltips (graceful static ggplot2 fallback), dual Long-Term + Recent 15-Year
# baselines, IQR uncertainty ribbons, Water Year Type context, regime-shift
# markers, and an interactive Leaflet Bay-Delta monitoring map.

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(scales)
})

WY_COLORS <- c(
  "Critical"     = "#c0392b",
  "Dry"          = "#e67e22",
  "Below Normal" = "#f1c40f",
  "Above Normal" = "#27ae60",
  "Wet"          = "#1f78b4"
)

ZOOP_COLORS <- c(
  "Calanoids"   = "#1b7837",
  "Mysids"      = "#006699",
  "Cladocerans" = "#76b7b2",
  "Cyclopoids"  = "#b2875e"
)

MVI_COLORS <- c(
  "Very High" = "#a50026",
  "High"      = "#f46d43",
  "Medium"    = "#fee08b",
  "Low"       = "#abd9e9"
)

#' Standardized Clean IEP Quarto Report ggplot2 Theme
theme_iep_report <- function(base_size = 10.5) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title         = ggplot2::element_text(face = "bold", color = "#0f3d56", size = base_size + 1.5, margin = ggplot2::margin(b = 4)),
      plot.subtitle      = ggplot2::element_text(color = "#4a5d6a", size = base_size - 1, margin = ggplot2::margin(b = 6)),
      axis.title         = ggplot2::element_text(color = "#2c3e50", face = "bold", size = base_size - 0.5),
      axis.text          = ggplot2::element_text(color = "#34495e", size = base_size - 1),
      panel.grid.minor   = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(color = "#eef2f5", linewidth = 0.35),
      panel.grid.major.y = ggplot2::element_line(color = "#e5eaee", linewidth = 0.4),
      legend.position    = "bottom",
      legend.title       = ggplot2::element_text(size = base_size - 1, face = "bold"),
      legend.text        = ggplot2::element_text(size = base_size - 1.5),
      legend.margin      = ggplot2::margin(t = 2, b = 0),
      strip.text         = ggplot2::element_text(face = "bold", color = "#0f3d56", size = base_size),
      strip.background   = ggplot2::element_rect(fill = "#f1f6f9", color = NA),
      plot.margin        = ggplot2::margin(t = 6, r = 8, b = 4, l = 6)
    )
}

#' Wrap ggplot in Interactive ggiraph Widget When Available
render_interactive <- function(p, width_svg = 6.5, height_svg = 3.8) {
  if (requireNamespace("ggiraph", quietly = TRUE)) {
    return(ggiraph::girafe(
      ggobj = p,
      width_svg = width_svg,
      height_svg = height_svg,
      options = list(
        ggiraph::opts_tooltip(
          css = "background:#0f3d56;color:#ffffff;padding:6px 10px;border-radius:6px;font-size:12px;font-family:sans-serif;box-shadow:0 2px 8px rgba(0,0,0,0.25);"
        ),
        ggiraph::opts_hover(css = "opacity:0.85;cursor:pointer;"),
        ggiraph::opts_sizing(rescale = TRUE, width = 1)
      )
    ))
  }
  p
}

#' Plot Sacramento & San Joaquin Valley Water Year Hydrologic Classification
plot_water_years <- function(wy_df, start_year = 1966L, report_year = 2025L) {
  df <- wy_df %>%
    dplyr::filter(water_year >= start_year, water_year <= max(report_year, max(water_year, na.rm = TRUE))) %>%
    dplyr::mutate(
      wy_type = factor(as.character(wy_type), levels = names(WY_COLORS)),
      tooltip = sprintf("<b>%s — WY %d</b><br>Index: %.2f<br>Classification: %s", valley, water_year, index, wy_type)
    )

  means_df <- df %>%
    dplyr::group_by(valley) %>%
    dplyr::summarise(lt_mean = mean(index, na.rm = TRUE), .groups = "drop")

  p <- ggplot2::ggplot(df, ggplot2::aes(x = water_year, y = index, fill = wy_type))
  if (requireNamespace("ggiraph", quietly = TRUE)) {
    p <- p + ggiraph::geom_col_interactive(ggplot2::aes(tooltip = tooltip, data_id = paste(valley, water_year)), width = 0.82)
  } else {
    p <- p + ggplot2::geom_col(width = 0.82)
  }

  p <- p +
    ggplot2::geom_hline(data = means_df, ggplot2::aes(yintercept = lt_mean),
                        linetype = "dashed", color = "#c0392b", linewidth = 0.7) +
    ggplot2::facet_wrap(~valley, ncol = 1, scales = "free_y") +
    ggplot2::scale_fill_manual(values = WY_COLORS, name = "Water Year Type", drop = FALSE) +
    ggplot2::scale_x_continuous(breaks = scales::pretty_breaks(n = 10)) +
    ggplot2::labs(
      x = "Water Year",
      y = "Hydrologic Index",
      subtitle = "Dashed red line = long-term mean since 1966"
    ) +
    theme_iep_report(base_size = 10.5)

  render_interactive(p, width_svg = 8.5, height_svg = 5.0)
}

#' Plot Continuous Environmental Time Series (Line + IQR Ribbon + Dual Baselines)
plot_env_timeseries <- function(df, summary_row, title = NULL, y_label = "",
                                start_year = 1966L, report_year = 2025L,
                                show_regime_markers = FALSE, y_limits = NULL,
                                width_svg = 4.6, height_svg = 3.4) {
  df <- df %>%
    dplyr::filter(year >= start_year, year <= report_year) %>%
    dplyr::arrange(year) %>%
    dplyr::mutate(
      wy_lbl = dplyr::if_else(is.na(wy_type), "Unknown", as.character(wy_type)),
      iqr_txt = dplyr::if_else(!is.na(q25) & !is.na(q75),
                               sprintf("<br>IQR: %s – %s (n=%d)", fmt_val(q25), fmt_val(q75), n), ""),
      tooltip = sprintf("<b>%d</b> (%s WY)<br>%s: <b>%s %s</b>%s",
                        year, wy_lbl, y_label, fmt_val(value), units, iqr_txt)
    )

  lt_mean  <- if (!is.null(summary_row) && nrow(summary_row) > 0L) summary_row$lt_mean[1] else mean(df$value, na.rm = TRUE)
  rec_mean <- if (!is.null(summary_row) && nrow(summary_row) > 0L) summary_row$recent_mean[1] else NA_real_

  # Missing years within active span
  span_yrs <- seq.int(min(df$year, na.rm = TRUE), report_year)
  miss_yrs <- setdiff(span_yrs, df$year)
  miss_df  <- dplyr::tibble(year = miss_yrs, y = if (!is.null(y_limits)) y_limits[1] else min(df$value, na.rm = TRUE) * 0.95)

  p <- ggplot2::ggplot(df, ggplot2::aes(x = year, y = value))

  if (show_regime_markers) {
    if (start_year <= 1987L && min(df$year, na.rm = TRUE) <= 1987L) {
      p <- p + ggplot2::geom_vline(xintercept = 1987, linetype = "dotted", color = "#7f8c8d", linewidth = 0.5)
    }
    if (start_year <= 2002L) {
      p <- p + ggplot2::geom_vline(xintercept = 2002, linetype = "dotted", color = "#8e44ad", linewidth = 0.5)
    }
  }

  # Inter-station / monthly IQR uncertainty ribbon when available
  if (any(!is.na(df$q25) & !is.na(df$q75))) {
    p <- p + ggplot2::geom_ribbon(ggplot2::aes(ymin = q25, ymax = q75), fill = "#006699", alpha = 0.14)
  }

  p <- p +
    ggplot2::geom_line(color = "#0f3d56", linewidth = 0.75) +
    ggplot2::geom_hline(yintercept = lt_mean, linetype = "dashed", color = "#c0392b", linewidth = 0.65)

  if (!is.na(rec_mean)) {
    p <- p + ggplot2::geom_hline(yintercept = rec_mean, linetype = "dotdash", color = "#00897b", linewidth = 0.65)
  }

  if (requireNamespace("ggiraph", quietly = TRUE)) {
    p <- p + ggiraph::geom_point_interactive(
      ggplot2::aes(tooltip = tooltip, data_id = year),
      color = "#0f3d56", fill = "#ffffff", shape = 21, size = 1.9, stroke = 0.85
    )
  } else {
    p <- p + ggplot2::geom_point(color = "#0f3d56", size = 1.6)
  }

  if (nrow(miss_df) > 0L) {
    p <- p + ggplot2::geom_point(data = miss_df, ggplot2::aes(x = year, y = y),
                                 shape = 24, size = 2.0, fill = "#e67e22", color = "#5d4037", inherit.aes = FALSE)
  }

  p <- p +
    ggplot2::scale_x_continuous(limits = c(start_year, report_year), breaks = scales::pretty_breaks(n = 6)) +
    ggplot2::labs(title = title, x = "Year", y = y_label) +
    theme_iep_report(base_size = 9.8)

  if (!is.null(y_limits)) {
    p <- p + ggplot2::coord_cartesian(ylim = y_limits)
  }

  render_interactive(p, width_svg = width_svg, height_svg = height_svg)
}

#' Plot Fish Abundance / CPUE Bar Chart (Water Year Type Colored + Dual Baselines)
plot_fish_bar <- function(df, summary_row, title = NULL, y_label = "Index",
                          view = c("all", "recent"), report_year = 2025L,
                          recent_start = 2004L, show_regime_markers = TRUE,
                          width_svg = 7.2, height_svg = 3.8) {
  view <- match.arg(view)
  x_min <- if (view == "recent") recent_start else 1966L

  df_plot <- df %>%
    dplyr::filter(year >= x_min, year <= report_year) %>%
    dplyr::mutate(
      wy_fill = factor(dplyr::if_else(is.na(wy_type), "Below Normal", as.character(wy_type)),
                       levels = names(WY_COLORS)),
      tooltip = sprintf("<b>%d</b> (%s WY)<br>%s: <b>%s %s</b>",
                        year, wy_fill, y_label, fmt_val(value), units)
    )

  if (nrow(df_plot) == 0L) {
    return(ggplot2::ggplot() + ggplot2::annotate("text", x = 0, y = 0, label = "No data in selected window") + ggplot2::theme_void())
  }

  lt_mean  <- if (!is.null(summary_row) && nrow(summary_row) > 0L) summary_row$lt_mean[1] else mean(df$value, na.rm = TRUE)
  rec_mean <- if (!is.null(summary_row) && nrow(summary_row) > 0L) summary_row$recent_mean[1] else NA_real_

  span_yrs <- seq.int(max(x_min, min(df$year, na.rm = TRUE)), report_year)
  miss_yrs <- setdiff(span_yrs, df_plot$year)
  miss_df  <- dplyr::tibble(year = miss_yrs, y = 0)

  p <- ggplot2::ggplot(df_plot, ggplot2::aes(x = year, y = value, fill = wy_fill))

  if (show_regime_markers && view == "all") {
    if (min(df$year, na.rm = TRUE) <= 1987L) {
      p <- p + ggplot2::geom_vline(xintercept = 1987, linetype = "dotted", color = "#7f8c8d", linewidth = 0.5)
    }
    p <- p + ggplot2::geom_vline(xintercept = 2002, linetype = "dotted", color = "#8e44ad", linewidth = 0.5)
  }

  if (requireNamespace("ggiraph", quietly = TRUE)) {
    p <- p + ggiraph::geom_col_interactive(ggplot2::aes(tooltip = tooltip, data_id = year), width = 0.78)
  } else {
    p <- p + ggplot2::geom_col(width = 0.78)
  }

  # Reference baselines
  if (view == "all" && !is.na(lt_mean)) {
    p <- p + ggplot2::geom_hline(yintercept = lt_mean, linetype = "dashed", color = "#c0392b", linewidth = 0.7)
  }
  if (!is.na(rec_mean)) {
    p <- p + ggplot2::geom_hline(yintercept = rec_mean, linetype = "dotdash", color = "#00897b", linewidth = 0.7)
  }

  if (nrow(miss_df) > 0L) {
    p <- p + ggplot2::geom_point(data = miss_df, ggplot2::aes(x = year, y = y),
                                 shape = 24, size = 2.2, fill = "#e67e22", color = "#5d4037", inherit.aes = FALSE)
  }

  sub_txt <- if (view == "all") {
    "Red dashed = full-record mean | Teal dot-dash = recent 15-yr mean | Bars colored by Water Year Type"
  } else {
    "Teal dot-dash = recent 15-yr mean (zoomed y-axis) | Bars colored by Water Year Type"
  }

  p <- p +
    ggplot2::scale_fill_manual(values = WY_COLORS, name = "Water Year", drop = FALSE) +
    ggplot2::scale_x_continuous(limits = c(x_min - 0.5, report_year + 0.5), breaks = scales::pretty_breaks(n = 8)) +
    ggplot2::scale_y_continuous(labels = scales::label_comma(), expand = ggplot2::expansion(mult = c(0.02, 0.08))) +
    ggplot2::labs(title = title, subtitle = sub_txt, x = "Year", y = y_label) +
    theme_iep_report(base_size = 10)

  render_interactive(p, width_svg = width_svg, height_svg = height_svg)
}

#' Plot Stacked Zooplankton Biomass by Taxonomic Group (Regional)
plot_zoop_stacked <- function(zoop_detail_df, summary_row, region_name, season_name,
                              report_year = 2025L, y_max = NULL,
                              width_svg = 4.6, height_svg = 3.5) {
  df <- zoop_detail_df %>%
    dplyr::filter(season == season_name, region == region_name, year <= report_year) %>%
    dplyr::mutate(
      taxon_group = factor(taxon_group, levels = c("Calanoids", "Mysids", "Cladocerans", "Cyclopoids")),
      tooltip = sprintf("<b>%d — %s</b><br>%s: <b>%s mg C/m³</b>", year, region_name, taxon_group, fmt_val(bpue_mg))
    )

  lt_mean  <- if (!is.null(summary_row) && nrow(summary_row) > 0L) summary_row$lt_mean[1] else NA_real_
  rec_mean <- if (!is.null(summary_row) && nrow(summary_row) > 0L) summary_row$recent_mean[1] else NA_real_

  p <- ggplot2::ggplot(df, ggplot2::aes(x = year, y = bpue_mg, fill = taxon_group)) +
    ggplot2::geom_area(position = "stack", alpha = 0.9) +
    ggplot2::scale_fill_manual(values = ZOOP_COLORS, name = NULL) +
    ggplot2::scale_x_continuous(limits = c(1975, report_year), breaks = scales::pretty_breaks(n = 5)) +
    ggplot2::labs(title = region_name, x = "Year", y = "Biomass (mg C/m³)") +
    theme_iep_report(base_size = 9.5)

  if (!is.na(lt_mean))  p <- p + ggplot2::geom_hline(yintercept = lt_mean, linetype = "dashed", color = "#c0392b", linewidth = 0.65)
  if (!is.na(rec_mean)) p <- p + ggplot2::geom_hline(yintercept = rec_mean, linetype = "dotdash", color = "#00897b", linewidth = 0.65)
  if (!is.null(y_max))  p <- p + ggplot2::coord_cartesian(ylim = c(0, y_max))

  render_interactive(p, width_svg = width_svg, height_svg = height_svg)
}

#' Plot Summer Microcystis Severity Stacked Bar Chart
plot_microcystis_stacked <- function(mvi_detail_df, report_year = 2025L) {
  df <- mvi_detail_df %>%
    dplyr::filter(severity != "Absent", year >= 2007L, year <= report_year) %>%
    dplyr::mutate(
      severity = factor(as.character(severity), levels = c("Very High", "High", "Medium", "Low")),
      tooltip  = sprintf("<b>Summer %d</b><br>Severity: %s<br>Frequency: %.1f%% (n=%d)",
                         year, severity, frequency * 100, n_total)
    )

  p <- ggplot2::ggplot(df, ggplot2::aes(x = year, y = frequency * 100, fill = severity))
  if (requireNamespace("ggiraph", quietly = TRUE)) {
    p <- p + ggiraph::geom_col_interactive(ggplot2::aes(tooltip = tooltip, data_id = paste(year, severity)), width = 0.78)
  } else {
    p <- p + ggplot2::geom_col(width = 0.78)
  }

  p <- p +
    ggplot2::scale_fill_manual(values = MVI_COLORS, name = "Bloom Severity") +
    ggplot2::scale_x_continuous(limits = c(2006.5, report_year + 0.5), breaks = scales::pretty_breaks(n = 8)) +
    ggplot2::labs(x = "Year", y = "% of Delta Observations",
                  subtitle = "Percentage of EMP & STN Summer Delta observations with visible Microcystis colonies (MVI 2–5)") +
    theme_iep_report(base_size = 10)

  render_interactive(p, width_svg = 7.5, height_svg = 3.8)
}

#' Plot Summer Delta Aquatic Vegetation (SAV & FAV) Stacked Bar Chart
plot_aquatic_veg_stacked <- function(veg_detail_df, summary_row, report_year = 2025L) {
  df <- veg_detail_df %>%
    dplyr::mutate(
      veg_type = factor(veg_type, levels = c("Floating", "Submerged")),
      tooltip  = sprintf("<b>%d</b><br>%s vegetation: <b>%.1f%%</b> of wetted area", year, veg_type, value)
    )

  lt_mean <- if (!is.null(summary_row) && nrow(summary_row) > 0L) summary_row$lt_mean[1] else NA_real_

  p <- ggplot2::ggplot(df, ggplot2::aes(x = year, y = value, fill = veg_type))
  if (requireNamespace("ggiraph", quietly = TRUE)) {
    p <- p + ggiraph::geom_col_interactive(ggplot2::aes(tooltip = tooltip, data_id = paste(year, veg_type)), width = 0.75)
  } else {
    p <- p + ggplot2::geom_col(width = 0.75)
  }

  if (!is.na(lt_mean)) {
    p <- p + ggplot2::geom_hline(yintercept = lt_mean, linetype = "dashed", color = "#c0392b", linewidth = 0.7)
  }

  p <- p +
    ggplot2::scale_fill_manual(values = c("Floating" = "#88ba33", "Submerged" = "#2e6b3e"), name = "Vegetation Type") +
    ggplot2::scale_x_continuous(limits = c(2003.5, report_year + 0.5), breaks = scales::pretty_breaks(n = 8)) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(x, "%")) +
    ggplot2::labs(x = "Year", y = "Wetted Area Occupied (%)",
                  subtitle = "North & Central Delta common footprint (dashed red line = long-term total mean; no flights 2009–2013)") +
    theme_iep_report(base_size = 10)

  render_interactive(p, width_svg = 7.5, height_svg = 3.8)
}

#' Interactive Leaflet Bay-Delta Monitoring Regions & Stations Map (with ggplot2 Fallback)
plot_estuary_map <- function(stations_csv = "data/lookup/stations_regions.csv") {
  stns <- readr::read_csv(stations_csv, show_col_types = FALSE) %>%
    dplyr::filter(!is.na(latitude), !is.na(longitude),
                  latitude > 37.4, latitude < 38.7,
                  longitude > -122.6, longitude < -121.1) %>%
    dplyr::distinct(source, station, .keep_all = TRUE)

  if (requireNamespace("leaflet", quietly = TRUE)) {
    pal <- leaflet::colorFactor(
      palette = c("San Pablo Bay" = "#1f78b4", "Suisun" = "#00897b", "Delta" = "#d95f02"),
      domain  = c("San Pablo Bay", "Suisun", "Delta")
    )

    m <- leaflet::leaflet(stns, width = "100%", height = 420) %>%
      # Zero-API-key public basemaps
      leaflet::addProviderTiles(leaflet::providers$Esri.WorldGrayCanvas, group = "Light Gray (Esri)") %>%
      leaflet::addTiles(group = "OpenStreetMap") %>%
      leaflet::addProviderTiles(leaflet::providers$Esri.WorldImagery, group = "Satellite (Esri)") %>%
      leaflet::setView(lng = -121.85, lat = 38.08, zoom = 9) %>%
      # Longitudinal region boundary lines
      leaflet::addPolylines(lng = c(-122.216, -122.216), lat = c(37.95, 38.22),
                            color = "#34495e", weight = 2, dashArray = "5,5",
                            label = "Carquinez Strait Boundary (-122.216)") %>%
      leaflet::addPolylines(lng = c(-121.829, -121.829), lat = c(37.95, 38.22),
                            color = "#34495e", weight = 2, dashArray = "5,5",
                            label = "Collinsville Boundary (-121.829)") %>%
      leaflet::addCircleMarkers(
        lng = ~longitude, lat = ~latitude,
        radius = 4.5, stroke = TRUE, weight = 1, color = "#ffffff",
        fillColor = ~pal(region), fillOpacity = 0.85,
        popup = ~sprintf("<b>Station %s</b><br>Program: %s<br>Region: %s<br>(%.4f, %.4f)",
                         station, source, region, latitude, longitude),
        group = ~source
      ) %>%
      leaflet::addLegend("bottomright", pal = pal, values = ~region, title = "Synthesis Region", opacity = 0.9) %>%
      leaflet::addLayersControl(
        baseGroups    = c("Light Gray (Esri)", "OpenStreetMap", "Satellite (Esri)"),
        overlayGroups = unique(stns$source),
        options = leaflet::layersControlOptions(collapsed = TRUE)
      )
    return(m)
  }

  # Clean static fallback
  ggplot2::ggplot(stns, ggplot2::aes(x = longitude, y = latitude, color = region)) +
    ggplot2::geom_vline(xintercept = c(-122.216, -121.829), linetype = "dashed", color = "#7f8c8d") +
    ggplot2::geom_point(alpha = 0.75, size = 2) +
    ggplot2::scale_color_manual(values = c("San Pablo Bay" = "#1f78b4", "Suisun" = "#00897b", "Delta" = "#d95f02"),
                                name = "Synthesis Region") +
    ggplot2::coord_fixed(ratio = 1.25) +
    ggplot2::labs(x = "Longitude", y = "Latitude", title = "IEP Long-Term Monitoring Stations by Synthesis Region") +
    theme_iep_report()
}

#' Cross-Seasonal Flow–Biology Ecological Relationship Plot (for synthesis.qmd)
plot_flow_biology <- function(indicators_df, flow_season = "Spring",
                              bio_id = "ybfmp_splittail", bio_season = "Spring",
                              bio_label = "Yolo Splittail CPUE (fish / 1,000 hrs)") {
  fl <- indicators_df %>%
    dplyr::filter(indicator_id == "outflow", season == flow_season) %>%
    dplyr::select(year, outflow = value, wy_type)

  bio <- indicators_df %>%
    dplyr::filter(indicator_id == bio_id, season == bio_season) %>%
    dplyr::select(year, bio_val = value)

  df <- dplyr::inner_join(fl, bio, by = "year") %>%
    dplyr::filter(!is.na(outflow), !is.na(bio_val)) %>%
    dplyr::mutate(
      wy_type = factor(as.character(wy_type), levels = names(WY_COLORS)),
      tooltip = sprintf("<b>%d</b> (%s WY)<br>%s Outflow: %s k cfs<br>%s: %s",
                        year, wy_type, flow_season, fmt_val(outflow), bio_label, fmt_val(bio_val))
    )

  p <- ggplot2::ggplot(df, ggplot2::aes(x = outflow, y = bio_val + 0.1, color = wy_type)) +
    ggplot2::geom_smooth(method = "lm", se = TRUE, color = "#34495e", fill = "#bdc3c7", alpha = 0.25, inherit.aes = FALSE,
                         mapping = ggplot2::aes(x = outflow, y = bio_val + 0.1))

  if (requireNamespace("ggiraph", quietly = TRUE)) {
    p <- p + ggiraph::geom_point_interactive(ggplot2::aes(tooltip = tooltip, data_id = year), size = 2.6, alpha = 0.9)
  } else {
    p <- p + ggplot2::geom_point(size = 2.5, alpha = 0.9)
  }

  p <- p +
    ggplot2::scale_x_log10(labels = scales::label_comma()) +
    ggplot2::scale_y_log10(labels = scales::label_comma()) +
    ggplot2::scale_color_manual(values = WY_COLORS, name = "Water Year", drop = FALSE) +
    ggplot2::labs(
      x = paste(flow_season, "Net Delta Outflow (1,000 cfs, log scale)"),
      y = paste(bio_label, "(log scale)")
    ) +
    theme_iep_report(base_size = 10)

  render_interactive(p, width_svg = 6.2, height_svg = 3.8)
}
