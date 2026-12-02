#' Shared layout and plot helpers for the explorer modules
#'
#' Internal helpers used by the data explorer (Statistics) and the
#' distribution plot (Visualization) modules.
#'
#' @noRd
.explorer_panel <- function(controls, output_widget) {
  fluidRow(
    column(width = 4, controls),
    column(width = 8, output_widget)
  )
}

# Returns a tagList of inputs; prefix ensures unique input ids per panel
.appearance_controls <- function(ns, prefix) {
  tagList(
    tags$details(
      tags$summary(tags$strong("Appearance"), style = "cursor:pointer; margin-bottom:4px;"),
      numericInput(ns(paste0(prefix, "_pt_size")), "Point size",  value = 2,   min = 0.2, step = 0.2),
      helpText("Diameter of individual data points when jitter or scatter is shown."),
      numericInput(ns(paste0(prefix, "_alpha")),   "Transparency",value = 0.6, min = 0, max = 1, step = 0.05),
      helpText("0 = fully transparent, 1 = fully opaque. Lower values help reveal\noverlapping points."),
      selectInput(ns(paste0(prefix, "_palette")), "Color palette",
        choices = c("Default" = "default", "Viridis" = "viridis",
                    "Set1" = "Set1", "Dark2" = "Dark2"),
        selected = "default"),
      helpText("Default: ggplot2 hues (evenly spaced on colour wheel).\nViridis: perceptually uniform, colour-blind safe, prints well in greyscale.\nSet1 / Dark2: RColorBrewer palettes designed for categorical data."),
      textInput(ns(paste0(prefix, "_title")), "Plot title", value = ""),
      helpText("Optional title displayed above the plot."),
      selectInput(ns(paste0(prefix, "_theme")), "Theme",
        choices = c("Minimal" = "minimal", "Classic" = "classic",
                    "BW" = "bw", "Light" = "light"),
        selected = "minimal"),
      helpText("Controls the background and grid lines.\nMinimal / Light: subtle grids, clean look for screen viewing.\nClassic: white background with axis lines only, publication-ready.\nBW: black-and-white friendly."),
      downloadButton(ns(paste0(prefix, "_dl_png")), "PNG",
                     class = "btn-default btn-xs"),
      downloadButton(ns(paste0(prefix, "_dl_pdf")), "PDF",
                     class = "btn-default btn-xs"),
      downloadButton(ns(paste0(prefix, "_dl_rds")), "RDS",
                     class = "btn-default btn-xs"),
      helpText("PNG/PDF: raster/vector image files for direct use in reports.\nRDS: saves the ggplot object so you can reload and customise it\nlater in R with readRDS() and ggsave().")
    ),
    br()
  )
}

# Colour vector for n groups, chosen by the panel's palette input
.explorer_palette <- function(input, prefix, n) {
  pal <- input[[paste0(prefix, "_palette")]]
  switch(pal %||% "default",
    viridis = viridisLite::viridis(n),
    Set1    = RColorBrewer::brewer.pal(min(n, 9), "Set1"),
    Dark2   = RColorBrewer::brewer.pal(min(n, 8), "Dark2"),
    scales::hue_pal()(n)
  )
}

.explorer_apply_theme <- function(input, p, prefix) {
  th <- input[[paste0(prefix, "_theme")]] %||% "minimal"
  theme_fn <- switch(th,
    classic = ggplot2::theme_classic,
    bw      = ggplot2::theme_bw,
    light   = ggplot2::theme_light,
    ggplot2::theme_minimal
  )
  title_str <- input[[paste0(prefix, "_title")]]
  p + theme_fn() +
    ggplot2::labs(title = if (nzchar(title_str %||% "")) title_str else NULL)
}

# Filter data to a given group column + group value subset
.explorer_subset_df <- function(df, gcol, gvals) {
  if (!is.null(gcol) && nzchar(gcol) && gcol %in% names(df)) {
    if (!is.null(gvals) && length(gvals) > 0)
      df <- df[as.character(df[[gcol]]) %in% as.character(gvals), , drop = FALSE]
    df[[gcol]] <- factor(df[[gcol]])
  }
  df
}

# Download handler that saves the plot held in plot_rv
.explorer_plot_dl <- function(input, plot_rv, prefix, ext) {
  downloadHandler(
    filename = function() paste0("data_explorer_", prefix, "_", Sys.Date(), ".", ext),
    content  = function(file) {
      p <- plot_rv()
      if (is.null(p)) { writeLines("No plot generated yet.", file); return() }
      if (ext == "rds") {
        saveRDS(p, file)
      } else {
        w_raw <- input[[paste0(prefix, "_export_w")]]
        h_raw <- input[[paste0(prefix, "_export_h")]]
        w <- if (length(w_raw) == 0L || is.na(w_raw[1])) 8 else as.numeric(w_raw[1])
        h <- if (length(h_raw) == 0L || is.na(h_raw[1])) 6 else as.numeric(h_raw[1])
        ggplot2::ggsave(file, plot = p, device = ext, width = w, height = h)
      }
    }
  )
}
