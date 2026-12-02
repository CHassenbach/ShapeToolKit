# Direct plotly builder for 2D interactive shape plots ----
# Builds the interactive figure with plotly::plot_ly instead of converting a ggplot
# with ggplotly(). Geometry mirrors the ggplot helpers in shape_plot.R. Every trace
# uses explicit hover text or is hover-free, so raw coordinates never leak into tooltips.

#' Build the 2D interactive plotly figure
#' @noRd
.build_2d_plotly <- function(data, x_col, y_col, group_col, params, gradient = NULL,
                             fixed_ratio = NULL, pca_model = NULL, verbose = TRUE) {
  x_is_categorical <- is.character(data[[x_col]]) || is.factor(data[[x_col]])

  fig <- plotly::plot_ly(source = "morphospace")

  # Invisible grid and selection highlight: used for click reconstruction (traces 0 and 1)
  if (!is.null(pca_model)) {
    fig <- .add_2d_background_grid(fig, data, x_col, y_col)
  }

  if (!x_is_categorical) {
    if (isTRUE(params$features$hulls$show)) {
      fig <- .add_2d_hull_traces(fig, data, x_col, y_col, group_col, params, verbose)
    }
    if (isTRUE(params$features$contours$show)) {
      fig <- .add_2d_contour_traces(fig, data, x_col, y_col, group_col, params, verbose)
    }
  }

  if (isTRUE(params$features$centroids$show) || isTRUE(params$features$ellipses$show)) {
    fig <- .add_2d_group_summaries(fig, data, x_col, y_col, group_col, params)
  }

  if (isTRUE(params$features$shapes$show)) {
    fig <- .add_2d_shape_traces(fig, data, x_col, y_col, group_col, params, verbose)
  }

  # Points are added last so they sit on top of all other layers
  fig <- .add_2d_point_traces(fig, data, x_col, y_col, group_col, params, gradient)

  axis <- list(
    title = "",
    showgrid = FALSE,
    zeroline = TRUE,
    zerolinecolor = "rgba(0,0,0,0.5)",
    showline = FALSE,
    mirror = FALSE,
    ticks = "",
    showticklabels = FALSE
  )
  y_axis <- axis
  if (!is.null(fixed_ratio)) {
    y_axis$scaleanchor <- "x"
    y_axis$scaleratio <- fixed_ratio
  }

  plotly::plotly_build(plotly::layout(
    fig,
    hovermode = "closest",
    clickmode = "event",
    dragmode = "pan",
    xaxis = axis,
    yaxis = y_axis,
    legend = list(title = list(text = if (is.null(group_col)) "" else group_col)),
    plot_bgcolor = "white",
    paper_bgcolor = "white"
  ))
}

#' Add the invisible background grid and the selection highlight
#' @noRd
.add_2d_background_grid <- function(fig, data, x_col, y_col) {
  pad_range <- function(v) {
    r <- range(v, na.rm = TRUE)
    r + c(-1, 1) * diff(r) * 0.1
  }
  grid <- expand.grid(
    x = seq(pad_range(data[[x_col]])[1], pad_range(data[[x_col]])[2], length.out = 50),
    y = seq(pad_range(data[[y_col]])[1], pad_range(data[[y_col]])[2], length.out = 50)
  )

  fig <- plotly::add_trace(
    fig,
    x = grid$x,
    y = grid$y,
    type = "scatter",
    mode = "markers",
    marker = list(size = 8, opacity = 0, color = "rgba(0,0,0,0)"),
    hoverinfo = "x+y",
    hovertemplate = paste0(x_col, ": %{x:.3f}<br>", y_col, ": %{y:.3f}<extra></extra>"),
    showlegend = FALSE,
    name = "morphospace"
  )

  plotly::add_trace(
    fig,
    x = list(NA_real_),
    y = list(NA_real_),
    type = "scatter",
    mode = "markers",
    marker = list(
      size = 16, symbol = "circle-open", color = "#e63946",
      line = list(width = 3, color = "#e63946")
    ),
    hoverinfo = "skip",
    showlegend = FALSE,
    name = "selection"
  )
}

#' Add convex hulls (one overall or one per group)
#' @noRd
.add_2d_hull_traces <- function(fig, data, x_col, y_col, group_col, params, verbose) {
  hulls <- params$features$hulls

  if (is.null(group_col)) {
    if (nrow(data) < 3) {
      if (verbose) warning("Insufficient points for hull calculation (need >= 3)")
      return(fig)
    }
    idx <- grDevices::chull(data[[x_col]], data[[y_col]])
    return(.add_plotly_polygon(
      fig, data[[x_col]][idx], data[[y_col]][idx],
      fill = hulls$fill[1], color = hulls$color[1], alpha = hulls$alpha[1],
      linetype = hulls$linetype[1], linewidth = hulls$linewidth[1]
    ))
  }

  hull_groups <- hulls$groups
  if (is.null(hull_groups)) hull_groups <- params$group_vals
  fills <- .resolve_group_vector(hulls$fill, hull_groups, .default_group_palette)
  colors <- .resolve_group_vector(hulls$color, hull_groups, function(n) rep("black", n))
  alphas <- .resolve_group_vector(hulls$alpha, hull_groups, function(n) rep(0.1, n))
  linetypes <- .resolve_group_vector(hulls$linetype, hull_groups, function(n) rep("solid", n))
  linewidths <- .resolve_group_vector(hulls$linewidth, hull_groups, function(n) rep(0.5, n))

  for (i in seq_along(hull_groups)) {
    group_data <- data[as.character(data[[group_col]]) == as.character(hull_groups[i]), , drop = FALSE]
    if (nrow(group_data) < 3) {
      if (verbose) warning("Group ", hull_groups[i], " has < 3 points, skipping hull")
      next
    }
    idx <- tryCatch(grDevices::chull(group_data[[x_col]], group_data[[y_col]]),
                    error = function(e) integer())
    if (length(idx) == 0) next
    fig <- .add_plotly_polygon(
      fig, group_data[[x_col]][idx], group_data[[y_col]][idx],
      fill = fills[i], color = colors[i], alpha = alphas[i],
      linetype = linetypes[i], linewidth = linewidths[i]
    )
  }
  fig
}

#' Add KDE density contours (one overall or one per group)
#' @noRd
.add_2d_contour_traces <- function(fig, data, x_col, y_col, group_col, params, verbose) {
  contours <- params$features$contours
  if (!requireNamespace("MASS", quietly = TRUE)) {
    if (verbose) warning("Package 'MASS' required for contours but not available")
    return(fig)
  }

  if (is.null(group_col) || is.null(contours$groups)) {
    return(.add_kde_contour(fig, data, x_col, y_col, contours$colors[1], contours$linewidth, verbose))
  }

  groups <- contours$groups
  colors <- .resolve_group_vector(contours$colors, groups, function(n) rep("black", n))
  for (i in seq_along(groups)) {
    group_data <- data[as.character(data[[group_col]]) == as.character(groups[i]), , drop = FALSE]
    if (nrow(group_data) < 10) {
      if (verbose) warning("Group ", groups[i], " has insufficient points for contours (need >= 10)")
      next
    }
    fig <- .add_kde_contour(fig, group_data, x_col, y_col, colors[i], contours$linewidth, verbose)
  }
  fig
}

#' @noRd
.add_kde_contour <- function(fig, data, x_col, y_col, color, linewidth, verbose) {
  kde <- tryCatch(
    MASS::kde2d(data[[x_col]], data[[y_col]], n = 50),
    error = function(e) {
      if (verbose) warning("Failed to create contours: ", e$message)
      NULL
    }
  )
  if (is.null(kde)) return(fig)

  # plotly expects z with rows along y and columns along x, hence the transpose
  plotly::add_trace(
    fig,
    x = kde$x,
    y = kde$y,
    z = t(kde$z),
    type = "contour",
    colorscale = list(list(0, .plotly_rgba(color)), list(1, .plotly_rgba(color))),
    showscale = FALSE,
    contours = list(coloring = "lines", showlabels = FALSE),
    line = list(width = linewidth * 2),
    hoverinfo = "skip",
    showlegend = FALSE
  )
}

#' Add group centroids and data ellipses
#' @noRd
.add_2d_group_summaries <- function(fig, data, x_col, y_col, group_col, params) {
  if (!is.numeric(data[[x_col]]) || !is.numeric(data[[y_col]])) {
    warning("Centroids and data ellipses require two numeric axes.", call. = FALSE)
    return(fig)
  }

  centroid <- params$features$centroids
  ellipse <- params$features$ellipses
  if (isTRUE(ellipse$show)) .validate_ellipse_params(ellipse)

  groups <- if (is.null(group_col)) "All data" else as.character(params$group_vals)
  groups <- groups[!is.na(groups)]
  base_colors <- .resolve_group_vector(params$styling$point$color, groups, .default_group_palette)
  names(base_colors) <- groups
  resolve_colors <- function(colors) {
    if (is.null(colors) || length(colors) == 0L) return(unname(base_colors))
    if (!is.null(names(colors)) && any(nzchar(names(colors)))) {
      resolved <- base_colors
      matched <- intersect(groups, names(colors))
      resolved[matched] <- colors[matched]
      return(unname(resolved))
    }
    .resolve_group_vector(colors, groups)
  }
  centroid_colors <- resolve_colors(centroid$colors)
  ellipse_colors <- resolve_colors(ellipse$colors)
  centroid_groups <- if (is.null(group_col) || is.null(centroid$groups)) groups else as.character(centroid$groups)
  ellipse_groups <- if (is.null(group_col) || is.null(ellipse$groups)) groups else as.character(ellipse$groups)

  for (group_index in seq_along(groups)) {
    group_name <- groups[group_index]
    rows <- is.finite(data[[x_col]]) & is.finite(data[[y_col]])
    if (!is.null(group_col)) {
      rows <- rows & !is.na(data[[group_col]]) & as.character(data[[group_col]]) == group_name
    }
    xy <- cbind(data[[x_col]][rows], data[[y_col]][rows])
    if (nrow(xy) == 0L) next

    if (isTRUE(centroid$show) && group_name %in% centroid_groups) {
      fig <- plotly::add_trace(
        fig,
        x = mean(xy[, 1]),
        y = mean(xy[, 2]),
        type = "scatter",
        mode = "markers",
        marker = list(
          color = centroid_colors[group_index],
          symbol = .plotly_symbol(centroid$shape),
          size = centroid$size * 2.5,
          line = list(color = centroid_colors[group_index], width = 1)
        ),
        hoverinfo = "skip",
        showlegend = FALSE
      )
    }

    if (isTRUE(ellipse$show) && group_name %in% ellipse_groups) {
      if (nrow(xy) < 4L || qr(stats::cov(xy))$rank < 2L) {
        warning("Group '", group_name,
                "' needs at least four non-collinear points; skipping ellipse.", call. = FALSE)
        next
      }
      outline <- .ellipse_outline(xy, ellipse$level, ellipse$type, ellipse$segments)
      filled <- isTRUE(ellipse$fill)
      fig <- plotly::add_trace(
        fig,
        x = outline[, 1],
        y = outline[, 2],
        type = "scatter",
        mode = "lines",
        fill = if (filled) "toself" else "none",
        fillcolor = .plotly_rgba(ellipse_colors[group_index], if (filled) ellipse$alpha else 0),
        line = list(
          color = .plotly_rgba(ellipse_colors[group_index]),
          width = ellipse$linewidth * 2,
          dash = .plotly_dash(ellipse$linetype)
        ),
        hoverinfo = "skip",
        showlegend = FALSE
      )
    }
  }
  fig
}

#' Outline of a level-contour ellipse, matching ggplot2::stat_ellipse
#' @noRd
.ellipse_outline <- function(xy, level, type, segments) {
  n <- nrow(xy)
  estimate <- if (identical(type, "t")) MASS::cov.trob(xy) else stats::cov.wt(xy)
  radius <- sqrt(2 * stats::qf(level, 2, n - 1))
  angles <- (0:segments) * 2 * pi / segments
  circle <- cbind(cos(angles), sin(angles))
  t(estimate$center + radius * t(circle %*% chol(estimate$cov)))
}

#' Add shape outlines; NA rows separate shapes so each one fills on its own
#' @noRd
.add_2d_shape_traces <- function(fig, data, x_col, y_col, group_col, params, verbose) {
  polygons <- .compute_shape_polygons(data, x_col, y_col, group_col, params, verbose)
  if (is.null(polygons)) return(fig)

  split_x <- split(polygons$sx, polygons$.shape_id)
  split_y <- split(polygons$sy, polygons$.shape_id)
  plotly::add_trace(
    fig,
    x = unlist(lapply(split_x, function(v) c(v, NA_real_)), use.names = FALSE),
    y = unlist(lapply(split_y, function(v) c(v, NA_real_)), use.names = FALSE),
    type = "scatter",
    mode = "lines",
    fill = "toself",
    fillcolor = "rgba(0,0,0,1)",
    line = list(color = "black", width = 0.6),
    hoverinfo = "skip",
    showlegend = FALSE
  )
}

#' Add the data points, coloured by gradient, group or a single style
#' @noRd
.add_2d_point_traces <- function(fig, data, x_col, y_col, group_col, params, gradient = NULL) {
  hover <- .point_hover_text(data, x_col, y_col)
  point_size <- params$styling$point$size[1] * 2.5

  if (!is.null(gradient) && !is.null(gradient$col) && gradient$col %in% names(data)) {
    values <- data[[gradient$col]]
    lo <- min(values, na.rm = TRUE)
    hi <- max(values, na.rm = TRUE)
    stops <- list(list(0, gradient$low), list(1, gradient$high))
    if (!is.null(gradient$mid)) {
      mid_pos <- if (hi > lo) (stats::median(values, na.rm = TRUE) - lo) / (hi - lo) else 0.5
      stops <- list(list(0, gradient$low), list(mid_pos, gradient$mid), list(1, gradient$high))
    }
    legend_title <- gradient$legend_title
    if (is.null(legend_title)) legend_title <- gradient$col
    return(plotly::add_trace(
      fig,
      x = data[[x_col]],
      y = data[[y_col]],
      type = "scatter",
      mode = "markers",
      marker = list(
        color = values,
        colorscale = stops,
        cmin = lo,
        cmax = hi,
        showscale = TRUE,
        colorbar = list(title = legend_title),
        size = point_size,
        symbol = .plotly_symbol(params$styling$point$shape[1])
      ),
      text = hover,
      hoverinfo = "text",
      showlegend = FALSE
    ))
  }

  if (!is.null(group_col) && !is.null(params$group_vals)) {
    group_vals <- params$group_vals
    fills <- .resolve_group_vector(params$styling$point$fill, group_vals, .default_group_palette)
    colors <- .resolve_group_vector(params$styling$point$color, group_vals, .default_group_palette)
    shapes <- .resolve_group_vector(params$styling$point$shape, group_vals, function(n) rep(21, n))
    sizes <- rep_len(params$styling$point$size, length(group_vals)) * 2.5
    for (i in seq_along(group_vals)) {
      in_group <- as.character(data[[group_col]]) == as.character(group_vals[i])
      in_group[is.na(in_group)] <- FALSE
      if (!any(in_group)) next
      fig <- plotly::add_trace(
        fig,
        x = data[[x_col]][in_group],
        y = data[[y_col]][in_group],
        type = "scatter",
        mode = "markers",
        marker = list(
          color = fills[i],
          symbol = .plotly_symbol(shapes[i]),
          size = sizes[i],
          line = list(color = colors[i], width = 1)
        ),
        text = hover[in_group],
        hoverinfo = "text",
        name = as.character(group_vals[i]),
        showlegend = TRUE
      )
    }
    return(fig)
  }

  plotly::add_trace(
    fig,
    x = data[[x_col]],
    y = data[[y_col]],
    type = "scatter",
    mode = "markers",
    marker = list(
      color = params$styling$point$fill[1],
      symbol = .plotly_symbol(params$styling$point$shape[1]),
      size = point_size,
      line = list(color = params$styling$point$color[1], width = 1)
    ),
    text = hover,
    hoverinfo = "text",
    showlegend = FALSE
  )
}

#' Hover text: ID (when present) and coordinates rounded to 3 decimals
#' @noRd
.point_hover_text <- function(data, x_col, y_col) {
  format_value <- function(v) if (is.numeric(v)) sprintf("%.3f", v) else as.character(v)
  coords <- paste0(x_col, ": ", format_value(data[[x_col]]), "<br>",
                   y_col, ": ", format_value(data[[y_col]]))
  if ("ID" %in% names(data)) paste0("ID: ", data[["ID"]], "<br>", coords) else coords
}

#' Add a filled or unfilled polygon outline without hover
#' @noRd
.add_plotly_polygon <- function(fig, x, y, fill, color, alpha = 1, linetype = "solid", linewidth = 0.5) {
  plotly::add_trace(
    fig,
    x = c(x, x[1]),
    y = c(y, y[1]),
    type = "scatter",
    mode = "lines",
    fill = "toself",
    fillcolor = .plotly_rgba(fill, alpha),
    line = list(color = .plotly_rgba(color), width = linewidth * 2, dash = .plotly_dash(linetype)),
    hoverinfo = "skip",
    showlegend = FALSE
  )
}

#' Convert a colour and alpha to a plotly rgba string; NA becomes transparent
#' @noRd
.plotly_rgba <- function(col, alpha = 1) {
  if (is.null(col) || length(col) == 0L || is.na(col[1])) return("rgba(0,0,0,0)")
  rgb <- grDevices::col2rgb(col[1])[, 1]
  sprintf("rgba(%d,%d,%d,%.3f)", rgb[1], rgb[2], rgb[3], as.numeric(alpha))
}

#' Map a ggplot linetype name to a plotly dash style
#' @noRd
.plotly_dash <- function(linetype) {
  map <- c(solid = "solid", dashed = "dash", dotted = "dot",
           dotdash = "dashdot", longdash = "longdash", twodash = "dashdot")
  if (!is.character(linetype) || length(linetype) != 1L || !linetype %in% names(map)) {
    return("solid")
  }
  unname(map[[linetype]])
}

#' Map a ggplot point shape to a plotly marker symbol
#' @noRd
.plotly_symbol <- function(shape) {
  if (is.character(shape) && length(shape) == 1L && nzchar(shape)) return(shape)
  map <- c(`15` = "square", `16` = "circle", `17` = "triangle-up", `18` = "diamond",
           `19` = "circle", `20` = "circle", `21` = "circle", `22` = "square",
           `23` = "diamond", `24` = "triangle-up", `25` = "triangle-down")
  key <- as.character(as.integer(shape[1]))
  if (!is.na(key) && key %in% names(map)) unname(map[[key]]) else "circle"
}

#' @noRd
.default_group_palette <- function(n) {
  if (requireNamespace("scales", quietly = TRUE)) scales::hue_pal()(n) else rep("#1f77b4", n)
}
