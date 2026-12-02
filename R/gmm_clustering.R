# Gaussian mixture model (GMM) clustering with BIC model selection.
# Used by the clustering module; not exported.

#' Fit a Gaussian mixture model over several variables
#'
#' @param data Data frame with complete rows for `vars`.
#' @param vars Character vector of at least two numeric column names.
#' @param max_g Largest number of mixture components to test (1 to `max_g`).
#' @param scale Standardise the variables before fitting.
#'
#' @return A list with the fitted `Mclust` model, the analysed data, cluster
#'   labels, posterior certainty and uncertainty, a model summary, and
#'   per-cluster means.
#' @noRd
gmm_analysis <- function(data, vars, max_g = 30, scale = TRUE) {
  if (length(vars) < 2L || anyDuplicated(vars)) {
    stop("Select at least two distinct variables for GMM.", call. = FALSE)
  }
  if (!all(vars %in% names(data))) {
    stop("Missing GMM variables: ", paste(setdiff(vars, names(data)), collapse = ", "), call. = FALSE)
  }
  raw <- as.data.frame(data[vars])
  if (!all(vapply(raw, is.numeric, logical(1)))) {
    stop("GMM variables must be numeric.", call. = FALSE)
  }
  mat <- as.matrix(raw)
  if (any(!is.finite(mat))) {
    stop("GMM variables must not contain missing or non-finite values.", call. = FALSE)
  }
  if (nrow(mat) < 2L) stop("At least two complete specimens are required.", call. = FALSE)
  if (any(apply(mat, 2, function(v) length(unique(v)) < 2L))) {
    stop("Each GMM variable must vary across the analysed specimens.", call. = FALSE)
  }
  if (!is.numeric(max_g) || length(max_g) != 1L || !is.finite(max_g) ||
      max_g < 1 || max_g != floor(max_g)) {
    stop("Maximum number of components must be a positive integer.", call. = FALSE)
  }
  if (max_g >= nrow(mat) || max_g > nrow(unique(mat))) {
    stop("Reduce the maximum number of components: it must be below the specimen count ",
         "and cannot exceed the number of distinct rows.", call. = FALSE)
  }

  fit_input <- if (isTRUE(scale)) scale(mat) else mat
  # Mclust looks up its helpers in the calling frame, so evaluate it in the
  # mclust namespace (the package is not attached here).
  fit <- do.call(
    mclust::Mclust,
    list(fit_input, G = seq_len(max_g), verbose = FALSE),
    envir = asNamespace("mclust")
  )
  if (is.null(fit) || !is.finite(fit$bic)) {
    stop("GMM fitting failed. Check the selected variables.", call. = FALSE)
  }

  clusters <- fit$classification
  certainty <- apply(matrix(fit$z, nrow = nrow(mat)), 1, max)
  uncertainty <- 1 - certainty

  summary <- data.frame(
    n_specimens = nrow(mat),
    components = fit$G,
    model = fit$modelName,
    BIC = fit$bic,
    log_likelihood = fit$loglik
  )
  cluster_summary <- stats::aggregate(raw, list(gmm_cluster = clusters), mean)
  cluster_summary$n_specimens <- as.integer(table(factor(
    clusters, levels = cluster_summary$gmm_cluster
  )))
  cluster_summary$mean_uncertainty <- vapply(
    cluster_summary$gmm_cluster,
    function(k) mean(uncertainty[clusters == k]), numeric(1)
  )

  list(
    fit = fit,
    data = as.data.frame(data),
    vars = vars,
    clusters = clusters,
    certainty = certainty,
    uncertainty = uncertainty,
    summary = summary,
    cluster_summary = cluster_summary
  )
}

#' Scatter plot of GMM clusters on two chosen variables
#' @noRd
gmm_cluster_plot <- function(analysis, x_col, y_col) {
  plot_data <- data.frame(
    x = analysis$data[[x_col]],
    y = analysis$data[[y_col]],
    cluster = factor(analysis$clusters)
  )
  ggplot2::ggplot(plot_data, ggplot2::aes(x = .data$x, y = .data$y, colour = .data$cluster)) +
    ggplot2::geom_point(alpha = 0.7, size = 2) +
    ggplot2::labs(
      x = x_col, y = y_col, colour = "GMM cluster",
      title = paste0("GMM clusters (", analysis$summary$components, " components)")
    ) +
    ggplot2::theme_minimal()
}

#' Write GMM diagnostics (cluster projections, uncertainty, sizes, BIC) to a PDF
#' @noRd
gmm_write_pdf <- function(analysis, file) {
  grDevices::pdf(file, width = 14, height = 10)
  on.exit(grDevices::dev.off(), add = TRUE)

  vars <- analysis$vars
  g <- analysis$fit$G
  clusters <- analysis$clusters
  cluster_colors <- grDevices::hcl.colors(g, palette = "Dynamic")
  pairs <- utils::combn(seq_len(min(3L, length(vars))), 2L)

  graphics::par(mfrow = c(2, 2))
  for (j in seq_len(ncol(pairs))) {
    p <- pairs[, j]
    xv <- analysis$data[[vars[p[1]]]]
    yv <- analysis$data[[vars[p[2]]]]
    graphics::plot(
      xv, yv, col = grDevices::adjustcolor(cluster_colors[clusters], alpha.f = 0.6),
      pch = 19, cex = 0.6, xlab = vars[p[1]], ylab = vars[p[2]],
      main = paste("GMM clusters:", vars[p[1]], "vs", vars[p[2]])
    )
    graphics::legend("topright", legend = paste("C", seq_len(g)),
                     col = cluster_colors, pch = 19, cex = 0.6,
                     ncol = ceiling(g / 10), bty = "n")
  }
  graphics::plot(
    analysis$data[[vars[1]]], analysis$data[[vars[2]]],
    col = grDevices::gray(analysis$uncertainty), pch = 19, cex = 0.6,
    xlab = vars[1], ylab = vars[2],
    main = "GMM uncertainty (lighter = more uncertain)"
  )
  graphics::par(mfrow = c(1, 1))
  graphics::barplot(
    table(factor(clusters, levels = seq_len(g))),
    col = cluster_colors, xlab = "GMM cluster", ylab = "Specimens",
    main = "GMM cluster sizes"
  )
  graphics::plot(analysis$fit$BIC, main = "GMM model selection (higher BIC is better)")
  graphics::abline(v = g, col = "red", lty = 2)
  invisible(file)
}
