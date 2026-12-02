make_saturation_result <- function() {
  d <- expand.grid(sample_size = c(5, 10, 20),
                   metric_type = c("total_variance", "pc1_variance"),
                   stringsAsFactors = FALSE)
  d$sample_proportion <- d$sample_size / 20
  d$mean <- ifelse(d$metric_type == "total_variance", d$sample_size * 4, d$sample_size * 2)
  d$median <- d$mean
  d$sd <- 1
  d$q025 <- d$mean - 1
  d$q975 <- d$mean + 1
  list(saturation_data = d, parameters = list(n_specimens = 20))
}

test_that("plot_pca_saturation rescales each metric to percent of its maximum", {
  res <- make_saturation_result()
  p <- plot_pca_saturation(res)
  total <- p$data[p$data$metric_type == "total_variance", ]
  expect_equal(total$mean, c(25, 50, 100))
  expect_equal(max(p$data$mean[p$data$metric_type == "pc1_variance"]), 100)
})

test_that("plot_pca_saturation keeps raw values when normalize_metrics is FALSE", {
  res <- make_saturation_result()
  p <- plot_pca_saturation(res, normalize_metrics = FALSE)
  expect_equal(p$data$mean, res$saturation_data$mean)
})

test_that("plot_pca_saturation uses sample proportion on the x-axis when requested", {
  res <- make_saturation_result()
  p <- plot_pca_saturation(res, x_axis = "proportion", show_ci = FALSE, show_points = FALSE)
  built <- ggplot2::ggplot_build(p)
  expect_equal(sort(unique(built$data[[1]]$x)), c(0.25, 0.5, 1))
})

test_that("plot_pca_saturation rejects an unknown x_axis", {
  expect_error(plot_pca_saturation(make_saturation_result(), x_axis = "bogus"))
})
