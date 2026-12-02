make_stability_result <- function() {
  d <- expand.grid(fraction = c(0.25, 0.5, 1),
                   metric_type = c("subspace_similarity", "occupancy_similarity"),
                   stringsAsFactors = FALSE)
  d$realized_n <- as.integer(d$fraction * 20)
  d$mean <- 0.5 + d$fraction / 2
  d$q025 <- d$mean - 0.05
  d$q975 <- d$mean + 0.05
  list(summary_table = d)
}

test_that("plot_morphospace_stability plots the requested metrics only", {
  p <- plot_morphospace_stability(make_stability_result(),
                                  metrics = "subspace_similarity",
                                  show_ci = FALSE, show_points = FALSE)
  expect_equal(unique(p$data$metric_type), "subspace_similarity")
})

test_that("plot_morphospace_stability uses realized sample size on the x-axis for count", {
  res <- make_stability_result()
  p <- plot_morphospace_stability(res, x_axis = "count",
                                  show_ci = FALSE, show_points = FALSE)
  built <- ggplot2::ggplot_build(p)
  expect_setequal(unique(built$data[[1]]$x), c(5, 10, 20))
})

test_that("plot_morphospace_stability errors when no requested metric is present", {
  expect_error(plot_morphospace_stability(make_stability_result(), metrics = "nope"),
               "No matching metrics")
})
