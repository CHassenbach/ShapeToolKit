make_axis_shift_result <- function() {
  run_df <- data.frame(
    fraction = c(0.5, 0.5, 1, 1),
    realized_n = c(10L, 10L, 20L, 20L),
    repeat_id = c(1L, 2L, 1L, 2L),
    axis_pc1_deg = c(2, 4, 1, 3),
    axis_pc2_deg = c(10, 20, 5, 7),
    axis_pc1_sim = c(0.9, 0.8, 0.99, 0.97),
    axis_pc2_sim = c(0.5, 0.6, 0.7, 0.8)
  )
  list(run_results = run_df)
}

test_that("plot_pca_axis_shift averages each axis across repeats per fraction", {
  p <- plot_pca_axis_shift(make_axis_shift_result(), show_ci = FALSE)
  pc1_half <- p$data[p$data$fraction == 0.5 & p$data$pc_axis == "PC1", ]
  expect_equal(pc1_half$mean, 3)
})

test_that("plot_pca_axis_shift keeps only the first max_axes components", {
  p <- plot_pca_axis_shift(make_axis_shift_result(), max_axes = 1)
  expect_equal(unique(p$data$pc_axis), "PC1")
})

test_that("plot_pca_axis_shift errors when the requested value type has no columns", {
  res <- make_axis_shift_result()
  res$run_results$axis_pc1_sim <- NULL
  res$run_results$axis_pc2_sim <- NULL
  expect_error(plot_pca_axis_shift(res, value_type = "similarity"),
               "No per-axis shift columns")
})
