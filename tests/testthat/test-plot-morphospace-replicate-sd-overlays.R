test_that("plot_morphospace_replicate_sd_overlays always includes the mean (0 SD) level", {
  res <- make_stability_fixture(n_runs = 2)
  p <- plot_morphospace_replicate_sd_overlays(res, pcs = 1, sd_values = c(-1, 1))

  expect_s3_class(p, "ggplot")
  expect_true("Mean (0 SD)" %in% as.character(p$data$sd_label))
})

test_that("plot_morphospace_replicate_sd_overlays draws runs x PCs x SD levels", {
  res <- make_stability_fixture(n_runs = 2)
  p <- plot_morphospace_replicate_sd_overlays(res, pcs = 1:2, sd_values = c(-1, 1))

  # 2 runs * 2 PCs * (2 SD values + the 0 SD mean)
  expect_equal(length(unique(p$data$group)), 2 * 2 * 3)
})

test_that("plot_morphospace_replicate_sd_overlays errors when there are no run models", {
  res <- make_stability_fixture()
  res$run_models <- list()

  expect_error(plot_morphospace_replicate_sd_overlays(res))
})
