test_that("plot_mean_shapes_stability draws one outline per run", {
  res <- make_stability_fixture(n_runs = 3)
  p <- plot_mean_shapes_stability(res, show_reference = FALSE)

  expect_s3_class(p, "ggplot")
  layer_ids <- unlist(lapply(p$layers, function(l) l$data$group_id))
  expect_setequal(unique(layer_ids), c("run_1", "run_2", "run_3"))
})

test_that("plot_mean_shapes_stability adds a reference layer only when requested", {
  res <- make_stability_fixture(n_runs = 2)
  with_ref <- plot_mean_shapes_stability(res, show_reference = TRUE)
  without_ref <- plot_mean_shapes_stability(res, show_reference = FALSE)

  expect_gt(length(with_ref$layers), length(without_ref$layers))
})

test_that("plot_mean_shapes_stability errors when there are no mean shapes", {
  res <- make_stability_fixture()
  res$mean_coe_per_run <- NULL

  expect_error(plot_mean_shapes_stability(res), "No mean shape data")
})
