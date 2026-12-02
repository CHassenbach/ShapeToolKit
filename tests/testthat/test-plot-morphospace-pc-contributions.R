test_that("plot_morphospace_pc_contributions facets by the requested PCs", {
  res <- make_stability_fixture()
  p <- plot_morphospace_pc_contributions(res, pcs = 1:2, sd_values = c(-1, 1))

  expect_s3_class(p, "ggplot")
  expect_equal(length(unique(p$data$pc_label)), 2)
})

test_that("plot_morphospace_pc_contributions draws one outline per PC and SD level", {
  res <- make_stability_fixture()
  p <- plot_morphospace_pc_contributions(res, pcs = 1:2, sd_values = c(-2, -1, 1, 2))

  expect_equal(length(unique(p$data$group)), 2 * 4)
})

test_that("plot_morphospace_pc_contributions errors when no valid PC is selected", {
  res <- make_stability_fixture()

  expect_error(
    plot_morphospace_pc_contributions(res, pcs = 99),
    "No valid PC indices selected"
  )
})
