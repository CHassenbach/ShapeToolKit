test_that("default 2D gap detection uses a convex domain hull without warnings", {
  set.seed(1)
  scores <- data.frame(PC1 = rnorm(40), PC2 = rnorm(40), PC3 = rnorm(40))

  res <- NULL
  expect_no_warning(
    res <- detect_morphospace_gaps(
      scores,
      grid_resolution = 20,
      monte_carlo_iterations = 10,
      bootstrap_iterations = 5,
      verbose = FALSE
    )
  )
  expect_equal(res$parameters$hull_type, "convex")
})
