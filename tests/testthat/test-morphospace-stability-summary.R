stability_summary_fixture <- function() {
  data.frame(
    metric_type = c(rep("iou", 4), rep("angle_deg", 4)),
    fraction = rep(c(0.1, 0.2, 0.5, 1), 2),
    realized_n = rep(c(5, 10, 25, 50), 2),
    mean = c(0.70, 0.91, 0.96, 0.99, 9, 4, 2, 1),
    sd = c(0.20, 0.04, 0.02, 0.01, 2, 1, 0.5, 0.1),
    stringsAsFactors = FALSE
  )
}

test_that("summarize_morphospace_stability recommends the first fraction meeting each similarity threshold", {
  res <- summarize_morphospace_stability(
    list(summary_table = stability_summary_fixture()),
    threshold = c(0.95, 0.90),
    sd_threshold = 0.05
  )
  iou <- res[res$metric_type == "iou", ]

  at_95 <- iou[iou$similarity_threshold == 0.95, ]
  expect_true(at_95$converged)
  expect_equal(at_95$recommended_fraction, 0.5)
  expect_equal(at_95$recommended_sample_size, 25)

  at_90 <- iou[iou$similarity_threshold == 0.90, ]
  expect_equal(at_90$recommended_fraction, 0.2)
})

test_that("summarize_morphospace_stability reports non-convergence when no fraction qualifies", {
  res <- summarize_morphospace_stability(
    list(summary_table = stability_summary_fixture()),
    threshold = 0.95,
    sd_threshold = 0.001
  )
  iou <- res[res$metric_type == "iou", ]
  expect_false(iou$converged)
  expect_true(is.na(iou$recommended_fraction))
  expect_true(is.na(iou$recommended_sample_size))
})

test_that("summarize_morphospace_stability uses the angle threshold for _deg metrics", {
  res <- summarize_morphospace_stability(
    list(summary_table = stability_summary_fixture()),
    angle_threshold_deg = 5
  )
  angle <- res[res$metric_type == "angle_deg", ]
  expect_equal(angle$metric_family, "angle")
  expect_equal(angle$recommended_fraction, 0.2)
})

test_that("summarize_morphospace_stability also applies the angle SD limit when given", {
  res <- summarize_morphospace_stability(
    list(summary_table = stability_summary_fixture()),
    angle_threshold_deg = 5,
    angle_sd_threshold_deg = 0.6
  )
  angle <- res[res$metric_type == "angle_deg", ]
  expect_equal(angle$recommended_fraction, 0.5)
})

test_that("summarize_morphospace_stability rejects a threshold with no finite values", {
  expect_error(
    summarize_morphospace_stability(list(summary_table = stability_summary_fixture()), threshold = NA),
    "at least one finite"
  )
})

test_that("compute_morphospace_stability validates its arguments before importing shapes", {
  expect_error(compute_morphospace_stability(tempdir(), sample_fractions = c(0.5, 1.5)),
               "open interval")
  expect_error(compute_morphospace_stability(tempdir(), sample_fractions = numeric(0)),
               "non-empty")
  expect_error(compute_morphospace_stability(tempdir(), n_repeats = 0),
               "positive integer")
})
