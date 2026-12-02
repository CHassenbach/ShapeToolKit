test_that("flip_PCaxes negates the chosen axis of scores and rotation", {
  bp <- structure(list(x = matrix(c(1, 2, 3, 4), ncol = 2), rotation = diag(2)),
                  class = "PCA")
  flipped <- flip_PCaxes(bp, 1)
  expect_equal(flipped$x, matrix(c(-1, -2, 3, 4), ncol = 2))
  expect_equal(flipped$rotation, matrix(c(-1, 0, 0, 1), ncol = 2))
})

test_that("flip_PCaxes leaves the object unchanged when flipped twice", {
  bp <- structure(list(x = matrix(c(1, 2, 3, 4), ncol = 2), rotation = diag(2)),
                  class = "PCA")
  expect_equal(flip_PCaxes(flip_PCaxes(bp, 2), 2)$x, bp$x)
})

test_that("flip_PCaxes only reports a message for non-PCA input", {
  expect_message(flip_PCaxes(1, 1), "only defined on PCA objects")
})
