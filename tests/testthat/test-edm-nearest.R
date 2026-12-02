test_that("edm_nearest returns the shortest distance from each point of m1", {
  m1 <- rbind(c(0, 0), c(10, 0))
  m2 <- rbind(c(1, 0), c(9, 0), c(5, 5))
  expect_equal(unname(edm_nearest(m1, m2)), c(1, 1))
})

test_that("edm_nearest full = TRUE also returns the row index in m2", {
  m1 <- rbind(c(0, 0), c(10, 0))
  m2 <- rbind(c(1, 0), c(9, 0), c(5, 5))
  res <- edm_nearest(m1, m2, full = TRUE)
  expect_equal(unname(res$d), c(1, 1))
  expect_equal(unname(res$pos), c(1, 2))
})
