test_that("ed returns the euclidean distance between two points", {
  expect_equal(ed(c(0, 0), c(3, 4)), 5)
  expect_equal(ed(c(1, 1), c(1, 1)), 0)
})

test_that("edi returns the point at relative distance r from pt1", {
  expect_equal(edi(c(0, 1), c(1, 0), r = 0.25), c(0.25, 0.75))
  expect_equal(edi(c(0, 0), c(2, 4)), c(1, 2))
  expect_equal(edi(c(0, 0), c(2, 4), r = 1), c(2, 4))
})
