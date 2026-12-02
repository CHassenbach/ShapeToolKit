test_that("import_Conte traces the square outline from a top-edge start", {
  img <- matrix(0, 30, 30)
  img[8:20, 6:18] <- 1
  out <- import_Conte(img, c(8, 10))
  expect_equal(range(out[, 1]), c(6, 18))
  expect_equal(range(out[, 2]), c(10, 22))
})

test_that("import_Conte gives the same outline from a start inside the shape", {
  img <- matrix(0, 30, 30)
  img[8:20, 6:18] <- 1
  top <- import_Conte(img, c(8, 10))
  inside <- import_Conte(img, c(12, 10))
  expect_equal(inside, top)
})
