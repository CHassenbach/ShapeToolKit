test_that("coeff_sel picks the retained harmonics of every coefficient block", {
  expect_equal(coeff_sel(retain = 3, drop = 0, nb.h = 4, cph = 2), c(1, 2, 3, 5, 6, 7))
  expect_equal(coeff_sel(retain = 3, drop = 1, nb.h = 4, cph = 2), c(2, 3, 6, 7))
})

test_that("coeff_split returns one named block per coefficient family", {
  blocks <- coeff_split(1:8, nb.h = 4, cph = 2)
  expect_named(blocks, c("an", "bn"))
  expect_equal(blocks$an, 1:4)
  expect_equal(blocks$bn, 5:8)
})

test_that("coeff_split infers the harmonic count when nb.h is missing", {
  expect_equal(coeff_split(1:8, cph = 2), coeff_split(1:8, nb.h = 4, cph = 2))
})

test_that("edm returns the euclidean distance between matching rows", {
  m1 <- matrix(c(0, 0, 1, 1), ncol = 2, byrow = TRUE)
  m2 <- matrix(c(3, 4, 1, 1), ncol = 2, byrow = TRUE)
  expect_equal(edm(m1, m2), c(5, 0))
})
