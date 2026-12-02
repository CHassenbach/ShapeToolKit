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

test_that("efourier_norm returns scale-invariant coefficients and reports the scale", {
  ef <- list(an = c(2, 0.5), bn = c(0.3, 0.1), cn = c(0.2, -0.4),
             dn = c(1.5, 0.2), ao = 0, co = 0)
  scaled <- ef
  for (k in c("an", "bn", "cn", "dn")) scaled[[k]] <- 2 * ef[[k]]

  norm1 <- efourier_norm(ef)
  norm2 <- efourier_norm(scaled)
  expect_equal(norm2$A, norm1$A)
  expect_equal(norm2$B, norm1$B)
  expect_equal(norm2$C, norm1$C)
  expect_equal(norm2$D, norm1$D)
  expect_equal(norm2$size, 2 * norm1$size)
})
