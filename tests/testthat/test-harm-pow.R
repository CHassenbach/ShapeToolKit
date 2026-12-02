test_that("harm_pow returns half the squared an and bn per harmonic", {
  xf <- list(an = c(2, 0), bn = c(0, 2))
  hp <- harm_pow(xf)
  expect_equal(unname(hp), c(2, 2))
  expect_equal(names(hp), c("H1", "H2"))
})

test_that("harm_pow adds cn and dn when they are present", {
  xf <- list(an = 1, bn = 0, cn = 0, dn = 2)
  expect_equal(unname(harm_pow(xf)), 2.5)
})

test_that("harm_pow rejects non-list input", {
  expect_error(harm_pow(c(1, 2)), "harmonic coefficients")
})
