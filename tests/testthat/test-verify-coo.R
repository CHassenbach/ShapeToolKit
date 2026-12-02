test_that("verify returns a valid Out object unchanged in content", {
  coo <- list(cbind(c(0, 1, 1), c(0, 0, 1)), cbind(c(0, 2, 2), c(0, 0, 2)))
  out <- Out(coo)
  res <- verify(out)
  expect_s3_class(res, "Out")
  expect_equal(length(res$coo), 2)
})

test_that("verify rejects non-Coo objects", {
  expect_error(verify(list(1, 2)), "only implemented on Coo")
})

test_that("verify errors when $fac does not match the number of shapes", {
  coo <- list(cbind(c(0, 1, 1), c(0, 0, 1)), cbind(c(0, 2, 2), c(0, 0, 2)))
  out <- Out(coo)
  out$fac <- data.frame(group = "a")
  expect_error(verify(out), "number of rows in \\$fac")
})
