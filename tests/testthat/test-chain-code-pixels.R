test_that("chc2pix and pix2chc are inverse for all eight chain codes", {
  chc <- 0:7
  pix <- rbind(c(0, 0), chc2pix(chc))
  expect_equal(pix2chc(pix), chc)
})

test_that("chc2pix walks one pixel per code from the origin", {
  pix <- chc2pix(c(0, 0, 2))
  expect_equal(unname(pix), rbind(c(1, 0), c(2, 0), c(2, 1)), ignore_attr = TRUE)
})

test_that("pix2chc rejects steps that are not single neighbouring pixels", {
  expect_error(pix2chc(rbind(c(0, 0), c(2, 0))), "entire pixels")
})

test_that("pix2chc errors when a step has no displacement", {
  expect_error(pix2chc(rbind(c(0, 0), c(1, 0), c(1, 0))), "displacement")
  expect_error(pix2chc(rbind(c(0, 0), c(0, 0))), "displacement")
})

test_that("chc2pix rejects codes outside 0-7", {
  expect_error(chc2pix(c(0, 8)), "between 0 and 7")
})
