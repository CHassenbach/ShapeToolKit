test_that("which_out.default flags values far from the median", {
  x <- c(0, 0.1, -0.1, 0.05, -0.05, 0.02, -0.02, 0.03, -0.03, 50)
  expect_equal(which_out(x), 10)
})

test_that("which_out.default returns NA when nothing is an outlier", {
  expect_true(is.na(which_out(c(1, 2, 3))))
})

test_that("which_out.Ldk reports the specimen, landmark and coordinate of an outlier", {
  set.seed(1)
  coo <- lapply(1:10, function(i) matrix(rnorm(10), ncol = 2))
  names(coo) <- paste0("s", 1:10)
  x <- structure(list(coo = coo), class = c("Ldk", "list"))
  x$coo$s10[1, 1] <- 100
  out <- suppressMessages(which_out(x, conf = 1e-3))
  expect_equal(out$shape, "s10")
  expect_equal(out$row, 1)
  expect_equal(out$coordinate, "x")
})

test_that("which_out.Ldk returns NA when no landmark is an outlier", {
  set.seed(1)
  coo <- lapply(1:10, function(i) matrix(rnorm(10), ncol = 2))
  x <- structure(list(coo = coo), class = c("Ldk", "list"))
  expect_true(is.na(which_out(x, conf = 1e-3)))
})

test_that("which_out.Coe flags the specimen with an extreme outline", {
  circle <- function(r, n = 60) {
    t <- seq(0, 2 * pi, length.out = n + 1)[-1]
    cbind(r * cos(t), r * sin(t))
  }
  radii <- c(1, 1.01, 0.99, 1.02, 0.98, 1.01, 0.99, 1, 1.02, 0.98, 1.01, 6)
  coe <- efourier(Out(lapply(radii, circle)), nb.h = 3, norm = FALSE)
  expect_equal(which_out(coe, conf = 1e-3, nax = 0.99), 12)
})
