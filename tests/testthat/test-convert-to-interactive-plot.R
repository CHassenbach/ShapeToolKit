test_that("convert_to_interactive_plot builds a tagged scatter with ID hover text", {
  skip_if_not_installed("plotly")

  d <- data.frame(ID = c("a", "b", "c"), x = c(1.23456, 2, 3), y = c(3, 1, 2))
  p <- convert_to_interactive_plot(d, "x", "y")

  expect_s3_class(p, "plotly")
  expect_equal(p$x$source, "morphospace")
  expect_equal(as.numeric(p$x$data[[1]]$x), d$x)
  expect_match(p$x$data[[1]]$text[1], "ID: a<br>x: 1.235<br>y: 3.000", fixed = TRUE)
})
