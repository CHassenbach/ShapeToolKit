test_that("2D interactive shape_plot builds a direct plotly figure with click traces first", {
  skip_if_not_installed("plotly")
  set.seed(1)
  d <- data.frame(ID = paste0("s", 1:40), PC1 = rnorm(40), PC2 = rnorm(40),
                  species = rep(c("A", "B"), each = 20))

  p <- shape_plot(d, "PC1", "PC2", group_col = "species", interactive = TRUE,
                  verbose = FALSE, pca_model = list(rotation = diag(2)),
                  features = list(hulls = list(show = TRUE),
                                  ellipses = list(show = TRUE)))

  expect_s3_class(p, "plotly")
  expect_equal(p$x$source, "morphospace")
  expect_false(is.null(attr(p, "pca_model")))
  # Trace 0: invisible grid used for clicks; trace 1: selection marker
  expect_equal(p$x$data[[1]]$name, "morphospace")
  expect_equal(p$x$data[[2]]$name, "selection")
})

test_that("2D interactive hover text shows IDs and coordinates rounded to 3 decimals", {
  skip_if_not_installed("plotly")
  d <- data.frame(ID = c("a", "b"), PC1 = c(0.123456789, -1.98765432),
                  PC2 = c(2.000001, 3.5))

  p <- shape_plot(d, "PC1", "PC2", interactive = TRUE, verbose = FALSE)
  point_trace <- p$x$data[[length(p$x$data)]]

  expect_equal(point_trace$text[1], "ID: a<br>PC1: 0.123<br>PC2: 2.000")
  expect_equal(point_trace$text[2], "ID: b<br>PC1: -1.988<br>PC2: 3.500")
})
