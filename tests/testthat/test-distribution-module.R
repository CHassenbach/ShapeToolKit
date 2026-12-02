make_dist_data <- function() {
  set.seed(1)
  data.frame(
    PC1 = stats::rnorm(20),
    PC2 = stats::rnorm(20),
    grp = rep(c("A", "B"), each = 10)
  )
}

test_that("distribution module builds a grouped boxplot", {
  data <- make_dist_data()
  shiny::testServer(distribution_server, args = list(data_reactive = shiny::reactive(data)), {
    session$setInputs(dp_type = "boxplot", dp_y = "PC1", dp_group = "grp",
                      dp_groupvals = c("A", "B"), bp_notch = FALSE, bp_outliers = TRUE,
                      bp_jitter = FALSE, dp_run = 1)
    expect_s3_class(session$returned$plot(), "ggplot")
  })
})

test_that("distribution module builds a violin plot across several columns", {
  data <- make_dist_data()
  shiny::testServer(distribution_server, args = list(data_reactive = shiny::reactive(data)), {
    session$setInputs(dp_type = "violin", dp_y = c("PC1", "PC2"), dp_group = "",
                      vio_box = TRUE, vio_jitter = FALSE, dp_run = 1)
    p <- session$returned$plot()
    expect_s3_class(p, "ggplot")
    expect_equal(nrow(p$data), 40)
  })
})

test_that("distribution histogram uses only the first selected column", {
  data <- make_dist_data()
  shiny::testServer(distribution_server, args = list(data_reactive = shiny::reactive(data)), {
    session$setInputs(dp_type = "histogram", dp_y = "PC1", dp_group = "",
                      hist_bins = 10, hist_normalize = FALSE, hist_density = FALSE, dp_run = 1)
    p <- session$returned$plot()
    expect_s3_class(p, "ggplot")
    expect_equal(p$labels$x, "PC1")
  })
})
