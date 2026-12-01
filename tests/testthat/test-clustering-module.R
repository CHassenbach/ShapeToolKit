make_cluster_data <- function() {
  set.seed(1)
  centres <- rbind(c(0, 0), c(10, 0), c(0, 10))
  pts <- do.call(rbind, lapply(seq_len(nrow(centres)), function(i) {
    matrix(stats::rnorm(60, sd = 0.3), ncol = 2) + matrix(centres[i, ], 30, 2, byrow = TRUE)
  }))
  data.frame(ID = paste0("s", seq_len(nrow(pts))), x = pts[, 1], y = pts[, 2])
}

test_that("clustering module runs k-means and returns the requested number of clusters", {
  data <- make_cluster_data()
  shiny::testServer(clustering_server, args = list(data_reactive = shiny::reactive(data)), {
    session$setInputs(x_col = "x", y_col = "y", method = "kmeans", k = 3, scale = FALSE,
                      show_hulls = TRUE, show_centers = TRUE, show_ellipses = FALSE, title = "",
                      run_clustering = 1)
    res <- session$returned$result()
    expect_s3_class(res$result, "cluster_plot_result")
    expect_equal(length(unique(res$result$clusters)), 3)
    expect_equal(nrow(res$data), nrow(data))
    expect_false("shape" %in% names(res$data))
  })
})

test_that("clustering module supports distance-threshold clustering", {
  data <- make_cluster_data()
  shiny::testServer(clustering_server, args = list(data_reactive = shiny::reactive(data)), {
    session$setInputs(x_col = "x", y_col = "y", method = "distance_threshold",
                      distance_threshold = 2, scale = FALSE, show_hulls = FALSE,
                      show_centers = FALSE, show_ellipses = FALSE, title = "",
                      run_clustering = 1)
    res <- session$returned$result()
    expect_s3_class(res$result, "cluster_plot_result")
    expect_equal(length(res$result$clusters), nrow(data))
  })
})

test_that("clustering module computes the elbow analysis and reports the optimal k", {
  data <- make_cluster_data()
  shiny::testServer(clustering_server, args = list(data_reactive = shiny::reactive(data)), {
    session$setInputs(x_col = "x", y_col = "y", scale = FALSE, max_k = 5, run_elbow = 1)
    expect_match(output$elbow_summary, "Optimal k")
  })
})

test_that("clustering module refuses identical X and Y variables", {
  data <- make_cluster_data()
  shiny::testServer(clustering_server, args = list(data_reactive = shiny::reactive(data)), {
    session$setInputs(x_col = "x", y_col = "x", method = "kmeans", k = 3, scale = FALSE,
                      show_hulls = FALSE, show_centers = FALSE, show_ellipses = FALSE, title = "",
                      run_clustering = 1)
    expect_null(session$returned$result())
  })
})

test_that("clustering module runs GMM with BIC selection over the chosen variables", {
  data <- make_cluster_data()
  shiny::testServer(clustering_server, args = list(data_reactive = shiny::reactive(data)), {
    session$setInputs(x_col = "x", y_col = "y", method = "gmm", gmm_vars = c("x", "y"),
                      gmm_max_g = 4, scale = FALSE, title = "", run_clustering = 1)
    res <- session$returned$result()
    expect_equal(res$gmm$summary$components, 3)
    expect_equal(length(res$result$clusters), nrow(data))
    expect_true(all(res$gmm$certainty >= 0 & res$gmm$certainty <= 1))
    expect_match(output$cluster_summary, "GMM model")
  })
})
