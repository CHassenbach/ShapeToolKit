hull_test_data <- function() {
  set.seed(1)
  data.frame(
    ID = 1:12,
    PC1 = rnorm(12), PC2 = rnorm(12),
    PC3 = rnorm(12), PC4 = rnorm(12),
    species = rep(c("A", "B"), each = 6)
  )
}

test_that("get_hull_specimen_table returns one section per group and column pair", {
  res <- get_hull_specimen_table(
    data = hull_test_data(),
    x_cols = c("PC1", "PC3"), y_cols = c("PC2", "PC4"),
    group_col = "species", verbose = FALSE
  )
  expect_s3_class(res, "hull_specimen_table_result")
  expect_equal(res$metadata$n_column_pairs, 2)
  expect_equal(res$metadata$n_groups, 2)
  expect_equal(res$summary$value[res$summary$metric == "Total sections"], 4)
})

test_that("get_hull_specimen_table restricts output to the requested group values", {
  res <- get_hull_specimen_table(
    data = hull_test_data(),
    x_cols = "PC1", y_cols = "PC2", group_col = "species",
    group_vals = "B", verbose = FALSE
  )
  expect_equal(res$metadata$n_groups, 1)
})

test_that("get_hull_specimen_table rejects x_cols and y_cols of different lengths", {
  expect_error(
    get_hull_specimen_table(hull_test_data(), x_cols = c("PC1", "PC3"),
                            y_cols = "PC2", group_col = "species", verbose = FALSE),
    "must have the same length"
  )
})
