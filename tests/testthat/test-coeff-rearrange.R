test_that("coeff_rearrange by name keeps rank order within each name", {
  m <- matrix(1:8, nrow = 2, byrow = TRUE,
              dimnames = list(NULL, c("a1", "b1", "a2", "b2")))
  res <- coeff_rearrange(m, by = "name")
  expect_equal(colnames(res), c("a1", "a2", "b1", "b2"))
  expect_equal(unname(res[1, ]), c(1, 3, 2, 4))
})

test_that("coeff_rearrange by rank groups names within each rank", {
  m <- matrix(1:8, nrow = 2, byrow = TRUE,
              dimnames = list(NULL, c("a1", "a2", "b1", "b2")))
  res <- coeff_rearrange(m, by = "rank")
  expect_equal(colnames(res), c("a1", "b1", "a2", "b2"))
  expect_equal(unname(res[1, ]), c(1, 3, 2, 4))
})
