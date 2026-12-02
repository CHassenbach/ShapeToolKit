test_that("import_txt reads each txt file as a matrix named after the file", {
  dir <- tempfile("txt")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  writeLines(c("1 2", "3 4", "5 6"), file.path(dir, "a.txt"))
  writeLines(c("7 8", "9 10"), file.path(dir, "b.txt"))

  res <- import_txt(file.path(dir, c("a.txt", "b.txt")))

  expect_equal(names(res), c("a", "b"))
  expect_equal(unname(res$a), matrix(c(1, 3, 5, 2, 4, 6), ncol = 2))
  expect_equal(unname(res$b), matrix(c(7, 9, 8, 10), ncol = 2))
})

test_that("import_txt passes extra arguments to read.table", {
  dir <- tempfile("txt")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  writeLines(c("x y", "1 2", "3 4"), file.path(dir, "h.txt"))

  res <- import_txt(file.path(dir, "h.txt"), header = TRUE)

  expect_equal(colnames(res$h), c("x", "y"))
  expect_equal(unname(res$h[, "y"]), c(2, 4))
})
