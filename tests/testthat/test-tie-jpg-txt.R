test_that("tie_jpg_txt reports jpg and txt files that do not pair up", {
  expect_error(tie_jpg_txt(c("a.jpg", "a.txt", "b.jpg")), "mismatches")
})

test_that("tie_jpg_txt builds an Out whose landmarks index the outline", {
  dir <- tempfile("tie")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  mask <- matrix(1, 60, 60)
  mask[20:40, 20:40] <- 0
  jpeg::writeJPEG(array(rep(mask, 3), dim = c(60, 60, 3)),
                  file.path(dir, "s1.jpg"), quality = 1)
  writeLines(c("10 10", "30 30", "50 50"), file.path(dir, "s1.txt"))

  res <- suppressMessages(tie_jpg_txt(file.path(dir, c("s1.jpg", "s1.txt"))))

  expect_s3_class(res, "Out")
  expect_equal(names(res$coo), "s1")
  expect_length(res$ldk[[1]], 3)
  expect_true(all(res$ldk[[1]] >= 1 & res$ldk[[1]] <= nrow(res$coo[[1]])))
})
