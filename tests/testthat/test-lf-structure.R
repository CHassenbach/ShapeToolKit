test_that("lf_structure splits filenames into named factor columns", {
  res <- lf_structure(c("ctrl_01.jpg", "ctrl_02.jpg", "trt_01.jpg"),
                      names = c("group", "id"))
  expect_s3_class(res, "tbl_df")
  expect_named(res, c("group", "id"))
  expect_equal(as.character(res$group), c("ctrl", "ctrl", "trt"))
  expect_true(is.factor(res$id))
})

test_that("lf_structure can trim the extension", {
  res <- lf_structure(c("a_1.txt", "b_2.txt"), names = c("g", "n"),
                      trim.extension = TRUE)
  expect_equal(as.character(res$n), c("1", "2"))
})

test_that("lf_structure errors on inconsistent filename structure", {
  expect_error(lf_structure(c("a_1", "b_2_x")), "same filename structure")
})

test_that("lf_structure errors when names do not match the number of groups", {
  expect_error(lf_structure(c("a_1", "b_2"), names = "only_one"),
               "different from the number of groups")
})
