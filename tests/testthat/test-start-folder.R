reset_start_dir <- function() stk_set_start_dir(NULL)

temp_dir <- function() {
  dir <- tempfile("start-folder-")
  dir.create(dir)
  dir
}

mock_volumes <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    getVolumes = function() function() c(Data = "D:/"),
    .package = "shinyFiles",
    .env = env
  )
}

test_that("roots are a plain named vector, as shinyFiles requires", {
  mock_volumes()
  reset_start_dir()
  roots <- stk_file_roots()
  expect_true(is.character(roots))
  expect_false(is.function(roots))
  expect_true(all(c("Data", "Home", "Working Dir") %in% names(roots)))
})

test_that("a set start folder becomes the first root", {
  mock_volumes()
  reset_start_dir()
  start <- temp_dir()
  stk_set_start_dir(start)
  roots <- stk_file_roots()
  expect_equal(names(roots)[1], "Start folder")
  expect_equal(unname(roots[[1]]), start)
  expect_true("Data" %in% names(roots))
})

test_that("clearing the start folder removes it from the roots", {
  mock_volumes()
  reset_start_dir()
  stk_set_start_dir(temp_dir())
  stk_set_start_dir(NULL)
  expect_false("Start folder" %in% names(stk_file_roots()))
})

test_that("a start folder that no longer exists is ignored", {
  mock_volumes()
  reset_start_dir()
  stk_set_start_dir(file.path(temp_dir(), "gone"))
  expect_false("Start folder" %in% names(stk_file_roots()))
})
