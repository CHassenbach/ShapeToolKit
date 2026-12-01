make_session <- function(start = NULL) {
  session <- list(userData = new.env())
  session$userData$stk_start_dir <- shiny::reactiveVal(start)
  session
}

mock_volumes <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    getVolumes = function() function() c(Data = "D:/"),
    .package = "shinyFiles",
    .env = env
  )
}

test_that("a set start folder becomes the first root", {
  mock_volumes()
  start <- withr::local_tempdir()
  roots <- stk_file_roots(make_session(start))()
  expect_equal(names(roots)[1], "Start folder")
  expect_equal(unname(roots[[1]]), start)
  expect_true("Data" %in% names(roots))
})

test_that("roots are built on each call so a later start folder is picked up", {
  mock_volumes()
  session <- make_session(NULL)
  roots_fn <- stk_file_roots(session)
  expect_false("Start folder" %in% names(roots_fn()))
  session$userData$stk_start_dir(withr::local_tempdir())
  expect_equal(names(roots_fn())[1], "Start folder")
})

test_that("a start folder that no longer exists is ignored", {
  mock_volumes()
  missing <- file.path(withr::local_tempdir(), "gone")
  roots <- stk_file_roots(make_session(missing))()
  expect_false("Start folder" %in% names(roots))
})
