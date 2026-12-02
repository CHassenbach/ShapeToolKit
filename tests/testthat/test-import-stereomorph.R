test_that("the StereoMorph importers stop with a deprecation message", {
  expect_error(import_StereoMorph_curve1("missing.txt"), "deprecated")
  expect_error(import_StereoMorph_curve("missing_dir", names = NULL), "deprecated")
  expect_error(import_StereoMorph_ldk1("missing.txt"), "deprecated")
  expect_error(import_StereoMorph_ldk("missing_dir", names = NULL), "deprecated")
})
