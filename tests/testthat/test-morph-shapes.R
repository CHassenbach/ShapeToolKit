test_that("morph filenames substitute step placeholders without format warnings", {
  expect_no_warning(name1 <- .generate_morph_filename(1, "shape_morphed_{step}", "jpg"))
  expect_equal(name1, "shape_morphed_1.jpg")
  expect_no_warning(name2 <- .generate_morph_filename(7, "sequence_{step:03d}", "png"))
  expect_equal(name2, "sequence_007.png")
  expect_equal(.generate_morph_filename(2, "morph_{step}.jpg", "jpg"), "morph_2.jpg")
})
