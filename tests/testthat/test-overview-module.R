test_that("stk_group_colours prefers picked colours and falls back to the palette", {
  cols <- stk_group_colours(c("A", "B", "C"), picked = c(B = "#00ff00", Z = "#000000"))
  expect_equal(names(cols), c("A", "B", "C"))
  expect_equal(unname(cols["B"]), "#00ff00")
  expect_equal(unname(cols["A"]), unname(stk_group_colours(c("A", "B", "C"))["A"]))
  expect_false("Z" %in% names(cols))
})

test_that("overview module passes the picked group colours to Haug_overview", {
  set.seed(2)
  data <- data.frame(
    a = stats::rnorm(30), b = stats::rnorm(30),
    grp = rep(c("A", "B"), each = 15)
  )
  captured <- NULL
  testthat::local_mocked_bindings(
    Haug_overview = function(...) {
      captured <<- list(...)
      structure(list(plots = list(), boxplot = NULL, tables = NULL, metadata = list()),
                class = "haug_overview_result")
    },
    .package = "ShapeToolKit"
  )
  shiny::testServer(overview_server, args = list(data_reactive = shiny::reactive(data)), {
    session$setInputs(cols = c("a", "b"), group_col = "grp", group_vals = c("A", "B"),
                      colour_A = "#ff0000", colour_B = "#00ff00", point_shape = 21,
                      plot_style = "Haug", point_size = 2, title_size = 24, label_size = 20,
                      tick_size = 15, hulls_show_all = FALSE, hull_alpha = 0.3,
                      contours_show_all = FALSE, contour_linewidth = 1, export_pdf = FALSE,
                      export_filename = "overview_plots.pdf", export_width = 10,
                      export_height = 10, show_table = FALSE, run = 1)
    expect_equal(captured$colors, c(A = "#ff0000", B = "#00ff00"))
    expect_equal(captured$group_col, "grp")
  })
})
