make_plot_data <- function() {
  data.frame(x = 1:6, y = c(2, 4, 3, 5, 7, 6), z = c(1, 0, 1, 0, 1, 0),
             grp = rep(c("A", "B"), 3))
}

# Captures stk_notify() calls made by the plotting module's guards.
capture_notifications <- function(code) {
  notes <- list()
  testthat::local_mocked_bindings(
    stk_notify = function(message, type = "message", ...) {
      notes[[length(notes) + 1]] <<- list(message = message, type = type)
    },
    .package = "ShapeToolKit"
  )
  code
  notes
}

test_that("plotting render warns and draws nothing when no data is imported", {
  notes <- capture_notifications(
    shiny::testServer(plotting_server, args = list(data_reactive = shiny::reactive(NULL)), {
      session$setInputs(render = 1)
      expect_error(output$plot, class = "shiny.silent.error")
    })
  )
  expect_equal(notes[[1]]$type, "warning")
  expect_match(notes[[1]]$message, "No data available")
})

test_that("plotting render asks for X and Y columns when none are selected", {
  data <- make_plot_data()
  notes <- capture_notifications(
    shiny::testServer(plotting_server, args = list(data_reactive = shiny::reactive(data)), {
      session$setInputs(render = 1, x_col = "", y_col = "y", mode_3d = FALSE)
      expect_error(output$plot, class = "shiny.silent.error")
    })
  )
  expect_match(notes[[1]]$message, "Please select X and Y columns")
})

test_that("plotting 3D mode without a valid Z column is refused", {
  data <- make_plot_data()
  notes <- capture_notifications(
    shiny::testServer(plotting_server, args = list(data_reactive = shiny::reactive(data)), {
      session$setInputs(render = 1, x_col = "x", y_col = "y", mode_3d = TRUE, z_col = "missing")
      expect_error(output$plot, class = "shiny.silent.error")
    })
  )
  expect_match(notes[[1]]$message, "no valid Z column")
})
