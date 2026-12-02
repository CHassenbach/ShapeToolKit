circle_outline <- function(radius = 1, n = 24) {
  angles <- seq(0, 2 * pi, length.out = n + 1)[-1]
  cbind(radius * cos(angles), radius * sin(angles))
}

panel_data <- function(with_shapes = TRUE) {
  df <- data.frame(
    specimen = c("A", "B", "C"),
    grp = c("north", "south", "north"),
    stringsAsFactors = FALSE
  )
  df$shape <- lapply(c(1, 2, 1.5), circle_outline)
  if (!with_shapes) df$shape <- list(NULL, NULL, NULL)
  df
}

test_that("status reports mapped shapes and the missing-data states", {
  panel_rv <- shiny::reactiveVal(NULL)
  shiny::testServer(shape_panel_server, args = list(data_reactive = panel_rv), {
    expect_match(as.character(output$status_ui$html), "No data loaded", fixed = TRUE)
    panel_rv(data.frame(specimen = "A", stringsAsFactors = FALSE))
    session$flushReact()
    expect_match(as.character(output$status_ui$html), "No 'shape' column", fixed = TRUE)
    panel_rv(panel_data(with_shapes = FALSE))
    session$flushReact()
    expect_match(as.character(output$status_ui$html), "No shapes were successfully mapped", fixed = TRUE)
    panel_rv(panel_data())
    session$flushReact()
    expect_match(as.character(output$status_ui$html), "3 of 3 rows have mapped shapes", fixed = TRUE)
  })
})

test_that("generating a grouped panel reports the specimen count", {
  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")
  panel_rv <- shiny::reactiveVal(panel_data())

  shiny::testServer(shape_panel_server, args = list(data_reactive = panel_rv), {
    session$setInputs(label_col = "specimen", group_col = "grp", generate = 1,
                      ncols = 2, label_size = 7, show_labels = TRUE,
                      panel_spacing = 0.5, border_color = "black",
                      fill_alpha = 0.85, border_size = 0.25)
    expect_match(as.character(output$download_ui$html), "Download Panel", fixed = TRUE)
  })

  expect_length(messages, 1)
  expect_equal(messages[[1]]$type, "message")
  expect_equal(messages[[1]]$msg, "Panel generated with 3 specimens.")
})

test_that("generating without a shape column warns and shows no panel", {
  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")
  panel_rv <- shiny::reactiveVal(data.frame(specimen = "A", stringsAsFactors = FALSE))

  shiny::testServer(shape_panel_server, args = list(data_reactive = panel_rv), {
    session$setInputs(generate = 1)
    expect_null(output$download_ui$html)
  })

  expect_length(messages, 1)
  expect_equal(messages[[1]]$type, "warning")
  expect_match(messages[[1]]$msg, "No shape column found", fixed = TRUE)
})
