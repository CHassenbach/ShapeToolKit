render_html <- function(x) {
  rendered <- htmltools::renderTags(x)
  paste0(rendered$head, rendered$html)
}

test_that("stk_box applies the shared defaults and keeps the title", {
  html <- render_html(stk_box(title = "Inputs", "content"))
  expect_match(html, "box-primary", fixed = TRUE)
  expect_match(html, "Inputs", fixed = TRUE)
})

test_that("stk_box passes an explicit status through", {
  html <- render_html(stk_box(title = "Warnings", status = "warning", "content"))
  expect_match(html, "box-warning", fixed = TRUE)
  expect_no_match(html, "box-primary", fixed = TRUE)
})

test_that("stk_box starts collapsed when asked, without printing the flag", {
  html <- render_html(stk_box(title = "Details", collapsible = TRUE,
                              collapsed = TRUE, "content"))
  expect_match(html, "collapsed-box", fixed = TRUE)
  expect_no_match(html, "TRUE", fixed = TRUE)
})

test_that("stk_spinner wraps the output in a spinner", {
  html <- render_html(stk_spinner(shiny::plotOutput("p")))
  expect_match(html, "shiny-plot-output", fixed = TRUE)
  expect_match(html, "load-container", fixed = TRUE)
})

test_that("stk_action_button maps roles to button classes", {
  expect_match(render_html(stk_action_button("go", "Run")), "btn-primary", fixed = TRUE)
  expect_match(render_html(stk_action_button("go", "Load", role = "secondary")),
               "btn-default", fixed = TRUE)
  expect_match(render_html(stk_action_button("go", "Remove", role = "danger")),
               "btn-danger", fixed = TRUE)
  expect_match(render_html(stk_action_button("go", "Run", block = TRUE)),
               "btn-block", fixed = TRUE)
})

test_that("stk_download_button uses the shared download style and icon", {
  html <- render_html(stk_download_button("dl", "PNG"))
  expect_match(html, "btn-default btn-sm", fixed = TRUE)
  expect_match(html, "fa-download", fixed = TRUE)
  expect_match(html, "PNG", fixed = TRUE)
})

test_that("stk_notify keeps errors until dismissed", {
  expect_null(stk_notify_duration("error"))
})

test_that("stk_theme_head ships the stylesheet with the shared palette", {
  html <- render_html(stk_theme_head())
  expect_match(html, "<style", fixed = TRUE)
  expect_match(html, "--stk-accent", fixed = TRUE)
})
