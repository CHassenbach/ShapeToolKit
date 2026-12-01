#' Unified theme for the ShapeToolKit app
#'
#' Adds the shared stylesheet to a shinydashboard page. The stylesheet sets
#' colours, spacing and box styling once so every section looks the same.
#'
#' @return A `shiny` head tag holding the theme stylesheet.
#' @seealso [stk_box()]
#' @export
stk_theme_head <- function() {
  shiny::tags$head(shiny::tags$style(shiny::HTML(stk_theme_css())))
}

#' A shinydashboard box with the app's default styling
#'
#' Thin wrapper around [shinydashboard::box()] that applies the defaults used by
#' every app section: solid header, primary status and full width.
#'
#' @param ... Contents of the box.
#' @param title Box title, or `NULL` for none.
#' @param status Box colour status, passed to [shinydashboard::box()].
#' @param width Width in grid columns (1-12).
#' @param solidHeader Whether to use a solid header.
#' @param collapsible Whether the box can be collapsed.
#' @param collapsed Whether a collapsible box starts collapsed.
#'
#' @return A `shinydashboard` box.
#' @export
stk_box <- function(..., title = NULL, status = "primary", width = 12,
                    solidHeader = TRUE, collapsible = FALSE, collapsed = FALSE) {
  shinydashboard::box(
    ...,
    title = title,
    status = status,
    width = width,
    solidHeader = solidHeader,
    collapsible = collapsible,
    collapsed = collapsed
  )
}

# Shared colours and spacing live in CSS custom properties so the palette is
# defined in one place.
stk_theme_css <- function() {
  "
  :root {
    --stk-accent: #3c8dbc;
    --stk-accent-dark: #2c6f99;
    --stk-muted: #6c757d;
    --stk-border: #dddddd;
    --stk-gap: 12px;
    --stk-radius: 4px;
  }
  .content-wrapper, .right-side { background-color: #f4f6f9; }
  .box { border-radius: var(--stk-radius); }
  .box.box-solid.box-primary > .box-header {
    background-color: var(--stk-accent);
    background: var(--stk-accent);
  }
  .box-title { font-weight: 600; }
  .stk-help { color: var(--stk-muted); font-size: 0.9em; margin-bottom: var(--stk-gap); }
  .stk-actions { margin-top: var(--stk-gap); }
  .stk-actions .btn { margin-right: 6px; margin-bottom: 6px; }
  .stk-panel {
    border: 1px solid var(--stk-border);
    border-radius: var(--stk-radius);
    padding: 10px;
    height: 100%;
  }
  "
}
