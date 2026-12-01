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

#' Loading spinner with the app's style
#'
#' Wraps an output in [shinycssloaders::withSpinner()] with the shared type and
#' accent colour.
#'
#' @param ui Output element to wrap, such as a [shiny::plotOutput()].
#' @param ... Further arguments passed to [shinycssloaders::withSpinner()].
#'
#' @return A spinner-wrapped output.
#' @export
stk_spinner <- function(ui, ...) {
  shinycssloaders::withSpinner(ui, type = 6, color = "#3c8dbc", ...)
}

#' Action button with the app's colour roles
#'
#' @param inputId Input id of the button.
#' @param label Button label.
#' @param role Colour role: `"primary"` for run/calculate/generate actions,
#'   `"secondary"` for load/select actions and `"danger"` for destructive ones.
#' @param icon Optional icon passed to [shiny::actionButton()].
#' @param block Whether the button spans the full width of its container.
#' @param ... Further arguments passed to [shiny::actionButton()].
#'
#' @return A [shiny::actionButton()].
#' @export
stk_action_button <- function(inputId, label, role = c("primary", "secondary", "danger"),
                              icon = NULL, block = FALSE, ...) {
  role <- match.arg(role)
  colour <- switch(role, primary = "btn-primary", secondary = "btn-default", danger = "btn-danger")
  shiny::actionButton(inputId, label, icon = icon,
                      class = paste(colour, if (block) "btn-block"), ...)
}

#' Download button with the app's style
#'
#' @param outputId Output id of the download handler.
#' @param label Button label, such as a format name (`"PNG"`).
#' @param block Whether the button spans the full width of its container.
#' @param ... Further arguments passed to [shiny::downloadButton()].
#'
#' @return A [shiny::downloadButton()] with a download icon.
#' @export
stk_download_button <- function(outputId, label, block = FALSE, ...) {
  shiny::downloadButton(outputId,
                        label = shiny::tagList(shiny::icon("download"), label),
                        class = paste("btn-default btn-sm", if (block) "btn-block"), ...)
}

#' Notification with the app's default durations
#'
#' Messages stay for 5 seconds, warnings for 6 seconds and errors until the
#' user dismisses them. Pass `duration` explicitly to override, or `NULL` for
#' progress notifications that are removed by code.
#'
#' @param message Notification text.
#' @param type One of `"message"`, `"warning"` or `"error"`.
#' @param duration Seconds before the notification closes, or `NULL`.
#' @param id Optional id, used to update or remove the notification later.
#' @param ... Further arguments passed to [shiny::showNotification()].
#'
#' @return The notification id, invisibly, from [shiny::showNotification()].
#' @export
stk_notify <- function(message, type = c("message", "warning", "error"),
                       duration = stk_notify_duration(type), id = NULL, ...) {
  type <- match.arg(type)
  shiny::showNotification(message, type = type, duration = duration, id = id, ...)
}

stk_notify_duration <- function(type) {
  switch(type, message = 5, warning = 6, error = NULL)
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
