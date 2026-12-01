#' Sidebar control for the session start folder
#'
#' Lets the user pick one folder that every file or folder chooser in the app
#' opens in for the rest of the session. The choice is not saved between
#' sessions.
#'
#' @param id Module id, as passed to [start_folder_server()].
#'
#' @return A UI element for the sidebar.
#' @export
start_folder_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tags$label("Start folder"),
    shinyFiles::shinyDirButton(ns("choose"), label = "Set start folder",
                               title = "Select the start folder for file choosers"),
    shiny::actionButton(ns("clear"), "Clear"),
    shiny::textOutput(ns("current"))
  )
}

#' Server logic for the session start folder
#'
#' Stores the chosen folder in `session$userData` so all module sessions can
#' read it.
#'
#' @param id Module id, matching [start_folder_ui()].
#'
#' @return `NULL`, invisibly. Called for its side effects.
#' @export
start_folder_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    session$userData$stk_start_dir <- shiny::reactiveVal(NULL)

    shinyFiles::shinyDirChoose(input, id = "choose",
                               roots = stk_file_roots(session), session = session)

    shiny::observeEvent(input$choose, {
      sel <- try(shinyFiles::parseDirPath(stk_file_roots(session)(), input$choose),
                 silent = TRUE)
      if (!inherits(sel, "try-error") && length(sel) == 1 && dir.exists(sel)) {
        session$userData$stk_start_dir(sel)
      }
    })

    shiny::observeEvent(input$clear, session$userData$stk_start_dir(NULL))

    output$current <- shiny::renderText({
      start <- session$userData$stk_start_dir()
      if (is.null(start)) "No start folder set" else paste("Start:", start)
    })
  })
}

# Roots for shinyFiles choosers. Built on each call, so a start folder set
# after a chooser was created still applies. The start folder comes first,
# which makes the dialog open there.
#' @noRd
stk_file_roots <- function(session) {
  function() {
    volumes <- try(shinyFiles::getVolumes()(), silent = TRUE)
    if (inherits(volumes, "try-error") || is.null(volumes)) volumes <- c()
    roots <- c(volumes, Home = normalizePath("~"), `Working Dir` = normalizePath(getwd()))
    start_dir <- session$userData$stk_start_dir
    start <- if (is.null(start_dir)) NULL else shiny::isolate(start_dir())
    if (!is.null(start) && dir.exists(start)) {
      roots <- c(`Start folder` = start, roots)
    }
    roots
  }
}
