#' Sidebar control for the session start folder
#'
#' Lets the user pick one folder that every file or folder chooser in the app
#' opens in. The choice is kept while the app runs and applies after the page
#' is reloaded.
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
    stk_action_button(ns("clear"), "Clear", role = "secondary"),
    shiny::textOutput(ns("current"))
  )
}

#' Server logic for the session start folder
#'
#' Stores the chosen folder for the running app. shinyFiles reads its roots
#' when a chooser is created, so the new folder applies after the page is
#' reloaded; the server shows a prompt to do so.
#'
#' @param id Module id, matching [start_folder_ui()].
#'
#' @return `NULL`, invisibly. Called for its side effects.
#' @export
start_folder_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    current <- shiny::reactiveVal(stk_start_dir())

    shinyFiles::shinyDirChoose(input, id = "choose", roots = stk_file_roots(),
                               session = session)

    set_start_dir <- function(dir) {
      stk_set_start_dir(dir)
      current(dir)
      shiny::showModal(stk_reload_modal())
    }

    shiny::observeEvent(input$choose, {
      sel <- try(shinyFiles::parseDirPath(stk_file_roots(), input$choose),
                 silent = TRUE)
      if (!inherits(sel, "try-error") && length(sel) == 1 && dir.exists(sel)) {
        set_start_dir(sel)
      }
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$clear, set_start_dir(NULL), ignoreInit = TRUE)

    output$current <- shiny::renderText({
      start <- current()
      if (is.null(start)) "No start folder set" else paste("Start:", start)
    })
  })
}

# Process-wide store, so the start folder survives a page reload.
.stk_state <- new.env(parent = emptyenv())

stk_start_dir <- function() .stk_state$start_dir

stk_set_start_dir <- function(dir) .stk_state$start_dir <- dir

stk_reload_modal <- function() {
  shiny::modalDialog(
    title = "Start folder changed",
    "Reload the page to apply the start folder to all file choosers.",
    footer = shiny::tagList(
      shiny::modalButton("Later"),
      shiny::tags$button(type = "button", class = "btn btn-primary",
                         onclick = "location.reload()", "Reload page")
    ),
    easyClose = TRUE
  )
}

# Named character vector of roots for shinyFiles choosers. shinyFiles needs a
# plain vector (it subsets it), so it is built when a chooser is created. The
# start folder comes first, which makes the dialog open there.
#' @noRd
stk_file_roots <- function() {
  volumes <- try(shinyFiles::getVolumes()(), silent = TRUE)
  if (inherits(volumes, "try-error") || is.null(volumes)) volumes <- c()
  roots <- c(volumes, Home = normalizePath("~"), `Working Dir` = normalizePath(getwd()))
  start <- stk_start_dir()
  if (!is.null(start) && dir.exists(start)) {
    roots <- c(`Start folder` = start, roots)
  }
  roots
}
