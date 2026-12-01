#' Offer to install optional packages when an app section is opened
#'
#' Shows a dialog the first time the user opens an app section whose optional
#' packages are missing. Packages are only installed from CRAN after the user
#' confirms. Once installation finishes, the dialog offers to reload the page,
#' because the modules check package availability when the session starts.
#'
#' @param input Shiny `input` object of the app session. Must contain `tabs`,
#'   the id of the sidebar menu.
#' @param session Shiny session object.
#' @param installer Function that installs one package, called as
#'   `installer(pkg, repos = repos, quiet = TRUE)`.
#'
#' @return `NULL`, invisibly. Called for its side effects.
#' @export
package_install_prompt_server <- function(input, session,
                                          installer = utils::install.packages) {
  offered <- reactiveVal(character())
  pending <- reactiveVal(character())

  observeEvent(input$tabs, {
    section <- input$tabs
    if (section %in% offered()) return()
    offered(c(offered(), section))

    missing <- stk_missing_packages(stk_section_packages()[[section]])
    if (length(missing) == 0) return()
    pending(missing)

    showModal(modalDialog(
      title = "Optional packages needed",
      p("This section uses packages that are not installed:"),
      tags$ul(lapply(missing, tags$li)),
      p("Install them now from CRAN? Nothing is installed unless you confirm."),
      footer = tagList(
        modalButton("Not now"),
        stk_action_button("stk_install_packages", "Install", role = "primary")
      ),
      easyClose = TRUE
    ))
  }, ignoreNULL = TRUE)

  observeEvent(input$stk_install_packages, {
    pkgs <- pending()
    removeModal()
    failed <- withProgress(message = "Installing packages", value = 0.5, {
      stk_install_packages(pkgs, installer = installer)
    })

    message_text <- if (length(failed) == 0) {
      "Packages installed. Reload the page to activate the features."
    } else {
      paste0(
        "Could not install: ", paste(failed, collapse = ", "),
        ". Install them manually with install.packages(), then reload the page."
      )
    }
    showModal(modalDialog(
      title = "Package installation",
      p(message_text),
      footer = tagList(
        tags$button(type = "button", class = "btn btn-default",
                    `data-dismiss` = "modal", "Close"),
        tags$button(type = "button", class = "btn btn-primary",
                    onclick = "location.reload()", "Reload page")
      ),
      easyClose = TRUE
    ))
  }, ignoreInit = TRUE)

  invisible(NULL)
}

# Optional packages used by each sidebar section of the app.
#' @noRd
stk_section_packages <- function() {
  list(
    image_processing = c("shinyFiles", "magick"),
    split_cut = c("shinyFiles", "magick"),
    complete_shapes = c("shinyFiles", "magick"),
    morph_shapes = c("shinyFiles", "magick", "imager"),
    shape_analysis = c("shinyFiles", "openxlsx"),
    shape_reconstruction = c("shinyFiles", "readxl", "readODS"),
    pc_contribution_plots = "shinyFiles",
    data_import = c("shinyFiles", "openxlsx", "readODS"),
    plotting = c("colourpicker", "shinyFiles"),
    gap_detection = c("shinyFiles", "readxl"),
    pca_saturation = "openxlsx",
    morphospace_stability = "shinyFiles",
    overview = "shinyFiles",
    shape_panel = "colourpicker"
  )
}

#' @noRd
stk_missing_packages <- function(pkgs) {
  if (length(pkgs) == 0) return(character())
  pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
}

# Returns the packages that could not be installed or loaded afterwards.
#' @noRd
stk_install_packages <- function(pkgs, installer = utils::install.packages) {
  repos <- getOption("repos")[["CRAN"]]
  if (is.null(repos) || identical(repos, "@CRAN@")) {
    repos <- "https://cran.r-project.org"
  }
  failed <- character()
  for (pkg in pkgs) {
    ok <- tryCatch({
      suppressWarnings(installer(pkg, repos = repos, quiet = TRUE))
      requireNamespace(pkg, quietly = TRUE)
    }, error = function(e) FALSE)
    if (!isTRUE(ok)) failed <- c(failed, pkg)
  }
  failed
}
