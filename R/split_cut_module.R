#' Split / Cut Images Module
#'
#' UI and server logic for splitting images into parts with `split_image()` or
#' cutting images in half and keeping one side with `cut_image_right_half()`.
#' Both operations run over every image in a chosen folder.
#'
#' @param id Module id
#' @return The server returns a reactive containing the last result object
#'   (a `split_image_result` or `cut_image_result`), or `NULL`.
#' @name split_cut_module
NULL

#' @rdname split_cut_module
#' @export
split_cut_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(
        width = 12,
        box(
          title = "Split / Cut Images",
          status = "primary",
          solidHeader = TRUE,
          width = 12,

          p("Split each image into parts, or cut each image vertically and keep one half."),

          uiOutput(ns("folder_chooser_ui")),

          uiOutput(ns("output_dir_ui")),

          radioButtons(
            ns("mode"), "Operation",
            choices = c("Split into parts" = "split", "Cut and keep one side" = "cut"),
            selected = "split", inline = TRUE
          ),

          conditionalPanel(
            condition = sprintf("input['%s'] == 'split'", ns("mode")),
            h4("Split Options"),
            selectInput(
              ns("direction"), "Split direction",
              choices = c("Vertical (left / right parts)" = "vertical",
                          "Horizontal (top / bottom parts)" = "horizontal"),
              selected = "vertical"
            ),
            sliderInput(
              ns("split_position"), "Split position (relative to width or height)",
              min = 0.05, max = 0.95, value = 0.5, step = 0.01
            ),
            selectInput(
              ns("mirror_parts"), "Mirror parts",
              choices = c("None" = "none", "First part" = "first",
                          "Second part" = "second", "Both parts" = "both"),
              selected = "none"
            ),
            textInput(ns("suffix_first"), "Suffix for first part (blank = automatic)", value = ""),
            textInput(ns("suffix_second"), "Suffix for second part (blank = automatic)", value = "")
          ),

          conditionalPanel(
            condition = sprintf("input['%s'] == 'cut'", ns("mode")),
            h4("Cut Options"),
            selectInput(
              ns("side"), "Side to keep",
              choices = c("Right half" = "right", "Left half" = "left", "Both halves" = "both"),
              selected = "right"
            ),
            sliderInput(
              ns("offset_percent"), "Offset from centre (% of width)",
              min = 0, max = 50, value = 0, step = 1
            )
          ),

          h4("Output Options"),
          selectInput(
            ns("format"), "Output format",
            choices = c("Auto (same as input)" = "auto", "PNG" = "png",
                        "JPG" = "jpg", "TIFF" = "tiff"),
            selected = "auto"
          ),
          sliderInput(ns("quality"), "JPEG quality", min = 10, max = 100, value = 90, step = 1),
          checkboxInput(ns("overwrite"), "Overwrite existing outputs", value = FALSE),

          hr(),

          actionButton(ns("run"), "Run", class = "btn-success", icon = icon("scissors"))
        )
      )
    ),

    fluidRow(
      column(
        width = 12,
        box(
          title = "Processing Results",
          status = "info",
          solidHeader = TRUE,
          width = 12,
          collapsible = TRUE,
          collapsed = TRUE,

          verbatimTextOutput(ns("results_summary")),
          hr(),
          DT::dataTableOutput(ns("results_table"))
        )
      )
    )
  )
}

#' @rdname split_cut_module
#' @export
split_cut_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    shinyfiles_ready <- requireNamespace("shinyFiles", quietly = TRUE)
    rv <- reactiveValues(
      selected_folder = "",
      selected_output_dir = file.path(getwd(), "split_cut_images"),
      last_result = NULL
    )

    output$folder_chooser_ui <- renderUI({
      if (shinyfiles_ready) {
        tagList(
          shinyFiles::shinyDirButton(
            ns("folder_btn"), label = "Choose input folder",
            title = "Select a folder with images"
          ),
          br(), strong("Selected folder: "),
          textOutput(ns("folder_selected"), inline = TRUE)
        )
      } else {
        tagList(
          div(class = "text-warning", "Folder chooser not available. Enter a folder path manually."),
          textInput(ns("folder_path_fallback"), "Folder path with images", value = "")
        )
      }
    })

    output$output_dir_ui <- renderUI({
      if (shinyfiles_ready) {
        tagList(
          shinyFiles::shinyDirButton(
            ns("outdir_btn"), label = "Choose output directory",
            title = "Select output directory"
          ),
          br(), strong("Output directory: "),
          textOutput(ns("outdir_selected"), inline = TRUE)
        )
      } else {
        textInput(ns("output_dir_fallback"), "Output directory", value = rv$selected_output_dir)
      }
    })

    if (shinyfiles_ready) {
      roots <- stk_file_roots()
      shinyFiles::shinyDirChoose(input, id = "folder_btn", roots = roots, session = session)
      shinyFiles::shinyDirChoose(input, id = "outdir_btn", roots = roots, session = session)
    }

    observeEvent(input$folder_btn, {
      sel <- try(shinyFiles::parseDirPath(stk_file_roots(), input$folder_btn), silent = TRUE)
      if (!inherits(sel, "try-error") && length(sel) == 1) {
        rv$selected_folder <- as.character(sel)
      }
    })

    observeEvent(input$outdir_btn, {
      sel <- try(shinyFiles::parseDirPath(stk_file_roots(), input$outdir_btn), silent = TRUE)
      if (!inherits(sel, "try-error") && length(sel) == 1) {
        rv$selected_output_dir <- as.character(sel)
      }
    })

    output$folder_selected <- renderText({
      if (nzchar(rv$selected_folder)) rv$selected_folder else "(none)"
    })

    output$outdir_selected <- renderText({
      if (nzchar(rv$selected_output_dir)) rv$selected_output_dir else "(none)"
    })

    observeEvent(input$run, {
      folder_path <- if (shinyfiles_ready) rv$selected_folder else input$folder_path_fallback
      if (is.null(folder_path) || !nzchar(trimws(folder_path))) {
        showNotification("Please choose an input folder.", type = "warning")
        return()
      }

      if (!requireNamespace("magick", quietly = TRUE)) {
        showNotification(
          "Package 'magick' is required. Please install it: install.packages('magick')",
          type = "error", duration = 10
        )
        return()
      }

      folder_path <- normalizePath(folder_path, winslash = "/", mustWork = FALSE)
      if (!dir.exists(folder_path)) {
        showNotification(sprintf("Input folder does not exist: %s", folder_path), type = "error")
        return()
      }

      out_dir <- if (shinyfiles_ready) rv$selected_output_dir else input$output_dir_fallback
      if (is.null(out_dir) || !nzchar(trimws(out_dir))) {
        out_dir <- file.path(getwd(), "split_cut_images")
      }
      out_dir <- normalizePath(out_dir, winslash = "/", mustWork = FALSE)

      files <- list.files(
        folder_path,
        pattern = "\\.(png|jpg|jpeg|tif|tiff|bmp)$",
        full.names = TRUE, ignore.case = TRUE, recursive = FALSE
      )
      if (length(files) == 0) {
        showNotification(sprintf("No image files found in folder: %s", folder_path),
                         type = "warning", duration = 6)
        return()
      }

      withProgress(message = "Processing images...", value = 0.5, {
        result <- tryCatch(
          split_cut_run(
            input_paths = files,
            output_dir = out_dir,
            operation = input$mode,
            direction = input$direction,
            split_position = input$split_position,
            mirror_parts = input$mirror_parts,
            suffix_first = input$suffix_first,
            suffix_second = input$suffix_second,
            side = input$side,
            offset_percent = input$offset_percent,
            format = input$format,
            quality = input$quality,
            overwrite = isTRUE(input$overwrite)
          ),
          error = function(e) {
            showNotification(paste("Error during processing:", e$message), type = "error", duration = 10)
            NULL
          }
        )
      })

      if (!is.null(result)) {
        rv$last_result <- result
        showNotification(
          sprintf("Processing complete! Successfully processed %d/%d images.",
                  result$summary$successful_count, result$summary$total_files),
          type = if (result$summary$successful_count > 0) "message" else "warning",
          duration = 8
        )
      }
    })

    output$results_summary <- renderText({
      req(rv$last_result)
      paste(utils::capture.output(print(rv$last_result)), collapse = "\n")
    })

    output$results_table <- DT::renderDataTable({
      req(rv$last_result)
      rv$last_result$processed_files
    }, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))

    reactive(rv$last_result)
  })
}

# Runs split_image() or cut_image_right_half() from plain UI values. Blank
# suffixes fall back to the function defaults.
#' @noRd
split_cut_run <- function(input_paths, output_dir, operation,
                          direction = "vertical", split_position = 0.5,
                          mirror_parts = "none", suffix_first = "",
                          suffix_second = "", side = "right",
                          offset_percent = 0, format = "auto",
                          quality = 90, overwrite = FALSE) {
  processing_options <- list(format = format, quality = quality, overwrite = overwrite)

  if (identical(operation, "split")) {
    blank_to_null <- function(x) if (nzchar(trimws(x))) x else NULL
    split_image(
      input_paths = input_paths,
      output_dir = output_dir,
      split_options = list(
        direction = direction,
        split_position = split_position,
        mirror_parts = mirror_parts
      ),
      naming_options = list(
        suffix_first = blank_to_null(suffix_first),
        suffix_second = blank_to_null(suffix_second)
      ),
      processing_options = processing_options,
      verbose = FALSE
    )
  } else {
    cut_image_right_half(
      input_paths = input_paths,
      output_dir = output_dir,
      crop_options = list(side = side, offset_percent = offset_percent),
      processing_options = processing_options,
      verbose = FALSE
    )
  }
}
