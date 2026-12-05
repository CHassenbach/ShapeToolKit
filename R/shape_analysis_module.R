#' Shape Analysis Module
#'
#' UI and server for running shape_analysis() with all parameters.
#'
#' @details The foreground threshold controls which image pixels belong to the shape.
#'   Enable center-first manual fallback to import centered shapes automatically and
#'   request browser clicks only for background-centered images. Valid clicks are
#'   saved immediately, and a pending analysis resumes after all requested points.
#'   Blank or unreadable images are reported as failures rather than requesting a click.
#'   Run Shape Analysis checks foreground centers sequentially without performing the
#'   separate Shape Checks diagnostic routine; it pauses at the first required point.
#'   The random seed defaults to 42 and is reset on every analysis run.
#'   Saved foreground points are reused across runs. Clear saved foreground points
#'   to select new points on the next run; this also cancels pending clicks and
#'   clears the diagnostic report, but preserves completed results.
#'   Completed analyses include an overlay of all imported outlines, centered
#'   and optionally scaled to a common centroid size. Select an image to highlight
#'   its outline. This view uses imported coordinates, not Fourier reconstructions.
#'
#' @param id Module id
#' @export
shape_analysis_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(
        width = 12,
        stk_box(
          title = "Shape Analysis",
          collapsible = TRUE,

          # Input directory chooser
          uiOutput(ns("shape_dir_ui")),
          helpText("Folder must contain JPG/JPEG files (non-recursive)."),

          # Output directory chooser and file name
          uiOutput(ns("out_dir_ui")),
          textInput(ns("output_file"), "Output Excel file name", value = "shape_analysis.xlsx"),

          # Parameters
          checkboxInput(ns("norm"), "Normalize Fourier coefficients by first harmonic", value = TRUE),
          selectInput(ns("start_point"), "Start point for alignment", choices = c("up","left","down","right"), selected = "left"),
          numericInput(ns("num_pcs"), "Number of PCs to plot (1-50)", value = 10, min = 1, max = 50, step = 1),
          numericInput(ns("harmonics"), "Harmonics (NULL for auto)", value = NA, min = 1, max = 100, step = 1),
          numericInput(ns("harmonic_specimens"), "Specimens for automatic harmonic selection (empty = all)",
                       value = NA, min = 1, step = 1),
          helpText("Automatic harmonics are chosen from this many evenly spaced specimens to save time on large sets. Ignored when Harmonics is set."),
          numericInput(ns("threshold"), "Foreground threshold", value = 0.5, min = 0, max = 0.99, step = 0.05),
          helpText("Pixels at or below the threshold are foreground. Higher thresholds include lighter gray pixels."),
          numericInput(ns("seed"), "Random seed", value = 42, min = 0, max = 2147483647, step = 1),
          helpText("Use the same seed, images, and settings for reproducible numerical results. This controls automatic foreground searching, not manual image points."),
          checkboxInput(ns("manual_seed"), "Ask for a foreground point only when the image center is background", value = FALSE),
          conditionalPanel(
            condition = sprintf("input['%s']", ns("manual_seed")),
            helpText("Click Run Shape Analysis to start. Centered images are handled automatically; the run pauses at each image needing a point. Click inside the shape to save and continue. Check Shapes is a separate diagnostic action."),
            stk_action_button(ns("clear_seed_points"), "Clear Saved Foreground Points", role = "secondary"),
            helpText("Saved points are reused on later runs. To compare different points, clear them and click Run Shape Analysis again. Use a different output file name to keep both analyses. Foreground clicks guide outline extraction; Start point for alignment controls contour alignment."),
            uiOutput(ns("seed_file_ui")),
            plotOutput(ns("seed_image"), height = 450, click = ns("seed_image_click")),
            textOutput(ns("seed_status"))
          ),

          stk_action_button(ns("check_shapes"), "Check Shapes", role = "secondary", icon = icon("check")),
          stk_action_button(ns("run"), "Run Shape Analysis", role = "primary")
        ),
        stk_box(
          title = "Shape Checks",
          status = "info",
          collapsible = TRUE,
          textOutput(ns("check_summary")),
          checkboxInput(ns("failed_only"), "Show failures and images needing a point", value = TRUE),
          stk_download_button(ns("download_checks"), "Download Check Report"),
          DT::dataTableOutput(ns("check_table"))
        ),
        stk_box(
          title = "Results",
          status = "info",
          collapsible = TRUE,
          uiOutput(ns("run_meta")),
          br(),
          tags$h4("Imported outline overlay"),
          helpText("All imported outlines are centered for comparison, without rotating them. Select an image to highlight its outline in red and identify suspicious imports. These are the extracted outlines, not Fourier reconstructions."),
          checkboxInput(ns("outline_scale"), "Scale outlines to the same centroid size", value = TRUE),
          uiOutput(ns("outline_file_ui")),
          tags$div(
            class = "btn-group", role = "group",
            actionButton(ns("outline_prev"), "Previous", icon = icon("chevron-left")),
            actionButton(ns("outline_next"), "Next", icon = icon("chevron-right"))
          ),
          plotOutput(ns("outline_overlay"), height = 500),
          br(),
          plotOutput(ns("pc_plot"), height = 400),
          br(),
          tags$h4("PCA Summary"),
          tags$pre(style = "max-height: 320px; overflow-y: auto;", textOutput(ns("summary")))
        )
      )
    )
  )
}

# Index of the outline to highlight after stepping by `delta`; a missing
# current selection (NA) counts as "none" and steps to the first or last shape.
step_outline_index <- function(current, delta, n) {
  if (is.na(current)) current <- 0L
  min(max(current + delta, 1L), n)
}

#' Shape Analysis Module Server
#'
#' Server counterpart for the Shape Analysis Module.
#'
#' @param id Module id
#' @param store Optional per-session shared store (a `reactiveValues` object). When
#'   supplied, a successful run publishes its PCA model folder as `store$model_dir`.
#' @export
shape_analysis_server <- function(id, store = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # package availability
    shinyfiles_ready <- reactiveVal(FALSE)
    openxlsx_ready <- reactiveVal(FALSE)

    # Try to ensure dependencies
    observe({
      shinyfiles_ready(requireNamespace("shinyFiles", quietly = TRUE))
    })
    observe({
      openxlsx_ready(requireNamespace("openxlsx", quietly = TRUE))
    })

    # Input directory chooser
    output$shape_dir_ui <- renderUI({
      if (isTRUE(shinyfiles_ready())) {
        tagList(
          shinyFiles::shinyDirButton(ns("shape_dir_btn"), label = "Choose input folder", title = "Select a folder with JPG files"),
          br(), strong("Selected folder: "), textOutput(ns("shape_dir_selected"), inline = TRUE)
        )
      } else {
        textInput(ns("shape_dir_fallback"), "Input folder (JPG)", value = "")
      }
    })
    shape_dir <- reactiveVal("")
    selected_shape_dir <- reactive({
      if (isTRUE(shinyfiles_ready())) shape_dir() else input$shape_dir_fallback
    })
    seed_points <- reactiveVal(list())
    seed_requests <- reactiveVal(character(0))
    pending_action <- reactiveVal(NULL)
    run_files <- reactiveVal(character(0))
    run_index <- reactiveVal(1L)
    observeEvent(list(selected_shape_dir(), input$threshold, input$manual_seed,
                      input$norm, input$start_point, input$harmonics), {
      seed_points(list())
      seed_requests(character(0))
      pending_action(NULL)
      run_files(character(0))
      run_index(1L)
    }, ignoreInit = TRUE)
    observeEvent(input$clear_seed_points, {
      seed_points(list())
      seed_requests(character(0))
      pending_action(NULL)
      run_files(character(0))
      run_index(1L)
      shape_checks(NULL)
      stk_notify("Saved foreground points cleared. Click Run Shape Analysis to select new points.",
                 type = "message")
    }, ignoreInit = TRUE)

    output$seed_file_ui <- renderUI({
      req(isTRUE(input$manual_seed))
      files <- seed_requests()
      req(length(files) > 0L)
      selectInput(
        ns("seed_file"), "Image to select",
        choices = stats::setNames(files, basename(files)),
        selected = if (length(files)) files[[1L]] else character(0)
      )
    })
    observeEvent(input$seed_image_click, {
      req(isTRUE(input$manual_seed), input$seed_file)
      req(input$seed_file %in% seed_requests())
      click <- input$seed_image_click
      if (!is.list(click) || !is.numeric(click$x) || length(click$x) != 1L ||
          !is.numeric(click$y) || length(click$y) != 1L ||
          !is.finite(click$x) || !is.finite(click$y)) {
        stk_notify("Could not read the image click coordinates. Please click inside the shape again.",
                   type = "warning")
        return(invisible(NULL))
      }
      pixels <- jpeg::readJPEG(input$seed_file)
      if (length(dim(pixels)) == 3L) {
        pixels <- (pixels[, , 1L] + pixels[, , 2L] + pixels[, , 3L]) / 3
      }
      row <- as.integer(round(nrow(pixels) + 1 - click$y))
      column <- as.integer(round(click$x))
      if (row < 1L || row > nrow(pixels) ||
          column < 1L || column > ncol(pixels)) {
        stk_notify("The click was outside the image. Please click inside the shape.",
                   type = "warning")
        return(invisible(NULL))
      }
      if (!is.finite(pixels[row, column]) || pixels[row, column] > input$threshold) {
        stk_notify(paste0("The selected pixel is not foreground at the import threshold (",
                          input$threshold, ")."),
                   type = "warning")
        return(invisible(NULL))
      }

      selected_file <- input$seed_file
      points <- seed_points()
      points[[basename(selected_file)]] <- c(row, column)
      seed_points(points)

      action <- pending_action()
      if (identical(action, "run")) continue_run() else check_shapes()
    }, ignoreInit = TRUE)

    output$seed_image <- renderPlot({
      req(isTRUE(input$manual_seed), input$seed_file, file.exists(input$seed_file))
      req(input$seed_file %in% seed_requests())
      pixels <- jpeg::readJPEG(input$seed_file)
      if (length(dim(pixels)) == 3L) {
        pixels <- (pixels[, , 1L] + pixels[, , 2L] + pixels[, , 3L]) / 3
      }
      height <- nrow(pixels)
      width <- ncol(pixels)
      graphics::par(mar = rep(0.25, 4))
      graphics::plot(
        NA, xlim = c(0.5, width + 0.5), ylim = c(0.5, height + 0.5),
        asp = 1, axes = FALSE, xlab = "", ylab = "", frame.plot = FALSE
      )
      graphics::rasterImage(
        pixels, 0.5, 0.5, width + 0.5, height + 0.5,
        interpolate = FALSE
      )
      graphics::box()
    })
    output$seed_status <- renderText({
      selected_dir <- selected_shape_dir()
      files <- if (!is.null(selected_dir) && dir.exists(selected_dir)) {
        list.files(selected_dir, pattern = "\\.(jpg|jpeg)$", ignore.case = TRUE)
      } else {
        character(0)
      }
      sprintf(
        "%d image(s) have a saved point; %d still need a click.",
        length(intersect(names(seed_points()), files)), length(seed_requests())
      )
    })

    observeEvent(shinyfiles_ready(), ignoreInit = FALSE, handlerExpr = {
      if (!isTRUE(shinyfiles_ready())) return()
      shinyFiles::shinyDirChoose(input, id = "shape_dir_btn", roots = stk_file_roots(), session = session)
    })
    observeEvent(input$shape_dir_btn, {
      if (!isTRUE(shinyfiles_ready())) return()
      sel <- try(shinyFiles::parseDirPath(stk_file_roots(), input$shape_dir_btn), silent = TRUE)
      if (!inherits(sel, "try-error") && length(sel) == 1) shape_dir(as.character(sel))
    })
    output$shape_dir_selected <- renderText({
      sd <- shape_dir(); if (!is.null(sd) && nzchar(sd)) sd else "(none)"
    })

    # Output directory chooser
    output$out_dir_ui <- renderUI({
      if (isTRUE(shinyfiles_ready())) {
        tagList(
          shinyFiles::shinyDirButton(ns("out_dir_btn"), label = "Choose output folder", title = "Select output folder"),
          br(), strong("Output folder: "), textOutput(ns("out_dir_selected"), inline = TRUE)
        )
      } else {
        textInput(ns("out_dir_fallback"), "Output folder", value = getwd())
      }
    })
    out_dir <- reactiveVal(getwd())
    observeEvent(shinyfiles_ready(), ignoreInit = FALSE, handlerExpr = {
      if (!isTRUE(shinyfiles_ready())) return()
      shinyFiles::shinyDirChoose(input, id = "out_dir_btn", roots = stk_file_roots(), session = session)
    })
    observeEvent(input$out_dir_btn, {
      if (!isTRUE(shinyfiles_ready())) return()
      sel <- try(shinyFiles::parseDirPath(stk_file_roots(), input$out_dir_btn), silent = TRUE)
      if (!inherits(sel, "try-error") && length(sel) == 1) out_dir(as.character(sel))
    })
    output$out_dir_selected <- renderText({
      od <- out_dir(); if (!is.null(od) && nzchar(od)) od else "(none)"
    })

    # Run analysis
    results <- reactiveVal(NULL)
    shape_checks <- reactiveVal(NULL)

    continue_run <- function() {
      files <- run_files()
      index <- run_index()
      seed_requests(character(0))
      while (index <= length(files)) {
        path <- files[[index]]
        if (is.null(seed_points()[[basename(path)]])) {
          pixels <- tryCatch(
            .read_shape_foreground(path, input$threshold),
            error = function(error) {
              stk_notify(
                paste("Failed to import", basename(path), ":", conditionMessage(error)),
                type = "error"
              )
              NULL
            }
          )
          if (is.null(pixels)) {
            pending_action(NULL)
            return(invisible(NULL))
          }
          center <- round(dim(pixels) / 2)
          if (any(center < 1L) || pixels[center[1L], center[2L]] > input$threshold) {
            run_index(index)
            seed_requests(path)
            pending_action("run")
            return(invisible(NULL))
          }
        }
        index <- index + 1L
        run_index(index)
      }
      pending_action(NULL)
      run_analysis()
    }

    observeEvent(list(shape_dir(), input$shape_dir_fallback, input$norm,
                      input$start_point, input$harmonics, input$manual_seed,
                      input$threshold), {
      shape_checks(NULL)
    }, ignoreInit = TRUE)

    check_shapes <- function() {
      shape_checks(NULL)
      selected_dir <- if (isTRUE(shinyfiles_ready())) shape_dir() else input$shape_dir_fallback
      if (is.null(selected_dir) || !nzchar(selected_dir)) {
        stk_notify("Please choose an input folder.", type = "warning")
        return(invisible(NULL))
      }
      harm <- input$harmonics
      if (length(harm) == 0L || is.na(harm)) harm <- NULL
      report <- tryCatch({
        withProgress(message = "Checking shapes...", value = 0.1, {
          checked <- .check_shape_files(
            shape_dir = selected_dir,
            norm = isTRUE(input$norm),
            start_point = input$start_point,
            harmonics = harm,
            seed_points = if (isTRUE(input$manual_seed)) seed_points() else NULL,
            threshold = input$threshold,
            auto.notcentered = !isTRUE(input$manual_seed)
          )
          incProgress(0.9)
          checked
        })
      }, error = function(error) {
        stk_notify(paste("Shape check failed:", conditionMessage(error)),
                   type = "error")
        NULL
      })
      shape_checks(report)
      if (is.null(report)) return(invisible(NULL))
      requests <- report$input_path[report$status == "needs_point"]
      seed_requests(requests)
      if (length(requests) > 0L) {
        pending_action("check")
        stk_notify(paste(length(requests), "image(s) need a foreground point. Click inside the displayed shape."),
                   type = "warning")
      } else {
        pending_action(NULL)
      }
    }
    observeEvent(input$check_shapes, check_shapes())

    output$check_summary <- renderText({
      report <- shape_checks(); req(report)
      sprintf("%d files checked: %d passed, %d failed, %d need a point. PCA not checked.",
              nrow(report), sum(report$status == "passed"), sum(report$status == "failed"),
              sum(report$status == "needs_point"))
    })

    output$check_table <- DT::renderDataTable({
      report <- shape_checks(); req(report)
      if (isTRUE(input$failed_only)) report <- report[report$status != "passed", , drop = FALSE]
      display <- report[, c("file", "status", "stage", "error_message"), drop = FALSE]
      names(display) <- c("File", "Status", "Stage", "Reason")
      DT::datatable(display, rownames = FALSE,
                    options = list(pageLength = 10, scrollX = TRUE))
    })

    output$download_checks <- downloadHandler(
      filename = function() "shape_check_report.csv",
      content = function(file) {
        report <- shape_checks(); req(report)
        utils::write.csv(report, file, row.names = FALSE)
      }
    )

    # Run analysis with the selected normalization and seed settings.
    run_analysis <- function() {
      if (is.null(input$seed)) {
        stk_notify("Please enter a random seed (a whole number between 0 and 2147483647).",
                   type = "error")
        return(invisible(NULL))
      }
      # Validate inputs
      sd <- if (isTRUE(shinyfiles_ready())) shape_dir() else input$shape_dir_fallback
      if (is.null(sd) || !nzchar(sd)) {
        stk_notify("Please choose an input folder.", type = "warning"); return(invisible(NULL))
      }
      sd <- normalizePath(sd, winslash = "/", mustWork = FALSE)
      if (!dir.exists(sd)) { stk_notify("Input folder does not exist.", type = "error"); return(invisible(NULL)) }

      od <- if (isTRUE(shinyfiles_ready())) out_dir() else input$out_dir_fallback
      if (is.null(od) || !nzchar(od)) od <- getwd()
      od <- normalizePath(od, winslash = "/", mustWork = FALSE)
      if (!dir.exists(od)) {
        ok <- try(dir.create(od, recursive = TRUE, showWarnings = FALSE), silent = TRUE)
        if (inherits(ok, "try-error") || !dir.exists(od)) {
          stk_notify("Cannot create output folder.", type = "error"); return(invisible(NULL))
        }
      }

      of <- input$output_file
      if (is.null(of) || !nzchar(of)) of <- "shape_analysis.xlsx"
      if (!grepl("\\.(xlsx|xls)$", of, ignore.case = TRUE)) of <- paste0(of, ".xlsx")

      # Ensure packages
      if (!isTRUE(openxlsx_ready())) {
        stk_notify("Installing required packages...", type = "message")
      }
      if (!requireNamespace("openxlsx", quietly = TRUE)) {
        stk_notify("Package 'openxlsx' is required.", type = "error")
        return(invisible(NULL))
      }

      # Parse harmonics (NA => NULL)
      harm <- input$harmonics
      if (is.na(harm)) harm <- NULL
      harm_specimens <- input$harmonic_specimens
      if (length(harm_specimens) == 0L || is.na(harm_specimens)) harm_specimens <- NULL

      withProgress(message = "Running shape analysis...", value = 0, {
        incProgress(0.2, detail = "Processing shapes")
          res <- tryCatch({
          shape_analysis(
            shape_dir = sd,
            norm = isTRUE(input$norm),
            output_dir = od,
            output_file = of,
            num_pcs = as.integer(input$num_pcs),
            start_point = input$start_point,
            harmonics = if (is.null(harm)) NULL else as.integer(harm),
            harmonic_specimens = if (is.null(harm_specimens)) NULL else as.integer(harm_specimens),
            seed_points = if (isTRUE(input$manual_seed)) seed_points() else NULL,
            threshold = input$threshold,
            auto.notcentered = !isTRUE(input$manual_seed),
            seed = input$seed
          )
        }, error = function(e) {
          stk_notify(paste("Analysis failed:", conditionMessage(e)), type = "error")
          NULL
        })
        incProgress(0.8, detail = "Finalizing")
        results(res)
      })

      if (!is.null(results())) {
        stk_notify("Shape analysis completed.", type = "message")
        if (!is.null(store) && !is.null(res$reconstruction_files$rotation)) {
          store$model_dir <- dirname(res$reconstruction_files$rotation)
        }
      }
    }
    observeEvent(input$run, {
      if (!isTRUE(input$manual_seed)) {
        run_analysis()
      } else {
        selected_dir <- selected_shape_dir()
        if (is.null(selected_dir) || !nzchar(selected_dir) || !dir.exists(selected_dir)) {
          stk_notify("Please choose an existing input folder.", type = "warning")
          return(invisible(NULL))
        }
        files <- list.files(
          selected_dir, pattern = "\\.(jpg|jpeg)$",
          full.names = TRUE, ignore.case = TRUE
        )
        if (length(files) == 0L) {
          stk_notify("No JPG/JPEG files found in the selected folder.", type = "error")
          return(invisible(NULL))
        }
        run_files(files)
        run_index(1L)
        continue_run()
      }
    })

    # Outputs
    output$outline_file_ui <- renderUI({
      res <- results(); req(length(res$imported_outlines) > 0L)
      outlines <- res$imported_outlines
      labels <- names(outlines)
      if (is.null(labels)) labels <- paste("Shape", seq_along(outlines))
      selectInput(ns("outline_file"), "Highlight an imported shape",
                  choices = c("None (show all outlines)" = "",
                              stats::setNames(as.character(seq_along(outlines)), labels)),
                  selected = "")
    })

    step_outline_file <- function(delta) {
      n <- length(results()$imported_outlines)
      if (n == 0L) return()
      current <- suppressWarnings(as.integer(input$outline_file))
      target <- step_outline_index(current, delta, n)
      updateSelectInput(session, "outline_file", selected = as.character(target))
    }
    observeEvent(input$outline_next, step_outline_file(1L))
    observeEvent(input$outline_prev, step_outline_file(-1L))

    outline_coordinates <- reactive({
      res <- results(); req(length(res$imported_outlines) > 0L)
      lapply(res$imported_outlines, function(coords) {
        coords <- coo_center(coords)
        if (isTRUE(input$outline_scale)) coords <- coo_scale(coords)
        coords
      })
    })
    output$outline_overlay <- renderPlot({
      outlines <- outline_coordinates()
      coordinates <- do.call(rbind, outlines)
      graphics::plot(
        coordinates, type = "n", asp = 1, xlab = "X", ylab = "Y",
        main = sprintf("%d imported outlines", length(outlines))
      )
      for (coords in outlines) {
        graphics::lines(rbind(coords, coords[1L, , drop = FALSE]),
                        col = grDevices::adjustcolor("black", alpha.f = 0.25))
      }
      selected <- match(input$outline_file, as.character(seq_along(outlines)))
      if (length(selected) == 1L && !is.na(selected)) {
        coords <- outlines[[selected]]
        graphics::lines(rbind(coords, coords[1L, , drop = FALSE]),
                        col = "red", lwd = 2)
      }
    })

    output$run_meta <- renderUI({
      res <- results(); req(res)
      tags$div(
        tags$p(sprintf("Analyzed %d shapes.", res$metadata$n_shapes)),
        tags$p("Random seed: ", if (is.null(res$metadata$seed)) "Unseeded" else res$metadata$seed),
        tags$h5("Output Files:"),
        tags$ul(
          tags$li(tags$strong("PCA Scores: "), tags$code(basename(res$output_path))),
          tags$li(tags$strong("Summary: "), tags$code(basename(res$summary_txt_path))),
          tags$li(tags$strong("PC Plot: "), tags$code(basename(res$pc_plot_jpg_path))),
          if (!is.null(res$reconstruction_files))
            tags$li(tags$strong("Reconstruction Files: "),
                    tags$code(basename(res$reconstruction_files$rotation)))
        ),
        tags$p(tags$em("All files saved to: ", dirname(res$output_path)))
      )
    })

    output$summary <- renderText({
      res <- results(); req(res)
      res$summary
    })

    output$pc_plot <- renderPlot({
      res <- results(); req(res)
      # If stored plot exists and is plottable, print it; otherwise, attempt to re-generate
      if (!is.null(res$pc_contribution_plot)) {
        try({
          if (is.list(res$pc_contribution_plot) && !is.null(res$pc_contribution_plot$gg)) {
            print(res$pc_contribution_plot$gg)
          } else {
            print(res$pc_contribution_plot)
          }
        }, silent = TRUE)
      } else {
        max_pcs <- min(input$num_pcs, ncol(res$pca_results$x))
        pc_obj <- PCcontrib(res$pca_results, nax = 1:max_pcs, sd.r = c(-2,-1,0,1,2))
        if (is.list(pc_obj) && !is.null(pc_obj$gg)) {
          print(pc_obj$gg)
        }
      }
    })

    invisible(results)
  })
}
