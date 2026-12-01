#' Clustering Module - UI
#'
#' Shiny module UI for k-means / hierarchical clustering and elbow analysis
#' of two numeric variables from the imported data.
#'
#' @param id Module namespace ID
#'
#' @return Shiny UI elements
#'
#' @export
clustering_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(
        width = 4,
        shinydashboard::box(
          title = "Step 1: Select Variables",
          status = "primary",
          solidHeader = TRUE,
          width = NULL,
          shiny::helpText("Load data in 'Data Import' first. Only numeric columns are offered."),
          shiny::selectInput(ns("x_col"), "X variable:", choices = NULL),
          shiny::selectInput(ns("y_col"), "Y variable:", choices = NULL),
          shiny::checkboxInput(ns("scale"), "Standardise variables before clustering", value = TRUE)
        ),

        shinydashboard::box(
          title = "Step 2: Clustering Method",
          status = "primary",
          solidHeader = TRUE,
          width = NULL,
          collapsible = TRUE,
          shiny::selectInput(
            ns("method"),
            "Method:",
            choices = c(
              "k-means" = "kmeans",
              "Hierarchical" = "hierarchical",
              "Distance threshold (hierarchical)" = "distance_threshold"
            ),
            selected = "kmeans"
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] != 'distance_threshold'", ns("method")),
            shiny::numericInput(ns("k"), "Number of clusters (k):", value = 3, min = 2, max = 50, step = 1)
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'distance_threshold'", ns("method")),
            shiny::numericInput(ns("distance_threshold"), "Distance threshold:", value = 1, min = 0, step = 0.1)
          ),
          shiny::checkboxInput(ns("show_hulls"), "Show convex hulls", value = TRUE),
          shiny::checkboxInput(ns("show_centers"), "Show cluster centres", value = TRUE),
          shiny::checkboxInput(ns("show_ellipses"), "Show confidence ellipses", value = FALSE),
          shiny::textInput(ns("title"), "Plot title:", value = "")
        ),

        shinydashboard::box(
          title = "Step 3: Run Clustering",
          status = "success",
          solidHeader = TRUE,
          width = NULL,
          shiny::actionButton(
            ns("run_clustering"),
            "Run Clustering",
            icon = shiny::icon("object-group"),
            class = "btn-success btn-lg btn-block"
          ),
          shiny::br(),
          shiny::downloadButton(ns("download_plot"), "Download Plot (PNG)", class = "btn-block"),
          shiny::br(),
          shiny::downloadButton(ns("download_assignments"), "Download Assignments (CSV)", class = "btn-block")
        ),

        shinydashboard::box(
          title = "Elbow Analysis (optional)",
          status = "info",
          solidHeader = TRUE,
          width = NULL,
          collapsible = TRUE,
          collapsed = TRUE,
          shiny::numericInput(ns("max_k"), "Maximum k to test:", value = 10, min = 3, max = 30, step = 1),
          shiny::actionButton(ns("run_elbow"), "Compute Elbow Plot", icon = shiny::icon("chart-line"),
                              class = "btn-info btn-block")
        )
      ),

      shiny::column(
        width = 8,
        shinydashboard::box(
          title = "Cluster Plot",
          status = "primary",
          solidHeader = TRUE,
          width = NULL,
          shiny::plotOutput(ns("cluster_plot"), height = "550px"),
          shiny::verbatimTextOutput(ns("cluster_summary"))
        ),
        shinydashboard::box(
          title = "Elbow / Silhouette Plot",
          status = "info",
          solidHeader = TRUE,
          width = NULL,
          collapsible = TRUE,
          collapsed = TRUE,
          shiny::plotOutput(ns("elbow_plot"), height = "450px"),
          shiny::verbatimTextOutput(ns("elbow_summary"))
        )
      )
    )
  )
}

#' Clustering Module - Server
#'
#' Server logic for the clustering module. Returns a list with a reactive
#' `result` that holds the latest [cluster_plot()] result (or NULL).
#'
#' @param id Module namespace ID
#' @param data_reactive Reactive returning a data frame (e.g. from data_import_server)
#'
#' @return A list with element `result`, a reactive returning the latest clustering result
#'
#' @export
clustering_server <- function(id, data_reactive) {
  shiny::moduleServer(id, function(input, output, session) {

    cluster_result <- shiny::reactiveVal(NULL)
    elbow_result <- shiny::reactiveVal(NULL)

    numeric_cols <- function(df) {
      names(df)[vapply(df, is.numeric, logical(1))]
    }

    shiny::observe({
      df <- data_reactive()
      shiny::req(df)
      cols <- numeric_cols(df)
      shiny::updateSelectInput(session, "x_col", choices = cols, selected = cols[1])
      shiny::updateSelectInput(session, "y_col", choices = cols,
                               selected = if (length(cols) >= 2) cols[2] else cols[1])
    })

    # Complete rows only, so cluster assignments align with the data
    clean_subset <- function() {
      df <- data_reactive()
      shiny::req(df, input$x_col, input$y_col)
      if (identical(input$x_col, input$y_col)) {
        shiny::showNotification("Choose two different variables.", type = "warning")
        return(NULL)
      }
      df <- df[stats::complete.cases(df[c(input$x_col, input$y_col)]), , drop = FALSE]
      if (nrow(df) < 3) {
        shiny::showNotification("At least 3 complete rows are needed.", type = "error")
        return(NULL)
      }
      df
    }

    shiny::observeEvent(input$run_clustering, {
      df <- clean_subset()
      if (is.null(df)) return()

      shiny::withProgress(message = "Clustering...", value = 0.5, {
        tryCatch({
          clustering <- list(
            method = input$method,
            scale = isTRUE(input$scale)
          )
          if (input$method == "distance_threshold") {
            clustering$distance_threshold <- input$distance_threshold
          } else {
            clustering$k <- input$k
          }

          res <- cluster_plot(
            data = df[c(input$x_col, input$y_col)],
            x_col = input$x_col,
            y_col = input$y_col,
            clustering = clustering,
            visualization = list(
              hulls = isTRUE(input$show_hulls),
              centers = isTRUE(input$show_centers),
              ellipses = isTRUE(input$show_ellipses)
            ),
            labels = list(title = input$title),
            verbose = FALSE
          )
          keep <- intersect(c("ID", input$x_col, input$y_col), names(df))
          cluster_result(list(result = res, data = df[keep]))
        }, error = function(e) {
          cluster_result(NULL)
          shiny::showNotification(paste("Clustering failed:", e$message), type = "error", duration = 10)
        })
      })
    })

    shiny::observeEvent(input$run_elbow, {
      df <- clean_subset()
      if (is.null(df)) return()

      shiny::withProgress(message = "Computing elbow analysis...", value = 0.5, {
        tryCatch({
          res <- elbow_plot(
            data = df[c(input$x_col, input$y_col)],
            x_col = input$x_col,
            y_col = input$y_col,
            clustering_options = list(
              min_k = 2,
              max_k = input$max_k,
              scale = isTRUE(input$scale)
            ),
            detection_methods = c("elbow", "silhouette"),
            verbose = FALSE
          )
          elbow_result(res)
        }, error = function(e) {
          elbow_result(NULL)
          shiny::showNotification(paste("Elbow analysis failed:", e$message), type = "error", duration = 10)
        })
      })
    })

    output$cluster_plot <- shiny::renderPlot({
      cr <- cluster_result()
      shiny::req(cr)
      print(cr$result$plot)
    })

    output$cluster_summary <- shiny::renderText({
      cr <- cluster_result()
      shiny::req(cr)
      counts <- table(cr$result$clusters)
      paste0(
        "Clusters: ", length(counts), "\n",
        "Specimens per cluster: ",
        paste(names(counts), counts, sep = " = ", collapse = ", ")
      )
    })

    output$elbow_plot <- shiny::renderPlot({
      er <- elbow_result()
      shiny::req(er)
      print(er$plot)
    })

    output$elbow_summary <- shiny::renderText({
      er <- elbow_result()
      shiny::req(er)
      paste0("Optimal k (", names(er$optimal_k), "): ", unlist(er$optimal_k), collapse = "\n")
    })

    output$download_plot <- shiny::downloadHandler(
      filename = function() paste0("clustering_plot_", Sys.Date(), ".png"),
      content = function(file) {
        cr <- cluster_result()
        shiny::req(cr)
        ggplot2::ggsave(file, plot = cr$result$plot, width = 8, height = 6, dpi = 300)
      }
    )

    output$download_assignments <- shiny::downloadHandler(
      filename = function() paste0("cluster_assignments_", Sys.Date(), ".csv"),
      content = function(file) {
        cr <- cluster_result()
        shiny::req(cr)
        out <- cr$data
        out$cluster <- cr$result$clusters
        utils::write.csv(out, file, row.names = FALSE)
      }
    )

    list(result = shiny::reactive(cluster_result()))
  })
}
