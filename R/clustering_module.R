#' Clustering Module - UI
#'
#' Shiny module UI for k-means / hierarchical / Gaussian mixture (GMM) clustering
#' and elbow analysis of the imported data.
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
        stk_box(
          title = "Step 1: Select Variables",
          width = NULL,
          shiny::helpText("Load data in 'Data Import' first. Only numeric columns are offered."),
          shiny::selectInput(ns("x_col"), "X variable:", choices = NULL),
          shiny::selectInput(ns("y_col"), "Y variable:", choices = NULL),
          shiny::checkboxInput(ns("scale"), "Standardise variables before clustering", value = TRUE)
        ),

        stk_box(
          title = "Step 2: Clustering Method",
          width = NULL,
          collapsible = TRUE,
          shiny::selectInput(
            ns("method"),
            "Method:",
            choices = c(
              "k-means" = "kmeans",
              "Hierarchical" = "hierarchical",
              "Distance threshold (hierarchical)" = "distance_threshold",
              "Gaussian mixture (GMM, BIC selection)" = "gmm"
            ),
            selected = "kmeans"
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] != 'distance_threshold' && input['%s'] != 'gmm'",
                                ns("method"), ns("method")),
            shiny::numericInput(ns("k"), "Number of clusters (k):", value = 3, min = 2, max = 50, step = 1)
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'distance_threshold'", ns("method")),
            shiny::numericInput(ns("distance_threshold"), "Distance threshold:", value = 1, min = 0, step = 0.1)
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'gmm'", ns("method")),
            shiny::selectInput(ns("gmm_vars"), "Variables for GMM (at least 2):",
                               choices = NULL, multiple = TRUE),
            shiny::numericInput(ns("gmm_max_g"), "Maximum components to test (BIC):",
                                value = 30, min = 1, max = 100, step = 1)
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] != 'gmm'", ns("method")),
            shiny::checkboxInput(ns("show_hulls"), "Show convex hulls", value = TRUE),
            shiny::checkboxInput(ns("show_centers"), "Show cluster centres", value = TRUE),
            shiny::checkboxInput(ns("show_ellipses"), "Show confidence ellipses", value = FALSE)
          ),
          shiny::textInput(ns("title"), "Plot title:", value = "")
        ),

        stk_box(
          title = "Step 3: Run Clustering",
          status = "success",
          width = NULL,
          stk_action_button(
            ns("run_clustering"),
            "Run Clustering",
            icon = shiny::icon("object-group"),
            role = "primary",
            block = TRUE
          ),
          shiny::br(),
          stk_download_button(ns("download_plot"), "Download Plot (PNG)", block = TRUE),
          shiny::br(),
          stk_download_button(ns("download_assignments"), "Download Assignments (CSV)", block = TRUE),
          shiny::br(),
          stk_download_button(ns("download_gmm_results"), "Download GMM Results (XLSX)", block = TRUE),
          shiny::br(),
          stk_download_button(ns("download_gmm_summary"), "Download GMM Summary (CSV)", block = TRUE),
          shiny::br(),
          stk_download_button(ns("download_gmm_model"), "Download GMM Model (RDS)", block = TRUE),
          shiny::br(),
          stk_download_button(ns("download_gmm_plots"), "Download GMM Plots (PDF)", block = TRUE)
        ),

        stk_box(
          title = "Elbow Analysis (optional)",
          status = "info",
          width = NULL,
          collapsible = TRUE,
          collapsed = TRUE,
          shiny::numericInput(ns("max_k"), "Maximum k to test:", value = 10, min = 3, max = 30, step = 1),
          stk_action_button(ns("run_elbow"), "Compute Elbow Plot", icon = shiny::icon("chart-line"),
                                        role = "primary", block = TRUE)
        )
      ),

      shiny::column(
        width = 8,
        stk_box(
          title = "Cluster Plot",
          width = NULL,
          shiny::plotOutput(ns("cluster_plot"), height = "550px"),
          shiny::verbatimTextOutput(ns("cluster_summary"))
        ),
        stk_box(
          title = "Elbow / Silhouette Plot",
          status = "info",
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
      shiny::updateSelectInput(session, "gmm_vars", choices = cols, selected = character(0))
    })

    # Complete rows only, so cluster assignments align with the data
    clean_subset <- function() {
      df <- data_reactive()
      shiny::req(df, input$x_col, input$y_col)
      if (identical(input$x_col, input$y_col)) {
        stk_notify("Choose two different variables.", type = "warning")
        return(NULL)
      }
      df <- df[stats::complete.cases(df[c(input$x_col, input$y_col)]), , drop = FALSE]
      if (nrow(df) < 3) {
        stk_notify("At least 3 complete rows are needed.", type = "error")
        return(NULL)
      }
      df
    }

    # GMM uses the selected variables (not just X/Y) and keeps complete rows
    # across those variables plus the X/Y plotting variables.
    run_gmm_clustering <- function() {
      vars <- input$gmm_vars
      if (length(vars) < 2) {
        stk_notify("Select at least two variables for GMM.", type = "warning")
        return()
      }
      df_all <- data_reactive()
      shiny::req(df_all, input$x_col, input$y_col)
      df <- df_all[stats::complete.cases(df_all[unique(c(vars, input$x_col, input$y_col))]), , drop = FALSE]
      if (nrow(df) < 3) {
        stk_notify("At least 3 complete rows are needed.", type = "error")
        return()
      }

      shiny::withProgress(message = "Fitting GMM (BIC model selection)...", value = 0.5, {
        tryCatch({
          analysis <- gmm_analysis(
            df, vars, max_g = input$gmm_max_g, scale = isTRUE(input$scale)
          )
          analysis$summary$n_excluded <- nrow(df_all) - nrow(df)
          res <- list(
            plot = gmm_cluster_plot(analysis, input$x_col, input$y_col),
            clusters = analysis$clusters
          )
          cluster_result(list(result = res, data = analysis$data, gmm = analysis))
        }, error = function(e) {
          cluster_result(NULL)
          stk_notify(paste("GMM clustering failed:", e$message), type = "error")
        })
      })
    }

    shiny::observeEvent(input$run_clustering, {
      if (identical(input$method, "gmm")) {
        run_gmm_clustering()
        return()
      }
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
          stk_notify(paste("Clustering failed:", e$message), type = "error")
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
          stk_notify(paste("Elbow analysis failed:", e$message), type = "error")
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
      lines <- paste0(
        "Clusters: ", length(counts), "\n",
        "Specimens per cluster: ",
        paste(names(counts), counts, sep = " = ", collapse = ", ")
      )
      if (!is.null(cr$gmm)) {
        s <- cr$gmm$summary
        lines <- paste0(
          lines, "\n",
          "GMM model: ", s$model, " with ", s$components, " components (BIC = ",
          round(s$BIC, 1), ")\n",
          "Mean uncertainty: ", round(mean(cr$gmm$uncertainty), 3)
        )
      }
      lines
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

    output$download_gmm_results <- shiny::downloadHandler(
      filename = function() paste0("gmm_results_", Sys.Date(), ".xlsx"),
      content = function(file) {
        gmm <- cluster_result()$gmm
        shiny::req(gmm)
        out <- gmm$data
        out$gmm_cluster <- gmm$clusters
        out$gmm_certainty <- gmm$certainty
        out$gmm_uncertainty <- gmm$uncertainty
        openxlsx::write.xlsx(
          list(results = out, cluster_summary = gmm$cluster_summary), file
        )
      }
    )

    output$download_gmm_summary <- shiny::downloadHandler(
      filename = function() paste0("gmm_summary_", Sys.Date(), ".csv"),
      content = function(file) {
        gmm <- cluster_result()$gmm
        shiny::req(gmm)
        utils::write.csv(gmm$summary, file, row.names = FALSE)
      }
    )

    output$download_gmm_model <- shiny::downloadHandler(
      filename = function() paste0("gmm_fit_", Sys.Date(), ".rds"),
      content = function(file) {
        gmm <- cluster_result()$gmm
        shiny::req(gmm)
        saveRDS(gmm$fit, file)
      }
    )

    output$download_gmm_plots <- shiny::downloadHandler(
      filename = function() paste0("gmm_plots_", Sys.Date(), ".pdf"),
      content = function(file) {
        gmm <- cluster_result()$gmm
        shiny::req(gmm)
        gmm_write_pdf(gmm, file)
      }
    )

    list(result = shiny::reactive(cluster_result()))
  })
}
