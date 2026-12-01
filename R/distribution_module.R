#' Distribution Plot Module - UI
#'
#' Boxplot, violin and histogram/density plots of one or more numeric columns,
#' optionally split and coloured by a grouping column. Lives in the
#' Visualization section of the app.
#'
#' @param id Module namespace ID
#'
#' @return Shiny UI elements
#'
#' @export
distribution_ui <- function(id) {
  ns <- NS(id)

  tagList(
    fluidRow(
      column(
        width = 12,
        box(
          title = "Distribution Plot", status = "primary", solidHeader = TRUE,
          width = 12, collapsible = TRUE, collapsed = FALSE,
          .explorer_panel(
            controls = tagList(
              uiOutput(ns("dp_y_ui")),
              helpText("The numeric variable whose distribution you want to visualise."),
              uiOutput(ns("dp_group_ui")),
              helpText("Optional: split the distribution by a categorical column (e.g. species, stage)."),
              uiOutput(ns("dp_groupvals_ui")),
              helpText("Deselect levels to exclude them from the plot."),
              uiOutput(ns("dp_order_ui")),
              helpText("Drag levels to change their left-to-right order on the plot axis."),
              selectInput(ns("dp_type"), "Plot type",
                choices = c("Boxplot" = "boxplot", "Violin" = "violin",
                            "Histogram / Density" = "histogram"),
                selected = "boxplot"),
              helpText("Boxplot: shows median, IQR (box), and whiskers (+/-1.5xIQR).\nViolin: like a boxplot but shows the full density shape.\nHistogram: shows how many specimens fall in each value range."),
              # Multi-column note for boxplot/violin
              conditionalPanel(
                condition = paste0("input['", ns("dp_type"), "'] != 'histogram'"),
                helpText("Select one or more numeric columns. When multiple are chosen they appear\nside-by-side in one plot with your group variable as fill colour.")
              ),
              # Boxplot options
              conditionalPanel(
                condition = paste0("input['", ns("dp_type"), "'] == 'boxplot'"),
                checkboxInput(ns("bp_notch"),   "Notched",          value = FALSE),
                helpText("Notches show a 95% CI around the median. Non-overlapping notches\nsuggest medians differ significantly."),
                checkboxInput(ns("bp_jitter"),  "Overlay jitter",   value = TRUE),
                helpText("Adds individual data points with random horizontal scatter so\nyou can see the actual sample size and distribution."),
                checkboxInput(ns("bp_outliers"),"Show outliers",    value = TRUE),
                helpText("Outliers are points > 1.5xIQR beyond the box hinges. Hiding them\ncan reduce visual clutter without losing the box shape.")
              ),
              # Violin options
              conditionalPanel(
                condition = paste0("input['", ns("dp_type"), "'] == 'violin'"),
                checkboxInput(ns("vio_box"),    "Overlay boxplot",  value = TRUE),
                helpText("Draws a thin boxplot inside the violin to show median and IQR\nalongside the density shape."),
                checkboxInput(ns("vio_jitter"), "Overlay jitter",   value = FALSE),
                helpText("Adds raw data points. Useful for small samples to show every specimen.")
              ),
              # Histogram options
              conditionalPanel(
                condition = paste0("input['", ns("dp_type"), "'] == 'histogram'"),
                numericInput(ns("hist_bins"), "Bins", value = 30, min = 2, step = 1),
                helpText("Number of vertical bars. More bins -> finer detail but noisier.\nFewer bins -> smoother overview. Try 15-50 as a starting range."),
                checkboxInput(ns("hist_density"), "Overlay density curve", value = TRUE),
                helpText("Draws a smooth Kernel Density Estimate (KDE) on top of the histogram.\nThe curve shows the continuous shape of the distribution."),
                checkboxInput(ns("hist_normalize"), "Normalize to density", value = TRUE),
                helpText("Normalise Y to probability density so groups with very different\nsample sizes can be visually compared. Disable to show raw counts.")
              ),
              hr(),
              .appearance_controls(ns, prefix = "dp"),
              actionButton(ns("dp_run"), "Plot", class = "btn-success btn-block")
            ),
            output_widget = tagList(
              shinycssloaders::withSpinner(
                plotOutput(ns("dp_plot"), height = 430)
              ),
              tags$div(style = "margin-top: 6px;",
                downloadButton(ns("dp_dl_png"), "PNG", class = "btn-default btn-sm"),
                downloadButton(ns("dp_dl_pdf"), "PDF", class = "btn-default btn-sm"),
                downloadButton(ns("dp_dl_rds"), "RDS", class = "btn-default btn-sm")
              )
            )
          )
        )
      )
    )
  )
}

#' Distribution Plot Module - Server
#'
#' @param id Module namespace ID
#' @param data_reactive A reactive returning a data.frame (from Data Import)
#'
#' @return A list with `plot`, a reactive returning the current ggplot (or NULL).
#'
#' @export
distribution_server <- function(id, data_reactive) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    .num_cols <- reactive({
      df <- data_reactive(); req(df)
      names(df)[vapply(df, is.numeric, logical(1))]
    })

    .all_cols <- reactive({
      df <- data_reactive(); req(df)
      names(df)
    })

    .get_palette <- function(prefix, n) .explorer_palette(input, prefix, n)
    .apply_theme <- function(p, prefix) .explorer_apply_theme(input, p, prefix)
    .subset_df   <- .explorer_subset_df
    .plot_dl     <- function(plot_rv, prefix, ext) .explorer_plot_dl(input, plot_rv, prefix, ext)

    output$dp_y_ui <- renderUI({
      nc <- .num_cols()
      plt <- input$dp_type %||% "boxplot"
      if (plt == "histogram") {
        selectInput(ns("dp_y"), "Y column (values)", choices = nc)
      } else {
        selectizeInput(ns("dp_y"), "Y column(s)", choices = nc,
                       selected = head(nc, 1), multiple = TRUE,
                       options = list(plugins = list("remove_button"),
                                      placeholder = "Select one or more columns"))
      }
    })
    output$dp_group_ui <- renderUI({
      selectInput(ns("dp_group"), "Group column (optional)",
                  choices = c("(none)" = "", .all_cols()))
    })
    output$dp_groupvals_ui <- renderUI({
      df <- data_reactive(); req(df)
      gcol <- input$dp_group
      if (is.null(gcol) || !nzchar(gcol) || !gcol %in% names(df)) return(NULL)
      vals <- unique(as.character(df[[gcol]]))
      selectizeInput(ns("dp_groupvals"), "Include groups",
                     choices = vals, selected = vals, multiple = TRUE)
    })
    output$dp_order_ui <- renderUI({
      df <- data_reactive(); req(df)
      gcol <- input$dp_group
      if (is.null(gcol) || !nzchar(gcol) || !gcol %in% names(df)) return(NULL)
      gvals <- input$dp_groupvals
      if (is.null(gvals) || length(gvals) == 0) return(NULL)
      selectizeInput(ns("dp_order"), "Group order (drag to reorder)",
                     choices = gvals, selected = gvals, multiple = TRUE,
                     options = list(plugins = list("drag_drop", "remove_button"),
                                    placeholder = "Drag to reorder groups"))
    })

    dp_plot_rv <- reactiveVal(NULL)

    observeEvent(input$dp_run, {
      df <- tryCatch(data_reactive(), error = function(e) NULL)
      req(df, nrow(df) > 0)

      ycols <- input$dp_y
      req(length(ycols) > 0)
      # For histogram use only the first selected column
      ycol_hist <- ycols[1]
      gcol  <- input$dp_group
      gvals <- input$dp_groupvals
      df    <- .subset_df(df, gcol, gvals)
      has_g <- !is.null(gcol) && nzchar(gcol) && gcol %in% names(df)
      ord   <- input$dp_order
      if (has_g && !is.null(ord) && length(ord) > 0)
        df[[gcol]] <- factor(df[[gcol]], levels = ord)
      multi <- length(ycols) > 1 && input$dp_type != "histogram"
      alpha <- input$dp_alpha %||% 0.6
      pt_sz <- input$dp_pt_size %||% 2

      # For multi-PC: pivot to long format
      # Value col = ".value", PC name col = ".PC"
      if (multi) {
        valid_ycols <- ycols[ycols %in% names(df)]
        keep_cols <- unique(c(valid_ycols, if (has_g) gcol else NULL))
        df_long <- tidyr::pivot_longer(
          df[, keep_cols, drop = FALSE],
          cols = valid_ycols,
          names_to  = ".PC",
          values_to = ".value"
        )
        df_long$.PC <- factor(df_long$.PC, levels = valid_ycols)
        n_g  <- if (has_g) nlevels(factor(df_long[[gcol]])) else 1L
        cols <- .get_palette("dp", n_g)
      } else {
        ycol <- ycols[1]
        req(ycol %in% names(df))
        n_g  <- if (has_g) nlevels(df[[gcol]]) else 1L
        cols <- .get_palette("dp", n_g)
      }

      p <- tryCatch({
        switch(input$dp_type,

          boxplot = {
            if (multi) {
              # Single grouped plot: x=PC, fill=group, dodged within each PC
              if (has_g) {
                ae <- ggplot2::aes(x = .data[['.PC']], y = .data[['.value']],
                                   fill = .data[[gcol]])
                p <- ggplot2::ggplot(df_long, ae) +
                  ggplot2::geom_boxplot(
                    notch = isTRUE(input$bp_notch),
                    outlier.shape = if (isTRUE(input$bp_outliers)) 19 else NA,
                    alpha = alpha, position = ggplot2::position_dodge(0.8), width = 0.7
                  )
                if (isTRUE(input$bp_jitter))
                  p <- p + ggplot2::geom_jitter(
                    position = ggplot2::position_jitterdodge(jitter.width = 0.12, dodge.width = 0.8),
                    size = pt_sz, alpha = alpha * 0.6, show.legend = FALSE
                  )
                p <- p + ggplot2::scale_fill_manual(values = cols)
                p + ggplot2::labs(x = "Variable", y = "Value", fill = gcol)
              } else {
                # No group: just show distribution per PC
                ae <- ggplot2::aes(x = .data[['.PC']], y = .data[['.value']])
                p <- ggplot2::ggplot(df_long, ae) +
                  ggplot2::geom_boxplot(
                    notch = isTRUE(input$bp_notch),
                    outlier.shape = if (isTRUE(input$bp_outliers)) 19 else NA,
                    alpha = alpha, fill = cols[1]
                  )
                if (isTRUE(input$bp_jitter))
                  p <- p + ggplot2::geom_jitter(width = 0.15, size = pt_sz,
                                                alpha = alpha * 0.7, show.legend = FALSE)
                p + ggplot2::labs(x = "Variable", y = "Value")
              }
            } else {
              ae <- if (has_g)
                ggplot2::aes(x = .data[[gcol]], y = .data[[ycol]], fill = .data[[gcol]])
              else
                ggplot2::aes(x = "", y = .data[[ycol]])
              p <- ggplot2::ggplot(df, ae) +
                ggplot2::geom_boxplot(
                  notch = isTRUE(input$bp_notch),
                  outlier.shape = if (isTRUE(input$bp_outliers)) 19 else NA,
                  alpha = alpha, width = 0.55
                )
              if (isTRUE(input$bp_jitter))
                p <- p + ggplot2::geom_jitter(width = 0.15, size = pt_sz,
                                              alpha = alpha * 0.7, show.legend = FALSE)
              if (has_g) p <- p + ggplot2::scale_fill_manual(values = cols)
              p + ggplot2::labs(x = if (has_g) gcol else "", y = ycol, fill = gcol)
            }
          },

          violin = {
            if (multi) {
              if (has_g) {
                ae <- ggplot2::aes(x = .data[['.PC']], y = .data[['.value']],
                                   fill = .data[[gcol]])
                p <- ggplot2::ggplot(df_long, ae) +
                  ggplot2::geom_violin(alpha = alpha,
                                       position = ggplot2::position_dodge(0.8))
                if (isTRUE(input$vio_box))
                  p <- p + ggplot2::geom_boxplot(
                    width = 0.08, fill = "white", outlier.shape = NA,
                    position = ggplot2::position_dodge(0.8))
                if (isTRUE(input$vio_jitter))
                  p <- p + ggplot2::geom_jitter(
                    position = ggplot2::position_jitterdodge(jitter.width = 0.1, dodge.width = 0.8),
                    size = pt_sz, alpha = 0.5, show.legend = FALSE)
                p <- p + ggplot2::scale_fill_manual(values = cols)
                p + ggplot2::labs(x = "Variable", y = "Value", fill = gcol)
              } else {
                ae <- ggplot2::aes(x = .data[['.PC']], y = .data[['.value']])
                p <- ggplot2::ggplot(df_long, ae) +
                  ggplot2::geom_violin(alpha = alpha, fill = cols[1])
                if (isTRUE(input$vio_box))
                  p <- p + ggplot2::geom_boxplot(width = 0.08, fill = "white", outlier.shape = NA)
                if (isTRUE(input$vio_jitter))
                  p <- p + ggplot2::geom_jitter(width = 0.08, size = pt_sz, alpha = 0.5)
                p + ggplot2::labs(x = "Variable", y = "Value")
              }
            } else {
              ae <- if (has_g)
                ggplot2::aes(x = .data[[gcol]], y = .data[[ycol]], fill = .data[[gcol]])
              else
                ggplot2::aes(x = "", y = .data[[ycol]])
              p <- ggplot2::ggplot(df, ae) +
                ggplot2::geom_violin(alpha = alpha)
              if (isTRUE(input$vio_box))
                p <- p + ggplot2::geom_boxplot(width = 0.1, fill = "white",
                                               outlier.shape = NA)
              if (isTRUE(input$vio_jitter))
                p <- p + ggplot2::geom_jitter(width = 0.08, size = pt_sz, alpha = 0.5)
              if (has_g) p <- p + ggplot2::scale_fill_manual(values = cols)
              p + ggplot2::labs(x = if (has_g) gcol else "", y = ycol, fill = gcol)
            }
          },

          histogram = {
            ycol <- ycol_hist
            normalize <- isTRUE(input$hist_normalize)
            # Build aes explicitly - after_stat() must live inside aes(), not pre-stored
            if (has_g && normalize)
              ae <- ggplot2::aes(x = .data[[ycol]], y = ggplot2::after_stat(density),
                                 fill = .data[[gcol]])
            else if (has_g)
              ae <- ggplot2::aes(x = .data[[ycol]], y = ggplot2::after_stat(count),
                                 fill = .data[[gcol]])
            else if (normalize)
              ae <- ggplot2::aes(x = .data[[ycol]], y = ggplot2::after_stat(density))
            else
              ae <- ggplot2::aes(x = .data[[ycol]], y = ggplot2::after_stat(count))
            p <- ggplot2::ggplot(df, ae) +
              ggplot2::geom_histogram(bins = input$hist_bins %||% 30,
                                      alpha = alpha, position = "identity")
            if (isTRUE(input$hist_density)) {
              if (has_g) {
                p <- p + ggplot2::geom_density(
                  mapping = ggplot2::aes(x = .data[[ycol]], color = .data[[gcol]]),
                  data = df, fill = NA, linewidth = 0.9, inherit.aes = FALSE
                ) + ggplot2::scale_color_manual(values = cols)
              } else {
                p <- p + ggplot2::geom_density(
                  mapping = ggplot2::aes(x = .data[[ycol]]),
                  data = df, color = "black", fill = NA, linewidth = 0.9,
                  inherit.aes = FALSE
                )
              }
            }
            if (has_g) p <- p + ggplot2::scale_fill_manual(values = cols)
            p + ggplot2::labs(
              x = ycol,
              y = if (normalize) "Density" else "Count",
              fill = gcol, color = gcol,
              caption = if (normalize && has_g)
                "Normalized to density: groups with different N are directly comparable."
              else if (!normalize && has_g)
                "Raw counts: bars reflect actual specimen numbers per group."
              else NULL
            )
          }
        )
      }, error = function(e) {
        showNotification(paste("Plot error:", conditionMessage(e)), type = "error"); NULL
      })

      if (!is.null(p)) {
        p <- .apply_theme(p, "dp")
        dp_plot_rv(p)
      }
    })

    output$dp_plot <- renderPlot({ p <- dp_plot_rv(); req(p); print(p) })

    output$dp_dl_png <- .plot_dl(dp_plot_rv, "dp", "png")
    output$dp_dl_pdf <- .plot_dl(dp_plot_rv, "dp", "pdf")
    output$dp_dl_rds <- .plot_dl(dp_plot_rv, "dp", "rds")

    list(plot = reactive(dp_plot_rv()))
  })
}
