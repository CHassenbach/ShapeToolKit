# ShapeToolKit Embedded Shiny App (installed under inst/app)

# Note: This app composes the exported modules from the ShapeToolKit package.
# It is bundled into the installed package so users can launch it via
# ShapeToolKit::run_shape_app().

# Increase max upload file size (default 200MB) to support large RDS results.
# Optional override: set env var HAUGSHAPE_MAX_UPLOAD_MB (integer/float).
.haugshape_max_upload_mb <- suppressWarnings(as.numeric(Sys.getenv("HAUGSHAPE_MAX_UPLOAD_MB", "200")))
if (is.na(.haugshape_max_upload_mb) || .haugshape_max_upload_mb <= 0) .haugshape_max_upload_mb <- 200
options(shiny.maxRequestSize = .haugshape_max_upload_mb * 1024^2)

library(shiny)
library(shinydashboard)

ui <- dashboardPage(
  dashboardHeader(title = "ShapeToolKit"),
  dashboardSidebar(
    sidebarMenu(
      id = "tabs",
      menuItem("1. Image Processing", icon = icon("images"), startExpanded = TRUE,
        menuSubItem("Convert & Resize", tabName = "image_processing"),
        menuSubItem("Split / Cut Images", tabName = "split_cut"),
        menuSubItem("Complete Halved Shapes", tabName = "complete_shapes"),
        menuSubItem("Morph Shapes", tabName = "morph_shapes")
      ),
      menuItem("2. Shape Analysis", icon = icon("project-diagram"),
        menuSubItem("Run Analysis", tabName = "shape_analysis"),
        menuSubItem("Reconstruct Shapes", tabName = "shape_reconstruction"),
        menuSubItem("PC Contributions", tabName = "pc_contribution_plots")
      ),
      menuItem("3. Data", icon = icon("file-import"),
        menuSubItem("Data Import", tabName = "data_import")
      ),
      menuItem("4. Statistics", icon = icon("chart-column"),
        menuSubItem("Data Explorer", tabName = "data_explorer"),
        menuSubItem("Gap Analysis", tabName = "gap_detection"),
        menuSubItem("Morphospace Stability", tabName = "morphospace_stability"),
        menuSubItem("PCA Saturation", tabName = "pca_saturation"),
        menuSubItem("Clustering", tabName = "clustering")
      ),
      menuItem("5. Visualization", icon = icon("chart-line"),
        menuSubItem("Plotting", tabName = "plotting"),
        menuSubItem("Distributions", tabName = "distribution"),
        menuSubItem("Shape Panel", tabName = "shape_panel"),
        menuSubItem("Overview", tabName = "overview")
      ),
      tags$hr(),
      ShapeToolKit::start_folder_ui("start_folder")
    )
  ),
  dashboardBody(
    ShapeToolKit::stk_theme_head(),
    tabItems(
  tabItem(tabName = "image_processing", ShapeToolKit::image_processing_ui("img")),
  tabItem(tabName = "split_cut",        ShapeToolKit::split_cut_ui("sc")),
  tabItem(tabName = "complete_shapes",  ShapeToolKit::complete_shapes_ui("cs")),
  tabItem(tabName = "morph_shapes",     ShapeToolKit::morph_shapes_ui("ms")),
  tabItem(tabName = "shape_analysis",   ShapeToolKit::shape_analysis_ui("sa")),
  tabItem(tabName = "shape_reconstruction", ShapeToolKit::shape_reconstruction_ui("sr")),
  tabItem(tabName = "pc_contribution_plots", ShapeToolKit::pc_contribution_plots_ui("pcp")),
  tabItem(tabName = "data_import",      ShapeToolKit::data_import_ui("di")),
  tabItem(tabName = "plotting",         ShapeToolKit::plotting_ui("pl")),
  tabItem(tabName = "distribution",     ShapeToolKit::distribution_ui("dist")),
  tabItem(tabName = "gap_detection",    ShapeToolKit::gap_detection_ui("gd")),
  tabItem(tabName = "pca_saturation",   ShapeToolKit::pca_saturation_ui("pca_sat")),
  tabItem(tabName = "clustering",       ShapeToolKit::clustering_ui("clu")),
  tabItem(tabName = "morphospace_stability", ShapeToolKit::morphospace_stability_ui("msd")),
  tabItem(tabName = "overview",         ShapeToolKit::overview_ui("ov")),
  tabItem(tabName = "shape_panel",      ShapeToolKit::shape_panel_ui("sp")),
  tabItem(tabName = "data_explorer",    ShapeToolKit::data_explorer_ui("de"))
    )
  )
)

server <- function(input, output, session) {
  # Per-session store shared between tabs (Shape Analysis publishes, others consume)
  model_store <- shiny::reactiveValues(model_dir = NULL)

  # Initialize modules
  ShapeToolKit::image_processing_server("img")
  ShapeToolKit::split_cut_server("sc")
  ShapeToolKit::complete_shapes_server("cs")
  ShapeToolKit::morph_shapes_server("ms")
  ShapeToolKit::shape_analysis_server("sa", store = model_store)
  ShapeToolKit::shape_reconstruction_server("sr", store = model_store)
  ShapeToolKit::pc_contribution_plots_server("pcp", store = model_store)

  # Data Import provides data for plotting
  imported <- ShapeToolKit::data_import_server("di")  # list with $data reactive
  ShapeToolKit::plotting_server("pl", data_reactive = imported$data, store = model_store)
  ShapeToolKit::distribution_server("dist", data_reactive = imported$data)
  ShapeToolKit::gap_detection_server("gd", pca_data = imported$data)
  ShapeToolKit::pca_saturation_server("pca_sat")
  ShapeToolKit::clustering_server("clu", data_reactive = imported$data)
  ShapeToolKit::morphospace_stability_server("msd")
  ShapeToolKit::overview_server("ov", data_reactive = imported$data)
  ShapeToolKit::shape_panel_server("sp", data_reactive = imported$data)
  ShapeToolKit::data_explorer_server("de", data_reactive = imported$data)
  ShapeToolKit::start_folder_server("start_folder")
  ShapeToolKit::package_install_prompt_server(input, session)
}

shinyApp(ui, server)
