make_explorer_data <- function() {
  set.seed(2)
  data.frame(
    PC1 = stats::rnorm(20),
    PC2 = stats::rnorm(20),
    PC3 = stats::rnorm(20),
    grp = rep(c("A", "B"), each = 10)
  )
}

test_that("data explorer scatter run reports the regression for the chosen formula", {
  data <- make_explorer_data()
  shiny::testServer(data_explorer_server, args = list(data_reactive = shiny::reactive(data)), {
    session$setInputs(sc_x = "PC1", sc_y = "PC2", sc_group = "", sc_formula = "PC2 ~ PC1",
                      sc_run = 1)
    txt <- output$sc_regression_txt
    expect_match(txt, "Formula: PC2 ~ PC1", fixed = TRUE)
    expect_match(txt, "R\u00b2:", fixed = TRUE)
  })
})

test_that("data explorer scatter reports an lm error for a formula naming a missing column", {
  data <- make_explorer_data()
  shiny::testServer(data_explorer_server, args = list(data_reactive = shiny::reactive(data)), {
    session$setInputs(sc_x = "PC1", sc_y = "PC2", sc_group = "", sc_formula = "PC2 ~ nope",
                      sc_run = 1)
    expect_match(output$sc_regression_txt, "^lm error:")
  })
})

test_that("data explorer correlation run builds a table for the selected columns", {
  data <- make_explorer_data()
  shiny::testServer(data_explorer_server, args = list(data_reactive = shiny::reactive(data)), {
    session$setInputs(cor_cols = c("PC1", "PC2", "PC3"), cor_method = "pearson",
                      cor_pvals = FALSE, cor_group = "", cor_run = 1)
    expect_false(is.null(output$cor_table))
  })
})

test_that("data explorer correlation needs at least two columns", {
  data <- make_explorer_data()
  shiny::testServer(data_explorer_server, args = list(data_reactive = shiny::reactive(data)), {
    session$setInputs(cor_cols = "PC1", cor_method = "pearson",
                      cor_pvals = FALSE, cor_group = "", cor_run = 1)
    expect_error(output$cor_table, class = "shiny.silent.error")
  })
})
