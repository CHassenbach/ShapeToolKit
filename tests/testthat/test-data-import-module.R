make_data_import_csv <- function(dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, "specimens.csv")
  utils::write.csv(data.frame(id = c("a", "b", "c", "d"), size = c(1, 2, 3, 4)),
                   path, row.names = FALSE)
  data.frame(name = "specimens.csv", size = file.size(path), type = "text/csv",
             datapath = path, stringsAsFactors = FALSE)
}

test_that("data import server returns the rows of an uploaded CSV", {
  upload <- make_data_import_csv(tempfile("data_import_"))

  shiny::testServer(data_import_server, {
    session$setInputs(file = upload)
    df <- session$returned$data()
    expect_equal(nrow(df), 4)
    expect_equal(names(df), c("id", "size"))
  })
})

test_that("data import filter keeps matching rows and reset restores them", {
  upload <- make_data_import_csv(tempfile("data_import_"))

  shiny::testServer(data_import_server, {
    session$setInputs(file = upload)
    session$setInputs(filter_col = "size", filter_op = "gt", filter_value = "2",
                      filter_add = 1)
    session$setInputs(filter_apply = 1)
    expect_equal(session$returned$data()$id, c("c", "d"))

    session$setInputs(filter_reset = 1)
    expect_equal(nrow(session$returned$data()), 4)
  })
})
