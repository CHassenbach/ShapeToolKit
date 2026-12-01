prompt_module <- function(installer) {
  function(input, output, session) {
    package_install_prompt_server(input, session, installer = installer)
  }
}

test_that("install prompt is offered once per section and only when packages are missing", {
  shown <- character()
  testthat::local_mocked_bindings(
    stk_section_packages = function() list(
      demo = "stkNoSuchPackageA", ready = character()
    ),
    showModal = function(ui, ...) shown <<- c(shown, "modal"),
    removeModal = function(...) invisible(NULL)
  )
  installed <- character()
  installer <- function(pkg, repos, quiet) installed <<- c(installed, pkg)
  shiny::testServer(prompt_module(installer), {
    session$setInputs(tabs = "ready")
    expect_length(shown, 0)
    session$setInputs(tabs = "demo")
    expect_length(shown, 1)
    session$setInputs(tabs = "ready")
    session$setInputs(tabs = "demo")
    expect_length(shown, 1)
    expect_length(installed, 0)
  })
})

test_that("packages are only installed after the user confirms", {
  testthat::local_mocked_bindings(
    stk_section_packages = function() list(demo = "stkNoSuchPackageB"),
    showModal = function(ui, ...) invisible(NULL),
    removeModal = function(...) invisible(NULL)
  )
  calls <- list()
  installer <- function(pkg, repos, quiet) {
    calls[[length(calls) + 1L]] <<- list(pkg = pkg, repos = repos, quiet = quiet)
  }
  shiny::testServer(prompt_module(installer), {
    session$setInputs(tabs = "demo")
    expect_length(calls, 0)
    session$setInputs(stk_install_packages = 1)
    expect_length(calls, 1)
    expect_equal(calls[[1]]$pkg, "stkNoSuchPackageB")
    expect_true(calls[[1]]$quiet)
    expect_false(identical(calls[[1]]$repos, "@CRAN@"))
  })
})
