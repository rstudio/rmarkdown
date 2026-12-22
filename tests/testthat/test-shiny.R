test_that("file.path.ci returns correctly no matter the case", {
  tmp_dir <- withr::local_tempdir()
  expect_equal(file.path.ci(tmp_dir, "global.R"), file.path(tmp_dir, "global.R"))

  withr::local_dir(tmp_dir)
  expect_equal_file <- function(file, tmp_dir, default = file) {
    withr::local_file(file); xfun::write_utf8("#dummy", file)
    expect_equal(file.path.ci(!!tmp_dir, "global.R"), file.path(!!tmp_dir, !!default))
  }
  expect_equal_file("global.R", tmp_dir)
  # on windows case in filename does not matter
  # & MacOs in GHA is case insensitive
  if (xfun::is_linux()) expect_equal_file("global.r", tmp_dir)
  expect_equal_file("global.R", "donotexist")
  expect_equal_file("global.Rmd", tmp_dir, "global.R")
})


test_that("set_current_theme() informs shiny::getCurrentTheme()", {
  expect_null(shiny::getCurrentTheme())
  theme <- bslib::bs_theme()
  set_current_theme(theme)
  expect_equal(theme, shiny::getCurrentTheme())
  set_current_theme(NULL)
  expect_null(shiny::getCurrentTheme())
})

test_that("run picks the first ordinary document after the preferred defaults", {
  skip_if_not_installed("shiny")
  skip_if_not("local_mocked_bindings" %in% getNamespaceExports("testthat"))

  tmp_dir <- withr::local_tempdir()
  writeLines("Second document", file.path(tmp_dir, "beta.Rmd"))
  writeLines("First document", file.path(tmp_dir, "alpha.Rmd"))

  testthat::local_mocked_bindings(
    runApp = function(appDir, ...) {
      request <- list2env(list(PATH_INFO = "/", REQUEST_METHOD = "GET"))
      expect_equal(appDir$httpHandler(request)$status, 200L)
      environment(appDir$serverFuncSource())$file
    },
    .package = "shiny"
  )

  expect_identical(run(file = NULL, dir = tmp_dir), "alpha.Rmd")
  expect_identical(run(dir = tmp_dir), "alpha.Rmd")

  writeLines("<p>Index</p>", file.path(tmp_dir, "index.html"))
  expect_identical(run(file = NULL, dir = tmp_dir), "index.html")

  writeLines(c("---", "runtime: shiny", "---"), file.path(tmp_dir, "beta.Rmd"))
  expect_identical(run(file = NULL, dir = tmp_dir), "beta.Rmd")
})

test_that("run reports when no default document can be served", {
  skip_if_not_installed("shiny")
  skip_if_not("local_mocked_bindings" %in% getNamespaceExports("testthat"))

  tmp_dir <- withr::local_tempdir()
  writeLines("A child document", file.path(tmp_dir, "_child.Rmd"))

  testthat::local_mocked_bindings(
    runApp = function(...) stop("Server started without a default document"),
    .package = "shiny"
  )
  expect_error(run(file = NULL, dir = tmp_dir), "No default document was found")
})
