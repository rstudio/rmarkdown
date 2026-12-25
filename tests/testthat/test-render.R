test_that("Metadata is available before pre_knit", {
  message_pre_knit = 'pre_knit handles metadata'
  fmt <- md_document()
  fmt$pre_knit <- function(input, ...) {
    # `metadata` requires `rmarkdown::`-prefix. Otherwise, it becomes `list()`.
    if (identical(rmarkdown::metadata, list(foo = 'bar'))) {
      message(message_pre_knit)
    }
  }
  input_file = tempfile(fileext = '.md')
  writeLines('---\nfoo: bar\n---', input_file)
  expect_message(render(input_file, fmt, quiet = TRUE), message_pre_knit)
})

test_that("file_scope split correctly input file", {
  skip_if_not(getRversion() >= '3.5')
  rmd <- local_rmd_file(c("# H1", "content1", "# H2", "content2"))
  file_scope_fun <- function(file) {
    x <- xfun::read_utf8(file)
    list(
      list(name = "A", content = x[1:2]),
      list(name = "B", content = x[3:4])
    )
  }
  splitted <- file_scope_split(rmd, file_scope_fun)
  expect_true(all(file.exists(splitted)))
  on.exit(unlink(splitted), add = TRUE, after = FALSE)
  expect_match(splitted, "[.]split[.]md$")
  expect_snapshot_file(splitted[1])
  expect_snapshot_file(splitted[2])
})

test_that("Input file is not corrupted", {
  input <- tempfile()
  on.exit(unlink(input), add = TRUE, after = FALSE)
  saveRDS("test", input)
  # try() is necessary for Pandoc <= 2.14.2
  try(render(input, quiet = TRUE))
  expect_equal(readRDS(input), "test")
})

test_that("output_yaml applies when several formats are rendered", {
  skip_if_not_pandoc()
  dir <- withr::local_tempdir()
  input <- file.path(dir, "input.Rmd")
  writeLines("# Heading", input)
  config <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("md_document: default", "html_fragment:", "  number_sections: true"), config)

  expect_identical(all_output_formats(input, output_yaml = config),
                   c("md_document", "html_fragment"))

  out <- render(input, "all", output_yaml = config, quiet = TRUE)
  expect_identical(xfun::file_ext(out), c("md", "html"))
  expect_match(xfun::file_string(out[2]), "header-section-number", fixed = TRUE)
})
