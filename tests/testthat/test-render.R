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

test_that("render() exposes rmarkdown.output_file during knitting", {
  optk <- knitr::opts_knit$get()
  withr::defer(knitr::opts_knit$restore(optk))
  optk_unset <- optk
  optk_unset$rmarkdown.output_file <- NULL
  knitr::opts_knit$restore(optk_unset)

  dir <- withr::local_tempdir()
  out_dir <- withr::local_tempdir()
  sub_dir <- file.path(dir, "sub")
  dir.create(sub_dir)
  norm_dir <- normalize_path(dir)
  norm_out_dir <- normalize_path(out_dir)
  norm_sub_dir <- normalize_path(sub_dir)
  root_dir <- if (is_windows()) sub("^([A-Za-z]:/).*", "\\1", norm_dir) else "/"
  norm_root_dir <- normalize_path(root_dir)

  rmd <- file.path(dir, "report.Rmd")
  recorded <- list()
  env <- new.env(parent = globalenv())
  env$record_output <- function() {
    recorded[[length(recorded) + 1L]] <<- list(
      dir = knitr::opts_knit$get("rmarkdown.output_dir"),
      file = knitr::opts_knit$get("rmarkdown.output_file")
    )
  }
  xfun::write_utf8(c(
    "---",
    "output: html_document",
    "---",
    "",
    "```{r}",
    "record_output()",
    "```"
  ), rmd)

  # unset option is restored to NULL (and stays absent) after render()
  render(rmd, run_pandoc = FALSE, envir = env, quiet = TRUE)
  expect_null(knitr::opts_knit$get("rmarkdown.output_file"))
  expect_false("rmarkdown.output_file" %in% names(knitr::opts_knit$get()))

  # pre-existing option value is restored after render()
  knitr::opts_knit$set(rmarkdown.output_file = "previous.html")

  # custom name with extension applied and output_dir set
  render(
    rmd, output_file = "custom-name", output_dir = out_dir,
    run_pandoc = FALSE, envir = env, quiet = TRUE
  )
  # AsIs output_file keeps no extension and remains a plain character string
  render(
    rmd, output_file = I("no-ext"), output_dir = out_dir,
    run_pandoc = FALSE, envir = env, quiet = TRUE
  )
  # relative output_file resolved against input dir when output_dir is NULL
  render(
    rmd, output_file = "sub/nested",
    run_pandoc = FALSE, envir = env, quiet = TRUE
  )
  # root output_dir produces a single slash separator
  render(
    rmd, output_file = "root-test", output_dir = root_dir,
    run_pandoc = FALSE, envir = env, quiet = TRUE
  )
  # multiple formats each see their own output file path
  render(
    rmd, output_format = c("html_document", "md_document"),
    output_file = "multi", output_dir = out_dir,
    run_pandoc = FALSE, envir = env, quiet = TRUE
  )

  expect_identical(recorded, list(
    list(dir = norm_dir, file = file.path(norm_dir, "report.html")),
    list(dir = norm_out_dir, file = file.path(norm_out_dir, "custom-name.html")),
    list(dir = norm_out_dir, file = file.path(norm_out_dir, "no-ext")),
    list(dir = norm_sub_dir, file = file.path(norm_sub_dir, "nested.html")),
    list(dir = norm_root_dir, file = paste0(norm_root_dir, "root-test.html")),
    list(dir = norm_out_dir, file = file.path(norm_out_dir, "multi.html")),
    list(dir = norm_out_dir, file = file.path(norm_out_dir, "multi.md"))
  ))
  expect_identical(knitr::opts_knit$get("rmarkdown.output_file"), "previous.html")
})
