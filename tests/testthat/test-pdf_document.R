test_that("pdf_document() incorporates latex dependencies", {
  expected_dependencies <- c(
    # from extra_dependencies
    "\\csname @ifpackageloaded\\endcsname{longtable}{}{\\usepackage{longtable}}",
    # from knit_meta
    "\\csname @ifpackageloaded\\endcsname{hyperref}{}{\\usepackage{hyperref}}"
  )

  extra_dependencies <- list(
    # do not include non-latex dependencies
    # as pre processor does not care the kind of extra dependencies
    latex_dependency("longtable")
  )
  knit_meta <- list(
    latex_dependency("hyperref"),
    html_dependency_jquery() # pre_processor should remove html dependencies
  )

  fmt <- pdf_document(extra_dependencies = extra_dependencies)

  pandoc_args <- fmt$pre_processor(
    list(),
    tempfile(),
    "static",
    knit_meta,
    tempdir(),
    tempdir()
  )

  included <- pandoc_args[which(pandoc_args == "--include-in-header") + 1L]
  expect_length(included, 1L)
  expect_true(file.exists(included))
  expect_identical(readLines(included), expected_dependencies)
})

test_that("LaTeX aux files are written next to the output, not the input dir (#1975, #1615)", {
  skip_if_not_latex()

  # separate, writable input and output directories
  input_dir <- withr::local_tempdir()
  output_dir <- withr::local_tempdir()
  input <- file.path(input_dir, "demo.Rmd")
  xfun::write_utf8(c("---", "output: pdf_document", "---", "", "Hello."), input)

  # keep aux files so we can observe where they land
  withr::local_options(tinytex.clean = FALSE)
  out <- render(input, output_dir = output_dir, quiet = TRUE)
  on.exit(unlink(out), add = TRUE)

  expect_true(file.exists(out))
  # the aux/log files must be created in the output dir ...
  expect_true(file.exists(file.path(output_dir, "demo.log")))
  # ... and NOT in the input dir, which may be read-only in production
  expect_false(file.exists(file.path(input_dir, "demo.log")))
  expect_false(file.exists(file.path(input_dir, "demo.aux")))
})

test_that("render() to PDF works with intermediates_dir set (#2183)", {
  skip_if_not_latex()

  input_dir <- withr::local_tempdir()
  input <- file.path(input_dir, "demo.Rmd")
  xfun::write_utf8(c("---", "output: pdf_document", "---", "", "Hello."), input)

  # intermediates_dir made pandoc write the .tex into that directory while
  # patch_tex_output()/latexmk() looked for it in the working directory,
  # causing a "cannot open file 'demo.tex'" error (#2183)
  int_dir <- file.path(input_dir, "tmp")
  out <- render(input, intermediates_dir = int_dir, quiet = TRUE)
  on.exit(unlink(out), add = TRUE)

  expect_true(file.exists(out))
  expect_identical(xfun::file_ext(out), "pdf")
  # the intermediate .tex should not be left behind next to the output
  expect_false(file.exists(file.path(input_dir, "demo.tex")))
})

test_that("keep_md retains knitted Markdown when LaTeX fails", {
  skip_if_not_latex()

  input_dir <- withr::local_tempdir()
  intermediates_dir <- withr::local_tempdir()
  input <- file.path(input_dir, "demo.Rmd")
  markdown <- file.path(input_dir, "retained.md")
  render_pdf <- function() {
    render(input, output_format = pdf_document(keep_md = TRUE),
      output_file = "retained.pdf", intermediates_dir = intermediates_dir,
      quiet = TRUE)
  }

  xfun::write_utf8("Successful Markdown.", input)
  expect_true(file.exists(render_pdf()))
  expect_true("Successful Markdown." %in% xfun::read_utf8(markdown))

  failing_line <- "Failed Markdown. \\undefinedcommand"
  xfun::write_utf8(failing_line, input)
  expect_error(render_pdf(), "LaTeX failed to compile")
  retained_markdown <- xfun::read_utf8(markdown)
  expect_true(failing_line %in% retained_markdown)

  xfun::write_utf8(c("```{r, error=FALSE}", "stop('Knit failed')", "```"), input)
  expect_error(render_pdf(), "Knit failed")
  expect_identical(xfun::read_utf8(markdown), retained_markdown)
})

test_that("keep_tex + intermediates_dir leaves the .tex next to the output (#2183)", {
  skip_if_not_latex()

  input_dir <- withr::local_tempdir()
  input <- file.path(input_dir, "demo.Rmd")
  xfun::write_utf8(c("---", "output:", "  pdf_document:", "    keep_tex: true",
                     "---", "", "Hello."), input)

  int_dir <- file.path(input_dir, "tmp")
  out <- render(input, intermediates_dir = int_dir, quiet = TRUE)
  tex <- file.path(input_dir, "demo.tex")
  on.exit(unlink(c(out, tex)), add = TRUE)

  expect_true(file.exists(out))
  # the kept .tex must sit next to the output, not be stranded in int_dir
  expect_true(file.exists(tex))
  expect_false(file.exists(file.path(int_dir, "demo.tex")))
})
