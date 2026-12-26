test_that("Only mathjax is supported", {
  expect_error(ioslides_presentation(math_method = "katex"))
})

test_that("md_extensions applies to the slides", {
  skip_on_cran()
  skip_if_not_pandoc()

  rmd <- local_rmd_file(c("## Slide", "", "first", "second"))
  format <- ioslides_presentation(md_extensions = "+hard_line_breaks")
  out <- .render_and_read(rmd, output_format = format)
  expect_true(any(grepl("<p>first<br", out, fixed = TRUE)))
})
