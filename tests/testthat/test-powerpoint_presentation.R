test_that("Powerpoint require Pandoc 2.0.5 and above", {
  skip_if_not_pandoc()
  skip_if_pandoc("2.0.5")
  expect_error(powerpoint_presentation(), "is required and was not found")
})

skip_if_not_pandoc("2.0.5")

test_that("Incremental feature", {
  skip_if_not_pandoc()
  if (pandoc_available("2.15")) {
    ppt_out <- powerpoint_presentation(incremental = TRUE)
    expect_true("--incremental" %in% ppt_out$pandoc$args)
  } else {
    expect_warning(ppt_out <- powerpoint_presentation(incremental = TRUE),
                   "is supported since Pandoc 2.15", fixed = TRUE)
    expect_false("--incremental" %in% ppt_out$pandoc$args)
  }
})

test_that("PowerPoint format options set the code font", {
  input <- file.path(withr::local_tempdir(), "code-font.Rmd")
  writeLines(c(
    "---",
    "output:",
    "  powerpoint_presentation:",
    "    monofont: DM Mono",
    "---",
    "",
    "# Slide",
    "",
    "Inline code: `x + 1`"
  ), input)

  output <- render(input, quiet = TRUE)
  utils::unzip(output, "ppt/slides/slide1.xml", exdir = dirname(input),
               junkpaths = TRUE)
  slide <- file.path(dirname(input), "slide1.xml")
  expect_match(paste(readLines(slide, warn = FALSE), collapse = "\n"),
               'typeface="DM Mono"', fixed = TRUE)
})
