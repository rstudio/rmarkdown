test_that("Absolute path for image from output directory are made relative to output directory", {
  skip_if_not_pandoc("2.0")
  skip_if_not_installed("xml2")
  skip_if_not_installed("withr")
  rmd <- local_rmd_file(c(
    "---",
    "  title: test",
    "---",
    "",
    "```{r}",
    "#| label: veryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryverylongfilename",
    "plot(mtcars)",
    "```"
  ))
  # Forcing absolute path for input and output to trigger absolute path for images
  out <- rmarkdown::render(rmd, "html_document", output_options = list(self_contained = FALSE), output_dir = dirname(rmd), quiet = TRUE)
  html <- xml2::read_html(out)
  img <- xml2::xml_find_first(html, ".//img")
  # is the path correctly made relative to _files ?
  expect_match(xml2::xml_attr(img, "src"), sprintf("^%s", knitr_files_dir(basename(rmd))))
})


test_that("Absolute path from output_dir from img tag created through pandoc are made relative to output_dir", {
  skip_if_not_pandoc("2.0")
  skip_if_not_installed("xml2")
  skip_if_not_installed("withr")
  # from https://github.com/r-lib/pkgdown/issues/2341
  # Issue happens because
  # - knitr::hook_plot_md_base() will use markdown syntax when no width and height are provided (+ other contextt). Pandoc will convert and add a linebreak
  #   due to its wrapping config --wrap=auto from pandoc 2.17 which could break our processing
  # - This won't be the case for .png file for example, as a out.width is computed by knitr internally which trigger <img src=> tag use
  # - This is why we recreate using gif below
  #   1. Take the gif from package
  #   2. Copy it to the fig_path() which will be in output directory
  #   3. Use include_graphics to include it in knitr, keeping absolute path
  rmd <- local_rmd_file(c(
    "---",
    "  title: test",
    "---",
    "",
    "```{r}",
    "#| label: veryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryveryverylongfilename",
    "gif <- system.file('rmd/h/rmarkdown/rmd_loader.gif', package = 'rmarkdown')",
    "stopifnot(file.exists(gif))",
    "file <- knitr::fig_path('.gif')",
    "dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)",
    "file.copy(gif, file)",
    "knitr::include_graphics(file, rel_path = FALSE)",
    "```"
  ))
  out <- rmarkdown::render(rmd, "html_document", output_options = list(self_contained = FALSE, keep_md = TRUE), output_dir = dirname(rmd), quiet = TRUE)
  html <- xml2::read_html(out)
  img <- xml2::xml_find_first(html, ".//img")
  # # is the path correctly made relative to _files ?
  expect_match(xml2::xml_attr(img, "src"), sprintf("^%s", knitr_files_dir(basename(rmd))))
})

test_that("data URIs in img tags are left untouched", {
  skip_if_not_installed("withr")
  html <- withr::local_tempfile(fileext = ".html")
  # a percent-encoded 1x1 GIF; decoding it as a path gives an embedded nul
  img <- paste0('<img src="data:image/gif,GIF89a%01%00%01%00%80%00%00%00%00%00',
                '%FF%FF%FF%21%F9%04%01%00%00%00%00%2C%00%00%00%00%01%00%01%00%00%02%01%44%00%3B">')
  writeLines(img, html)
  fmt <- html_document_base(self_contained = FALSE)
  fmt$post_processor(list(), NULL, html, TRUE, FALSE)
  expect_identical(readLines(html), img)
})

test_that("YAML header includes are kept with generated and explicit HTML includes", {
  skip_if_not_pandoc("2.8")
  skip_if_not_installed("withr")

  rmd <- local_rmd_file(c(
    "---",
    "title: Header test",
    "header-includes:",
    "  - |",
    "    ```{=html}",
    "    <meta name='yaml-header' content='metadata' />",
    "    ```",
    "  - |",
    "    ```{=latex}",
    "    not-for-html",
    "    ```",
    "---",
    "",
    "Document body"
  ))
  header <- withr::local_tempfile(fileext = ".html")
  xfun::write_utf8("<meta name='file-header' content='file' />", header)
  for (header_file in list(NULL, includes(in_header = header))) {
    format <- html_document(math_method = NULL, includes = header_file)
    html <- .render_and_read(rmd, output_format = format)
    yaml_header <- grep("yaml-header", html, fixed = TRUE)
    expect_length(yaml_header, 1)
    expect_false(any(grepl("not-for-html", html, fixed = TRUE)))
    if (!is.null(header_file)) {
      file_header <- grep("file-header", html, fixed = TRUE)
      expect_length(file_header, 1)
      expect_lt(yaml_header, file_header)
    }
  }
})

test_that("HTML source wrapping honors explicit Pandoc options", {
  skip_if_not_pandoc("2.8")
  skip_if_not_installed("withr")

  first <- "The first line of the paragraph."
  second <- "The second line of the paragraph."
  rmd <- local_rmd_file("---", "title: HTML wrapping", "---", "", first, second)

  render_paragraph <- function(pandoc_args, wrap_option) {
    format <- html_document(
      self_contained = FALSE, pandoc_args = c("--columns=18", pandoc_args)
    )
    expect_identical(grep("^--wrap(=|$)", format$pandoc$args, value = TRUE), wrap_option)
    html <- paste(.render_and_read(rmd, output_format = format), collapse = "\n")
    sub("(?s).*?<p>(.*?)</p>.*", "\\1", html, perl = TRUE)
  }

  preserved <- paste(first, second, sep = "\n")
  unwrapped <- paste(first, second)
  expect_identical(render_paragraph(NULL, "--wrap=preserve"), preserved)

  for (mode in c("auto", "preserve", "none")) {
    for (args in list(paste0("--wrap=", mode), c("--wrap", mode))) {
      paragraph <- render_paragraph(args, args[[1]])
      if (mode == "auto") {
        # Pandoc 2.17 added column-width wrapping to the HTML writer.
        if (pandoc_available("2.17")) {
          expect_gt(length(strsplit(paragraph, "\n", fixed = TRUE)[[1]]), 2L)
        }
        expect_identical(gsub("\n", " ", paragraph, fixed = TRUE), unwrapped)
      } else {
        expect_identical(paragraph, if (mode == "preserve") preserved else unwrapped)
      }
    }
  }
})

test_that("resources with non-ASCII names are replaced completely when copied", {
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  writeLines("x", "caf\u00e9.png")
  html <- "<img src=\"caf\u00e9.png\" alt=\"A\">"

  out <- copy_html_resources(html, file.path(dir, "lib"), dir)

  expect_identical(enc2utf8(out), "<img src=\"lib/caf\u00e9.png\" alt=\"A\">")
})
