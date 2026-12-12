test_that("anchor_sections() adds correct component", {
  skip_if_not_pandoc("2.0")
  res <- list(args = NULL, lua_filters = NULL, extra_dependencies = NULL)
  expect_equal(add_anchor_sections(FALSE),
               list(args = NULL, lua_filters = NULL, extra_dependencies = NULL))
  expect_error(add_anchor_sections(list(dummy = "smg")), "a list with")
  expect_error(add_anchor_sections("dummy"), "a list with")
  components <- add_anchor_sections(TRUE)
  expect_match(components$lua_filters, "anchor-sections.lua$")
  expect_s3_class(components$extra_dependencies[[1]], "html_dependency")
  expect_equal(components$extra_dependencies[[1]]$name, "anchor-sections")
  expect_null(components$args)
  components <- add_anchor_sections(list(style = "icon"))
  expect_match(components$lua_filters, "anchor-sections.lua$")
  expect_s3_class(components$extra_dependencies[[1]], "html_dependency")
  expect_equal(components$extra_dependencies[[1]]$name, "anchor-sections")
  expect_null(components$args)
  components <- add_anchor_sections(list(depth = "3"))
  expect_match(components$lua_filters, "anchor-sections.lua$")
  expect_s3_class(components$extra_dependencies[[1]], "html_dependency")
  expect_equal(components$extra_dependencies[[1]]$name, "anchor-sections")
  expect_equal(components$args, c("--metadata", "rmd_anchor_depth=3"))
})

test_that("a floating TOC includes the jQuery UI stylesheet", {
  skip_if_not_pandoc()
  skip_if_not_installed("xml2")

  input <- file.path(withr::local_tempdir(), "toc.Rmd")
  writeLines(c("---", "title: Floating TOC", "---", "", "# Section"), input)
  format <- html_document(toc = TRUE, toc_float = TRUE, self_contained = FALSE)
  output <- render(input, format, quiet = TRUE)
  html <- xml2::read_html(output)
  stylesheet_links <- xml2::xml_find_all(html, "//link[@rel='stylesheet']")
  styles <- xml2::xml_attr(stylesheet_links, "href")
  jqueryui <- styles[endsWith(styles, "/jquery-ui.min.css")]

  expect_length(jqueryui, 1)
  expect_true(file.exists(file.path(dirname(output), jqueryui)))
})

test_that("website navigation provides a named toggle and native lists", {
  skip_if_not_installed("xml2")
  navbar <- navbar_html(list(left = list(list(
    text = "More", menu = list(list(text = "About", href = "about.html"))
  ))))
  on.exit(unlink(navbar), add = TRUE)
  html <- xml2::read_html(navbar)

  toggle <- xml2::xml_find_first(html, '//button[@data-target="#navbar"]')
  expect_identical(xml2::xml_attr(toggle, "aria-label"), "Toggle navigation")
  expect_identical(xml2::xml_attr(toggle, "aria-controls"), "navbar")
  expect_identical(xml2::xml_attr(toggle, "aria-expanded"), "false")

  links <- xml2::xml_find_first(html, '//ul[@class="dropdown-menu"]')
  expect_true(is.na(xml2::xml_attr(links, "role")))
  expect_identical(xml2::xml_attr(xml2::xml_find_first(links, "./li/a"), "href"), "about.html")
})
