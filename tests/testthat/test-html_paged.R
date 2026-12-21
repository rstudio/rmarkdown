test_that("paged tables show the dimensions of nested tibbles", {
  skip_if_not_installed("tibble")
  skip_if_not_installed("xml2")

  x <- data.frame(group = 1:3)
  x$data <- list(
    tibble::tibble(x = 1, y = 2),
    tibble::tibble(x = 4:5, y = 6:7),
    tibble::tibble(x = 10)
  )

  output <- print(paged_table(x))
  script <- xml2::xml_find_first(
    xml2::read_html(as.character(output)), ".//script[@data-pagedtable-source]"
  )
  data <- jsonlite::fromJSON(xml2::xml_text(script))$data
  expected <- paste0("<", vapply(x$data, tibble::obj_sum, character(1)), ">")
  expect_identical(data[["2"]], expected)
})
