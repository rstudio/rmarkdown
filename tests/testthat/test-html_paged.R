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

test_that("paged tables show one column per matrix column", {
  skip_if_not_installed("xml2")

  x <- data.frame(group = c("a", "b"))
  x$m <- matrix(1:4, 2)
  x$z <- matrix(5:6, 2, dimnames = list(NULL, "z"))

  output <- print(paged_table(x))
  script <- xml2::xml_find_first(
    xml2::read_html(as.character(output)), ".//script[@data-pagedtable-source]"
  )
  json <- jsonlite::fromJSON(xml2::xml_text(script))

  # the column names of print(x)
  expect_identical(unlist(json$columns$label), c("group", "m.1", "m.2", "z"))
  expect_identical(as.character(unlist(json$columns$name)), names(json$data))
  expect_identical(json$data[["3"]], c("3", "4"))
  expect_identical(json$data[["4"]], c("5", "6"))
})
