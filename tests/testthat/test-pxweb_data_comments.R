# Test suits for the examples in the documentation

context("pxweb_data_comments")

test_that(desc = "test data comment structure", {
  # Mocks recorded by tests/testthat/record-mocks.R.
  with_pxweb_mock_api({

  url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy"
  json_query <- file.path(system.file(package = "pxweb"), "extdata", "examples", "json_query_example.json")
  expect_silent(px_data1 <- pxweb_get(url = url, query = json_query))
  expect_silent(pxdcs <- pxweb_data_comments(x = px_data1))
  expect_output(print(pxdcs), regexp = "pxweb_data_comments\\[\\[1\\]\\]")
  expect_equal(length(pxdcs$pxweb_data_comments), 1)
  expect_silent(pxdc_df <- as.data.frame(pxdcs, stringsAsFactors = TRUE))
  expect_equal(dim(pxdc_df), c(1, 4))
  expect_equal(unname(unlist(lapply(pxdc_df, class))), c("integer", "integer", "factor", "factor"))
  expect_silent(pxdc_df <- as.data.frame(pxdcs, stringsAsFactors = FALSE))
  expect_equal(dim(pxdc_df), c(1, 4))
  expect_equal(unname(unlist(lapply(pxdc_df, class))), c("integer", "integer", "character", "character"))


  url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy"
  json_query <- file.path(system.file(package = "pxweb"), "extdata", "examples", "json_query_variables_example.json")
  expect_silent(px_data2 <- suppressWarnings(pxweb_get(url = url, query = json_query)))
  expect_silent(pxdcs <- pxweb_data_comments(x = px_data2))
  expect_output(print(pxdcs), regexp = "NO PXWEB DATA COMMENTS")
  expect_equal(length(pxdcs$pxweb_data_comments), 0)
  expect_silent(pxdc_df <- as.data.frame(pxdcs, stringsAsFactors = FALSE))
  expect_equal(dim(pxdc_df), c(0, 4))
  expect_equal(colnames(pxdc_df), colnames(as.data.frame(pxweb_data_comments(x = px_data1))))
  expect_equal(unname(unlist(lapply(pxdc_df, class))), c("integer", "integer", "character", "character"))
  })
})

test_that(desc = "value comments point at the column of the commented variable", {
  # Shape of a Statistics Sweden v1 JSON response (BefolkningNy) with value
  # comments on two regions, plus comments on Kon and Tid (not the first
  # column), as in LonYrkeRegion4 where the API comments on Tid = 2010.
  key_row <- function(region, kon, value) {
    list(key = list(region, kon, "2020"), values = list(value))
  }
  pxd <- pxweb_data(list(
    columns = list(
      list(code = "Region", text = "region", type = "d"),
      list(code = "Kon", text = "sex", type = "d"),
      list(code = "Tid", text = "year", type = "t"),
      list(code = "BE0101N1", text = "Population", type = "c")
    ),
    comments = list(
      list(variable = "Kon", value = "2", comment = "Women note"),
      list(variable = "Region", value = "0140", comment = "Nykvarn note"),
      list(variable = "Region", value = "0181", comment = "Sodertalje note"),
      list(variable = "Tid", value = "2020", comment = "Year note")
    ),
    data = list(
      key_row("0114", "1", "23753"), key_row("0114", "2", "23431"),
      key_row("0140", "1", "5742"), key_row("0140", "2", "5480"),
      key_row("0181", "1", "51201"), key_row("0181", "2", "48910")
    )
  ))

  pxdcs <- pxweb_data_comments(pxd)
  expect_equal(
    vapply(pxdcs$pxweb_data_comments, function(x) x$text, character(1)),
    c("sex", "region", "region", "year")
  )
  comments <- as.data.frame(pxdcs, stringsAsFactors = FALSE)
  expect_equal(comments$row_no, c(2L, 4L, 6L, 3L, 4L, 5L, 6L, 1:6))
  expect_equal(comments$col_no, c(2L, 2L, 2L, 1L, 1L, 1L, 1L, rep(3L, 6)))
  expect_equal(
    comments$comment,
    c(rep("Women note", 3), rep("Nykvarn note", 2), rep("Sodertalje note", 2), rep("Year note", 6))
  )
})
