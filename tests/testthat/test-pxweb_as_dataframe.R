# Test suits for the examples in the documentation

context("pxweb_as_dataframe")

test_that(desc = "Converting pxweb data to matrices and data.frames", {
  # Mocks recorded by tests/testthat/record-mocks.R.
  with_pxweb_mock_api({

  # Move to
  url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy"
  json_query <- file.path(system.file(package = "pxweb"), "extdata", "examples", "json_query_variables_example.json")
  # save(px_data, file = "px_data_example.rda")
  # load("px_data_example.rda")
  expect_silent(pxq <- pxweb_query(json_query))
  expect_silent(px_data <- suppressWarnings(pxweb_get(url = url, query = json_query)))
  expect_silent(px_metadata <- suppressWarnings(pxweb_get(url = url)))

  expect_error(df <- as.data.frame(px_metadata), regexp = "pxweb_metadata")

  expect_silent(df <- as.data.frame(px_data, stringsAsFactors = TRUE, column.name.type = "text", variable.value.type = "text"))
  expect_s3_class(df, "data.frame")
  expect_equal(dim(df), expected = c(12, 3))
  expect_true(any(unlist(lapply(df, class)) == "factor"))
  expect_equal(colnames(df), expected = c("civilstånd", "år", "Folkmängd"))

  expect_silent(df <- as.data.frame(px_data, stringsAsFactors = FALSE, column.name.type = "text", variable.value.type = "text"))
  expect_s3_class(df, "data.frame")
  expect_equal(dim(df), expected = c(12, 3))
  expect_false(any(unlist(lapply(df, class)) == "factor"))
  expect_equal(colnames(df), expected = c("civilstånd", "år", "Folkmängd"))

  expect_silent(df <- as.data.frame(x = px_data, stringsAsFactors = FALSE, column.name.type = "code", variable.value.type = "text"))
  expect_s3_class(df, "data.frame")
  expect_equal(colnames(df), expected = c("Civilstand", "Tid", "BE0101N1"))
  expect_true(all(df$Civilstand %in% c("ogifta", "gifta", "skilda", "änkor/änklingar")))

  expect_silent(df <- as.data.frame(px_data, stringsAsFactors = FALSE, column.name.type = "code", variable.value.type = "code", row.names = as.character(1001:1012)))
  expect_s3_class(df, "data.frame")
  expect_true(all(df$Civilstand %in% c("OG", "G", "SK", "ÄNKL")))
  expect_equal(rownames(df), as.character(1001:1012))

  # Test as.matrix
  expect_silent(mat <- as.matrix.pxweb_data(x = px_data, column.name.type = "text", variable.value.type = "text"))
  expect_true(is.matrix(mat))
  expect_true(is.character(mat))
  expect_equal(dim(mat), expected = c(12, 3))
  expect_equal(colnames(mat), expected = c("civilstånd", "år", "Folkmängd"))
  expect_true(all(mat[, 1] %in% c("ogifta", "gifta", "skilda", "änkor/änklingar")))

  expect_silent(mat <- as.matrix(px_data, column.name.type = "code", variable.value.type = "code"))
  expect_true(is.matrix(mat))
  expect_true(is.character(mat))
  expect_equal(dim(mat), expected = c(12, 3))
  expect_equal(colnames(mat), expected = c("Civilstand", "Tid", "BE0101N1"))
  expect_true(all(mat[, 1] %in% c("OG", "G", "SK", "ÄNKL")))
  })
})

test_that(desc = "values from agg: and vs: filters keep their codes as value text", {
  # Statistics Finland 15er queried with
  # pxweb_selection("agg:_Regions 2026.agg", c("MK01", "MK02")): the v1 JSON
  # response returns the region codes MK01 and MK02, which are not in the
  # table metadata (municipalities).
  pxmd <- pxweb_metadata(list(
    title = "Building stock",
    variables = list(
      list(code = "alue_23_20260101", text = "Region 2026", values = c("SSS", "KU020"),
           valueTexts = c("WHOLE COUNTRY", "Akaa"), elimination = TRUE, time = FALSE),
      list(code = "timeperiod_y", text = "Year", values = "2025",
           valueTexts = "2025", elimination = FALSE, time = TRUE),
      list(code = "contentscode", text = "Information", values = "rakennus_lkm",
           valueTexts = "Buildings", elimination = FALSE, time = FALSE)
    )
  ))
  pxd <- pxweb_data(list(
    columns = list(
      list(code = "alue_23_20260101", text = "Region 2026", type = "d"),
      list(code = "timeperiod_y", text = "Year", type = "t"),
      list(code = "rakennus_lkm", text = "Buildings", type = "c")
    ),
    comments = list(),
    data = list(
      list(key = list("MK01", "2025"), values = list("311830")),
      list(key = list("MK02", "2025"), values = list("183144")),
      list(key = list("SSS", "2025"), values = list("1600000"))
    )
  ))
  pxd$pxweb_metadata <- pxmd

  expect_warning(
    df <- as.data.frame(pxd, column.name.type = "text", variable.value.type = "text"),
    regexp = "MK01"
  )
  expect_equal(df[["Region 2026"]], c("MK01", "MK02", "WHOLE COUNTRY"))
  expect_equal(df$Year, rep("2025", 3))
  expect_equal(df$Buildings, c(311830, 183144, 1600000))

  expect_silent(df_code <- as.data.frame(pxd, column.name.type = "code", variable.value.type = "code"))
  expect_equal(df_code$alue_23_20260101, c("MK01", "MK02", "SSS"))
})
