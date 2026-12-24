# Test suits for the examples in the documentation

context("pxweb_get")

test_that(desc = "Test to download px and sdmx", {
  # Mocks recorded by tests/testthat/record-mocks.R.
  with_pxweb_mock_api({
  json_px_query <- readLines(test_path("test_data/test_query_px.json"))

  expect_silent(px_file_path1 <-
    pxweb_get(
      url = "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy",
      query = json_px_query
    ))
  checkmate::expect_file_exists(px_file_path1)

  # data <- pxR::read.px(px_file_path1)

  json_sdmx_query <- readLines(test_path("test_data/test_query_sdmx.json"))
  expect_silent(px_file_path2 <-
    pxweb_get(
      url = "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy",
      query = json_sdmx_query
    ))
  checkmate::expect_file_exists(px_file_path2)
  expect_true(px_file_path1 != px_file_path2)

  pxq <- pxweb_query(json_px_query)
  pxq$response$format <- "sdmx"
  pxfp <- pxweb_get(
    url = "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy",
    pxq
  )
  expect_true(px_file_path2 == pxfp)
  })
})

test_that(desc = "PXWEB v1 fixture contract with Statistics Sweden", {
  # Mocks recorded by tests/testthat/record-mocks.R.
  with_pxweb_mock_api({

  url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy"
  expect_silent(px_meta_data <- pxweb_get(url))
  expect_s3_class(px_meta_data, "pxweb_metadata")
  expect_true(length(px_meta_data$variables) > 0)

  url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101"
  expect_silent(px_levels <- pxweb_get(url))
  expect_s3_class(px_levels, "pxweb_levels")
  expect_true(length(px_levels) > 0)

  url <- "https://api.scb.se/OV0104/v1/doris/sv"
  expect_silent(px <- pxweb(url))
  expect_equal(px$version, "v1")
  expect_silent(px_levels <- pxweb_get(px))
  expect_s3_class(px_levels, "pxweb_levels")

  url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy"
  json_query <- file.path(system.file(package = "pxweb"), "extdata", "test_files", "json_queries", "json_single_query_test.json")
  expect_silent(px_data <- suppressWarnings(pxweb_get(url = url, query = json_query)))
  expect_s3_class(px_data, "pxweb_data")
  expect_true(all(pxweb_data_dim(px_data) > 0))
  })
})

test_that(desc = "Previous bugs", {
  skip_if_not_external_live_api()

  # This is a bug in the previous implementation of pxweb
  url <- "https://bank.stat.gl/api/v1/en/Greenland/BE/BE01"
  tryr <- try(httr::GET(url), silent = TRUE)
  if (!inherits(tryr, "try-error")) {
    expect_silent(px_meta_data <- pxweb_get(url))
    expect_output(print(px_meta_data), regexp = "PXWEB LEVELS")
  }
})



test_that(desc = "Test to download json-stat objects", {
  # Mocks recorded by tests/testthat/record-mocks.R.
  with_pxweb_mock_api({

  # Test json-stat
  url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy"
  json_query <- file.path(system.file(package = "pxweb"), "extdata", "test_files", "json_queries", "json_single_query_test.json")
  jqf <- paste(readLines(json_query), collapse = " ")
  class(jqf) <- "json"

  jq <- gsub("json", "json-stat", jqf)
  pxq <- pxweb_query(x = jq)
  expect_silent(px_data <- suppressWarnings(pxweb_get(url = url, query = pxq)))
  expect_s3_class(px_data, "json")

  jq <- gsub("json", "jsonstat", jqf)
  pxq <- pxweb_query(x = jq)
  expect_silent(px_data <- suppressWarnings(pxweb_get(url = url, query = pxq)))
  expect_s3_class(px_data, "json")
  })
})


test_that(desc = "Test pxweb_get_data", {
  # Mocks recorded by tests/testthat/record-mocks.R.
  with_pxweb_mock_api({

  url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy"
  json_query <- file.path(system.file(package = "pxweb"), "extdata", "examples", "json_query_example.json")
  expect_silent(px_data1 <- pxweb_get(url = url, query = json_query))
  expect_silent(px_data1_df <- as.data.frame(px_data1, column.name.type = "text", variable.value.type = "text"))
  expect_silent(px_data2 <- pxweb_get_data(url = url, query = json_query, column.name.type = "text", variable.value.type = "text"))
  expect_equal(px_data1_df, px_data2)
  })
})

test_that(desc = "Statistics Finland large query from issue 281 completes", {
  skip_on_cran()
  skip_if_not_long_external_live_api()

  # The original issue URL now returns 400; 156f.px is StatFin's current table id.
  pxweb_url <- "https://pxdata.stat.fi/PxWeb/api/v1/en/StatFin/raku/156f.px"
  content <- jsonlite::fromJSON(pxweb_url)
  dims <- stats::setNames(as.list(content$variables$values), content$variables$code)
  pxq <- pxweb_query(dims)

  expect_silent(suppressWarnings(res <- pxweb_get_data(pxweb_url, pxq, verbose = FALSE)))
  expect_s3_class(res, "data.frame")
  expect_gt(nrow(res), 0)
})

test_that(desc = "Test http logger", {
  # Mocks recorded by tests/testthat/record-mocks.R.
  with_pxweb_mock_api({

  url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy"
  expect_silent(px <- pxweb(url))
  pxweb:::pxweb_clear_cache()

  url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy"
  json_query <- file.path(system.file(package = "pxweb"), "extdata", "examples", "json_query_example.json")
  expect_silent(px_data <- pxweb_advanced_get(url = url, query = json_query, log_http_calls = TRUE))

  expect_true(file.exists(file.path(getwd(), "log_pxweb_api_http_calls.txt")))
  expect_true(file.size(file.path(getwd(), "log_pxweb_api_http_calls.txt")) > 5000)
  })
})

test_that(desc = "query can request all values for a large variable", {
  json_query <- file.path(system.file(package = "pxweb"), "extdata", "examples", "json_query_last_names.json")
  expect_silent(pxq <- pxweb_query(json_query))

  expect_equal(pxq$query[[1]]$code, "Efternamn")
  expect_equal(pxq$query[[1]]$selection$filter, "all")
  expect_equal(pxq$query[[1]]$selection$values, "*")
})


test_that(desc = "Cite data", {
  # Mocks recorded by tests/testthat/record-mocks.R.
  with_pxweb_mock_api({

  url <- "https://api.scb.se/OV0104/v1/doris/en/ssd/BE/BE0101/BE0101A/BefolkningNy"
  json_query <- file.path(system.file(package = "pxweb"), "extdata", "examples", "json_query_example.json")
  expect_silent(px_data <- suppressWarnings(pxweb_get(url = url, query = json_query)))
  expect_output(pxweb_cite(px_data), regexp = "Population by region")
  expect_output(pxweb_cite(px_data), regexp = "Stockholm, Sweden")
  })
})


test_that(desc = "Filter query error bug", {
  skip_if_not_external_live_api()

  url <- "http://data.ssb.no/api/v0/en/table/04861"
  json_query <- readLines(test_path("test_data/filter_query.json"))
  expect_silent(px_data1 <- suppressWarnings(pxweb_get(url = url, query = json_query)))
  df1 <- jsonlite::fromJSON(px_data1)

  expect_silent(x_httr <- httr::content(httr::POST(url, body = json_query, encode = "json"), "text"))
  df2 <- jsonlite::fromJSON(x_httr)

  expect_identical(
    df1$dataset$dimension$Region$category$index,
    df2$dataset$dimension$Region$category$index
  )
  expect_identical(
    df1$dataset$dimension$Tid$category$index,
    df2$dataset$dimension$Tid$category$index
  )
})


test_that(desc = "a small big query", {
  # Mocks recorded by tests/testthat/record-mocks.R.
  with_pxweb_mock_api({

  pxweb_query_list <-
    list(
      "Region" = c("00"),
      "Alder" = c("tot"),
      "ContentsCode" = c("BE0101N1"),
      "Tid" = c("2016", "2017", "2018", "2019")
    )

  # Download data
  px <- pxweb("https://api.scb.se/OV0104/v1/doris/en/ssd/BE/BE0101/BE0101A/BefolkningNy")
  px$config$max_values_to_download <- 2

  expect_output(px_data1 <- pxweb_get(url = px, query = pxweb_query_list), regexp = "2 batches")

  px$config$max_values_to_download <- 4
  expect_silent(px_data2 <- pxweb_get(url = px, query = pxweb_query_list))

  expect_identical(px_data1$data, px_data2$data)
  })
})




test_that(desc = "manually supplying a pxmdo", {
  # Mocks recorded by tests/testthat/record-mocks.R.
  with_pxweb_mock_api({

  pxweb_query_list <-
    list(
      "Region" = c("00"),
      "Alder" = c("tot"),
      "ContentsCode" = c("BE0101N1"),
      "Tid" = c("2016", "2017", "2018", "2019")
    )

  # Download data
  url_md <- "https://api.scb.se/OV0104/v1/doris/en/ssd/BE/BE0101/BE0101A/BefolkningNy"
  expect_silent(pxmo1 <- pxweb_get(url = url_md))
  url_not_md <- "https://api.scb.se/OV0104/v1/doris/en/ssd/BE/BE0101/BE0101A"
  expect_silent(pxmo2 <- pxweb_get(url = url_not_md))

  expect_silent(px_data1 <- pxweb_get(url = url_md, query = pxweb_query_list))
  expect_silent(px_data2 <- pxweb_advanced_get(url = url_md, query = pxweb_query_list, pxmdo = pxmo1))
  expect_identical(px_data1$data, px_data2$data)
  })
})


test_that(desc = "return clear error message when missing values", {
  pql <- list(
    "Tilltalsnamn" = c("20Agnes"),
    "Tid" = c("2019")
  )
  pxq <- pxweb_query(pql)
  pxmd <- pxweb_metadata(list(
    title = "Test metadata",
    variables = list(
      list(
        code = "Tilltalsnamn",
        text = "tilltalsnamn",
        values = "20Agnes",
        valueTexts = "Agnes",
        elimination = FALSE,
        time = FALSE
      ),
      list(
        code = "ContentsCode",
        text = "tabellinnehåll",
        values = "BE0001",
        valueTexts = "Antal",
        elimination = FALSE,
        time = FALSE
      ),
      list(
        code = "Tid",
        text = "år",
        values = "2019",
        valueTexts = "2019",
        elimination = FALSE,
        time = TRUE
      )
    )
  ))

  expect_warning(pxq <- pxweb_add_mandatory_variables(pxq, pxmd), regexp = "ContentsCode")
  expect_true("ContentsCode" %in% vapply(pxq$query, function(x) x$code, character(1)))
})



test_that(desc = "Query with non-ascii characters work as well", {
  skip_if_not_external_live_api()

  pxweb_query_list <-
    list(
      "KOHEZIJSKA REGIJA" = c("0"),
      #         "DRŽAVA ROJSTVA"=c("0"),
      "SPOL" = c("0"),
      #         "ČETRTLETJE"=c("2008Q1","2020Q3"),
      "MERITVE" = c("2000")
    )

  # Explicit encoding of ČETRTLETJE
  fixed.name <- paste("\U010C", "ETRTLETJE", sep = "")
  years <- c("2008Q1", "2008Q2", "2008Q3", "2008Q4", "2009Q1", "2009Q2", "2009Q3", "2009Q4", "2010Q1", "2010Q2", "2010Q3", "2010Q4", "2011Q1", "2011Q2", "2011Q3", "2011Q4", "2012Q1", "2012Q2", "2012Q3", "2012Q4", "2013Q1", "2013Q2", "2013Q3", "2013Q4", "2014Q1", "2014Q2", "2014Q3", "2014Q4", "2015Q1", "2015Q2", "2015Q3", "2015Q4", "2016Q1", "2016Q2", "2016Q3", "2016Q4", "2017Q1", "2017Q2", "2017Q3", "2017Q4", "2018Q1", "2018Q2", "2018Q3", "2018Q4", "2019Q1", "2019Q2", "2019Q3", "2019Q4", "2020Q1", "2020Q2", "2020Q3")
  pxweb_query_list[[fixed.name]] <- years

  expect_silent(px_data <-
    pxd <- pxweb_get(
      url = "https://pxweb.stat.si:443/SiStatData/api/v1/en/Data/0762002S.px",
      query = pxweb_query_list
    ))
})

test_that(desc = "json-stat responses are returned as the JSON-stat sent by the API", {
  # Trimmed Statistics Sweden LonYrkeRegion4 response with a missing value
  # (status ".."), plus a value with more than four decimals.
  api_json <- paste0(
    '{"dataset":{"dimension":{',
    '"Kon":{"label":"sex","category":{"index":{"1":0,"2":1},"label":{"1":"men","2":"women"}}},',
    '"Tid":{"label":"year","category":{"index":{"2012":0,"2013":1},"label":{"2012":"2012","2013":"2013"}}},',
    '"id":["Kon","Tid"],"size":[2,2],"role":{"time":["Tid"]}},',
    '"label":"Average basic salary","source":"Statistics Sweden",',
    '"value":[76400,75000.123456,null,69100],"status":{"2":".."}}}'
  )
  query <- '{"query":[{"code":"Kon","selection":{"filter":"item","values":["1","2"]}}],"response":{"format":"json-stat"}}'
  response <- structure(
    list(
      url = "https://example.test/api/v1/en/table",
      status_code = 200L,
      headers = structure(
        list("content-type" = "application/json; charset=utf-8"),
        class = c("insensitive", "list")
      ),
      content = charToRaw(api_json),
      request = structure(list(options = list(postfields = charToRaw(query))), class = "request")
    ),
    class = "response"
  )

  px_data <- pxweb_parse_response(response)
  expect_s3_class(px_data, "json")
  expect_identical(
    jsonlite::fromJSON(px_data, simplifyVector = FALSE),
    jsonlite::fromJSON(api_json, simplifyVector = FALSE)
  )
  parsed <- jsonlite::fromJSON(px_data)
  expect_identical(parsed$dataset$value, c(76400, 75000.123456, NA, 69100))
  expect_identical(parsed$dataset$dimension$size, c(2L, 2L))
  expect_identical(parsed$dataset$status, list("2" = ".."))
})
