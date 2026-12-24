#' Do a GET call to PXWEB API
#'
#' @param url a \code{pxweb} object or url that can be coherced to a \code{pxweb} object.
#' @param query a json string, json file or list object that can be coherced to a \code{pxweb_query} object.
#' @param verbose should large queries print out progress.
#' @param output_format output format for PXWEB API v2 data requests. Defaults
#'   to \code{"json-stat2"}.
#'
#' @return
#' If \code{query = NULL}, returns metadata about the API path: a
#' \code{pxweb_levels} object for API branches or a \code{pxweb_metadata}
#' object for data tables. If \code{query} is supplied, returns the parsed data
#' response, typically a \code{pxweb_data}, \code{pxweb_data_jsonstat},
#' \code{pxweb_data_jsonstat2}, or \code{pxweb_data_v2} object depending on the
#' API version and response format. File-based response formats, such as
#' \code{"px"} and \code{"sdmx"}, are written to a temporary file and the file
#' path is returned. Returns \code{NULL} if the URL host cannot be reached.
#'
#' @examples
#' \dontrun{
#' url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy"
#' px_meta_data <- pxweb_get(url)
#'
#' url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101"
#' px_levels <- pxweb_get(url)
#'
#' url <- "https://api.scb.se/OV0104/v1/doris/sv"
#' px_levels <- pxweb_get(url)
#'
#' url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy"
#' query <- file.path(
#'   system.file(package = "pxweb"),
#'   "extdata", "examples", "json_query_example.json"
#' )
#' px_data <- pxweb_get(url = url, query = query)
#'
#' # Convert to data.frame
#' as.data.frame(px_data, column.name.type = "text", variable.value.type = "text")
#'
#' # Get raw data
#' as.matrix(px_data, column.name.type = "code", variable.value.type = "code")
#'
#' # Get data comments
#' pxweb_data_comments(px_data)
#'
#' # Get jsonstat data
#' jstat <- query <- file.path(
#'   system.file(package = "pxweb"),
#'   "extdata", "examples", "json-stat_query_example.json"
#' )
#' jstat_data <- pxweb_get(url = url, query = query)
#'
#' # Get very large datasets (multiple downloads needed)
#' big_query <- file.path(
#'   system.file(package = "pxweb"),
#'   "extdata", "examples", "json_big_query_example.json"
#' )
#' px_data <- pxweb_get(url = url, query = big_query)
#' 
#' # Get json-stat2 data from StatFin using a downloaded json query
#' jstat2_url <- "https://pxdata.stat.fi/PxWeb/api/v1/en/StatFin/vaenn/139e.px"
#' jstat2_query <- file.path(
#'   system.file(package = "pxweb"),
#'   "extdata", "examples", "statfin_vaenn_139e_query.json"
#' )
#' jstat2_data <- pxweb_get(url = jstat2_url, query = jstat2_query)
#' }
#'
#' @export
pxweb_get <- function(url, query = NULL, verbose = TRUE, output_format = "json-stat2") {
  pxweb_advanced_get(url = url, query = query, verbose = verbose, output_format = output_format)
}

#' Do a GET call to PXWEB API and return a data.frame
#'
#' @details
#' The functions use will do a \code{pxweb_query} to a PXWEB \code{url} and return a \code{data.frame}.
#' This is a wrapper for the \code{pxweb_get} function.
#'
#' @seealso See \code{\link{pxweb_get}} for mor general usage and \code{\link{pxweb_query}} for details on PXWEB queries.
#'
#' @inheritParams pxweb_get
#' @inheritParams pxweb_as_data_frame
#'
#' @examples
#' \dontrun{
#' url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy"
#' query <- file.path(
#'   system.file(package = "pxweb"),
#'   "extdata", "examples", "json_query_example.json"
#' )
#' df <- pxweb_get_data(url = url, query = query)
#' }
#'
#' @export
pxweb_get_data <- function(url, query, verbose = TRUE, column.name.type = "text", variable.value.type = "text", output_format = "json-stat2") {
  if (!identical(output_format, "json-stat2")) {
    stop("pxweb_get_data() requires output_format = 'json-stat2' for PXWEB API v2 requests.", call. = FALSE)
  }
  d <- pxweb_advanced_get(url = url, query = query, verbose = verbose, output_format = output_format)
  as.data.frame(d, column.name.type = column.name.type, variable.value.type = variable.value.type)
}

#' Do a GET call to PXWEB API for advanced users
#'
#' @details
#' This function is intended for more advanced users that want to supply specific arguments in
#' \code{httr} calls or what to debug \code{httr} calls.
#'
#' \code{pxweb_get()} is a wrapper for standard use.
#'
#' @inheritParams pxweb_get
#' @param log_http_calls Should the http calls to the API be logged (for debugging reasons).
#'                       If TRUE, all calls and responses are logged and written to "log_pxweb_api_http_calls.txt" in the working directory.
#' @param pxmdo A \code{pxweb_metadata} object to use for query.
#' @param output_format output format for PXWEB API v2 data requests. Defaults
#'   to \code{"json-stat2"}.
#' @param ... Further arguments sent to \code{httr::POST} (for queries) or \code{httr::GET} (for query = \code{NULL}).
#'            If used with query, also supply a \code{pxweb_metadata} object. Otherwise the same parameters are sent to
#'            both \code{httr::POST} and \code{httr::GET}.
#'
#' @examples
#' \dontrun{
#' url <- "https://statistikdatabasen.scb.se/api/v2/tables/TAB638/metadata?lang=en"
#' metadata <- pxweb_advanced_get(url, config = httr::timeout(10))
#' metadata
#' }
#'
#' @export
pxweb_advanced_get <- function(url, query = NULL, verbose = TRUE, log_http_calls = FALSE, pxmdo = NULL, output_format = "json-stat2", ...) {
  checkmate::assert_flag(log_http_calls)
  checkmate::assert_class(pxmdo, classes = "pxweb_metadata", null.ok = TRUE)
  checkmate::assert_string(output_format, min.chars = 1)
  if (log_http_calls) {
    pxweb_http_log_on()
  }
  if(!is.pxweb(url)){
    url_parsed <- parse_url_or_fail(x = url)
    if(!has_internet(url_parsed$hostname)){
      message(no_internet_msg(url_parsed$hostname))
      return(NULL)
    }
  }

  px <- pxweb(url)
  if (!is.null(query)) {
    pxq <- pxweb_query(query)
    if (is.null(pxmdo)) {
      if (px$version == "v2") {
        pxmd <- pxweb_get(pxweb_v2_table_metadata_url(px), output_format = output_format)
      } else {
        pxmd <- pxweb_get(px)
      }
    } else {
      pxmd <- pxmdo
    }
    pxq <- pxweb_add_mandatory_variables(pxq, pxmd)
    pxq <- pxweb_add_metadata_to_query(pxq, pxmd)
    pxweb_validate_query_with_metadata(pxq, pxmd)
    pxqs <- pxweb_split_query(pxq, px, pxmd)
  } else {
    pxq <- NULL
  }

  if (is.null(pxq)) {
    px <- pxweb_add_call(px)
    r <- httr::GET(
      build_pxweb_url(px),
      pxweb_user_agent(),
      ...
    )
    pxweb_http_log_response(r)
    httr::stop_for_status(r)
    pxr <- pxweb_parse_response(x = r)
    pxr <- pxweb_metadata_add_null_values(x = pxr, px)
  } else {
    pxr <- list()
    if (length(pxqs) > 1 & verbose) {
      cat("  Downloading large query (in", length(pxqs), "batches):\n")
      pb <- utils::txtProgressBar(min = 0, max = length(pxqs), style = 3)
    }
    for (i in seq_along(pxqs)) {
      px <- pxweb_add_call(px)
      pxqs[[i]] <- pxweb_remove_metadata_from_query(pxqs[[i]], pxmd)
      if (px$version == "v2") {
        v2_request <- pxweb_v2_data_request(px, pxqs[[i]], pxmd, output_format = output_format)
        pxurl <- v2_request$url
        if (length(pxweb_query_v2_extra_query(pxqs[[i]])) > 0) {
          r <- httr::GET(
            pxurl,
            pxweb_user_agent(),
            httr::accept_json(),
            query = c(v2_request$query, pxweb_v2_data_value_codes_query(pxqs[[i]])),
            ...
          )
        } else {
          r <- httr::POST(
            pxurl,
            body = v2_request$body,
            pxweb_user_agent(),
            httr::content_type_json(),
            httr::accept_json(),
            query = v2_request$query,
            encode = "raw",
            ...
          )
        }
      } else {
        pxurl <- build_pxweb_url(px)
        r <- httr::POST(pxurl, body = pxweb_as_json(x = pxqs[[i]]), pxweb_user_agent(), ...)
      }
      pxweb_http_log_response(r)
      httr::stop_for_status(r)
      pxr[[i]] <- pxweb_parse_response(x = r)
      if (inherits(pxr[[i]], "pxweb_data_v2")) {
        pxr[[i]]$pxweb_metadata <- pxmd
        pxr[[i]]$url <- pxurl
        pxr[[i]]$time_stamp <- Sys.time()
      }
      if (length(pxqs) > 1 & verbose) {
        utils::setTxtProgressBar(pb, i)
      }
    }
    if (length(pxqs) > 1 & verbose) {
      close(pb)
    }
    pxr <- pxweb_c(pxr)
    if (inherits(pxr, "pxweb_data")) {
      pxr$pxweb_metadata <- pxmd
      pxr$url <- pxurl
      pxr$time_stamp <- Sys.time()
    }
    if (inherits(pxr, "pxweb_data_v2")) {
      pxr$pxweb_metadata <- pxmd
      pxr$url <- pxurl
      pxr$time_stamp <- Sys.time()
    }
  }
  if (log_http_calls) {
    pxweb_http_log_off()
  }
  pxr
}

#' Add values to NULL value variables in PXWEB metadata objects
#'
#' @details
#' Some metadata objects may have NULL values. In these cases the values are downloaded and added
#' to the metadata object.
#'
#' @param x an object to check if is a \code{pxweb_metadata} object to which we should add values.
#' @param px a \code{pxweb} object
#'
#' @keywords internal
pxweb_metadata_add_null_values <- function(x, px) {
  if (!inherits(x, "pxweb_metadata")) {
    return(x)
  }
  # Create minimal query
  # Check if any NULL values, if not just return the metadata
  miss_values <- unlist(lapply(lapply(x$variables, names), function(x) !"values" %in% x))
  if (!any(miss_values)) {
    return(x)
  }

  # Create minimal query with all NULL values and 1 obs per non-elimination variables
  qlist <- list()
  null_variable <- rep(FALSE, length(x$variables))
  code_variable <- character(length(x$variables))
  for (i in seq_along(x$variables)) {
    code_variable[i] <- x$variables[[i]]$code
    if (is.null(x$variables[[i]]$values)) {
      qlist[[x$variables[[i]]$code]] <- "*"
      null_variable[i] <- TRUE
      next
    }
    if (x$variables[[i]]$elimination) {
      next
    }
    qlist[[x$variables[[i]]$code]] <- x$variables[[i]]$values[1]
  }
  pxq <- pxweb_query(qlist)

  # download the values and add it to the meta-data object
  pxd <- suppressWarnings(pxweb_advanced_get(url = build_pxweb_url(px), query = pxq, verbose = FALSE, pxmdo = x))
  pxd <- as.data.frame(pxd, column.name.type = "code", variable.value.type = "code", stringsAsFactors = FALSE)

  # assert that the meta-data object is correct.
  null_idx <- which(null_variable)
  for (i in seq_along(null_idx)) {
    x$variables[[null_idx[i]]]$valueTexts <-
      x$variables[[null_idx[i]]]$values <-
      unique(pxd[[code_variable[null_idx[i]]]])
  }
  assert_pxweb_metadata(x)
  x
}


pxweb_user_agent <- function() {
  httr::user_agent("https://github.com/rOpenGov/pxweb")
}

#' Add mandatory variables to query
#'
#' @details
#' Complement queries that lack explicit requests for variables with requests for every value of these variables.
#'
#' @param pxq a \code{pxweb_query} object.
#' @param pxmd a \code{pxweb_metadata} object.
#'
#' @keywords internal
pxweb_add_mandatory_variables <- function(pxq, pxmd) {
  checkmate::assert_class(pxq, "pxweb_query")
  checkmate::assert_class(pxmd, "pxweb_metadata")

  mandatory_variables <- vapply(pxmd$variables, function(x) x$code, character(1))
  provided_variables <- vapply(pxq$query, function(x) x$code, character(1))
  eliminationable_variables <- pxweb_metadata_elimination(pxmd)
  non_eliminationable_variables <- names(eliminationable_variables)[!eliminationable_variables]

  missing_variables <- setdiff(mandatory_variables, provided_variables)
  missing_mandatory_variables <- intersect(missing_variables, non_eliminationable_variables)

  if (length(missing_mandatory_variables) > 0) {
    select_everything_template <- function(x) {
      list(
        code = x,
        selection = list(
          filter = "all",
          values = "*"
        )
      )
    }

    query_appendix <- lapply(missing_mandatory_variables, select_everything_template)
    pxq$query <- append(pxq$query, query_appendix)
    warning(sprintf(
      "Missing mandatory variable(s): %s. \nAll values are requested in query.",
      paste(paste0("'", missing_mandatory_variables, "'"), collapse = ", ")
    ), call. = FALSE)
  }
  return(pxq)
}

#' Build a PXWEB API v2 data request.
#'
#' @description
#' Creates the request pieces used to POST a query to the PXWEB API v2
#' \code{/tables/{tableId}/data} endpoint. The returned body is the v2
#' \code{selection} JSON generated from a \code{pxweb_query}; the query
#' parameters include language and output format.
#'
#' @param px a \code{pxweb} object for a PXWEB API v2 endpoint.
#' @param pxq a \code{pxweb_query} object.
#' @param pxmd a \code{pxweb_metadata} object created from v2 metadata.
#' @param output_format data output format requested from the API. Defaults to
#'   \code{"json-stat2"}.
#'
#' @return
#' a list with \code{url}, \code{body}, and \code{query} elements.
#'
#' @keywords internal
pxweb_v2_data_request <- function(px, pxq, pxmd, output_format = "json-stat2") {
  checkmate::assert_class(px, "pxweb")
  checkmate::assert_class(pxq, "pxweb_query")
  checkmate::assert_class(pxmd, "pxweb_metadata")
  checkmate::assert_string(output_format, min.chars = 1)

  list(
    url = build_pxweb_v2_table_data_url(px, pxweb_v2_table_id(px, pxmd)),
    body = pxweb_as_json(x = pxweb_query_as_v2(pxq)),
    query = c(pxweb_v2_data_query_params(px, pxmd, output_format = output_format), pxweb_query_v2_extra_query(pxq))
  )
}

#' Build PXWEB API v2 value code query parameters.
#'
#' Creates the \code{valueCodes[Variable]} URL query parameters used when a
#' split v2 request cannot send its selection in the JSON body.
#'
#' @param pxq a \code{pxweb_query} object.
#'
#' @return
#' A named list of \code{valueCodes[Variable]} query parameters, one for each
#' query dimension.
#'
#' @keywords internal
pxweb_v2_data_value_codes_query <- function(pxq) {
  checkmate::assert_class(pxq, "pxweb_query")

  query <- lapply(pxq$query, function(query_dim) {
    values <- query_dim$selection$values
    filter <- tolower(query_dim$selection$filter)
    if (filter %in% c("top", "bottom")) {
      values <- paste0(filter, "(", values, ")")
    }
    stats::setNames(
      list(paste(values, collapse = ",")),
      paste0("valueCodes[", query_dim$code, "]")
    )
  })
  do.call(c, query)
}
