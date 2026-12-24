#' Create a PXWEB query
#'
#' @description
#' Creates a pxweb query object from either a list with named values,
#' a json query file or json query string. See examples below.
#'
#' @param x an object to cast as a pxweb_query object.
#'
#' @seealso \code{\link{pxweb_query_as_json}}, \code{\link{pxweb_query_as_rcode}}
#'
#' @examples
#' dims <- list(
#'   Alue = c("*"),
#'   "Asuntokunnan koko" = c("*"),
#'   Talotyyppi = c("S"),
#'   Vuosi = c("*")
#' )
#' pxq1 <- pxweb_query(dims)
#'
#' json_query <- file.path(
#'   system.file(package = "pxweb"),
#'   "extdata", "examples", "json_query_example.json"
#' )
#' pxq2 <- pxweb_query(json_query)
#'
#' @export
pxweb_query <- function(x) {
  UseMethod("pxweb_query")
}

#' Create a PXWEB query selection
#'
#' @description
#' Creates a query selection for use inside a named list passed to
#' \code{\link{pxweb_query}} or \code{\link{pxweb_get}}. This is useful when a
#' PXWEB table requires an explicit API filter such as an aggregation or value
#' set filter.
#'
#' @param filter a PXWEB selection filter, for example \code{"item"},
#'   \code{"all"}, \code{"agg:_Regions 2026.agg"}, or
#'   \code{"vs:Some valueset"}.
#' @param values selected value codes for the filter.
#'
#' @return
#' A \code{pxweb_query_selection_filter} object.
#'
#' @examples
#' query <- list(
#'   alue_23_20260101 = pxweb_selection("agg:_Regions 2026.agg", "MK01"),
#'   timeperiod_y = "2025"
#' )
#'
#' pxq <- pxweb_query(query)
#'
#' @export
pxweb_selection <- function(filter = "item", values) {
  checkmate::assert_string(filter, min.chars = 1)
  checkmate::assert_character(values, min.len = 1, any.missing = FALSE)

  structure(
    list(
      filter = filter,
      values = values
    ),
    class = c("pxweb_query_selection_filter", "list")
  )
}

is_pxweb_query_selection_filter <- function(x) {
  inherits(x, "pxweb_query_selection_filter")
}

#' @rdname pxweb_query
#' @keywords internal
#' @export
pxweb_query.character <- function(x) {
  obj <- jsonlite::fromJSON(x, simplifyDataFrame = FALSE)
  if (is.character(obj)) {
    stop("jsonlite::fromJSON() cannot parse the PXWEB (JSON) query. Please check your (JSON) query.", call. = FALSE)
  }
  if ("queryObj" %in% names(obj)) {
    # JSON query files downloaded from StatFinn website have the query and
    # response nested in queryObj
    obj <- obj$queryObj
  }
  
  class(obj) <- c("pxweb_query", "list")
  assert_pxweb_query(obj, check_response_format = FALSE)
  if (tolower(obj$response$format) == "json") {
    obj$response$format <- "json"
  } else if (tolower(obj$response$format) %in% c("json-stat", "jsonstat")) {
    obj$response$format <- "json-stat"
  } else if (tolower(obj$response$format) %in% c("json-stat2")) {
    obj$response$format <- "json-stat2"
  } else if (tolower(obj$response$format) %in% pxweb_file_response_formats()) {

  } else {
    warning(paste0("'", obj$response$format, "' is not a valid query response format, set to 'json'."))
    obj$response$format <- "json"
  }
  assert_pxweb_query(obj)
  obj
}

pxweb_file_response_formats <- function() c("px", "sdmx")

#' @rdname pxweb_query
#' @keywords internal
#' @export
pxweb_query.json <- function(x) {
  pxweb_query(x = as.character(x))
}

#' @rdname pxweb_query
#' @keywords internal
#' @export
pxweb_query.pxweb_query <- function(x) {
  return(x)
}

#' @rdname pxweb_query
#' @keywords internal
#' @export
pxweb_query.list <- function(x) {
  checkmate::assert_named(x)
  obj <- list(
    query = list(),
    response = list(format = "json"),
    v2_extra_query = list(),
    v2_selection_type = character(0)
  )
  for (i in seq_along(x)) {
    value <- x[[i]]
    filter <- "item"
    selection_type <- "item"

    if (is_pxweb_query_selection_filter(value)) {
      filter <- value$filter
      value <- value$values
    } else if (is_pxweb_query_selection(value)) {
      selection_type <- value$type
      obj$v2_extra_query <- c(obj$v2_extra_query, pxweb_query_selection_extra_query(value, names(x)[i]))
      value <- value$value_codes

      if (selection_type == "all" || (inherits(x[[i]], "pxweb_query_codelist") && identical(value, "*"))) {
        filter <- "all"
      } else if (selection_type %in% c("top", "bottom")) {
        filter <- selection_type
        value <- sub("^[[:space:]]*(top|bottom)[[:space:]]*\\([[:space:]]*([0-9]+)[[:space:]]*\\)[[:space:]]*$", "\\2", value, ignore.case = TRUE)
      }
    } else if (value[1] == "*") {
      filter <- "all"
    }

    obj$query[[i]] <- list(
      code = names(x)[i],
      selection = list(
        filter = filter,
        values = value
      )
    )
    obj$v2_selection_type[[names(x)[i]]] <- selection_type
  }
  class(obj) <- c("pxweb_query", "list")
  assert_pxweb_query(obj)
  obj
}

#' @rdname pxweb_query
#' @keywords internal
#' @export
pxweb_query.response <- function(x) {
  if (is.null(x$request$options$postfields)) {
    return(NULL)
  }
  postfields <- readBin(x$request$options$postfields, what = "character")
  obj <- try(jsonlite::fromJSON(postfields, simplifyDataFrame = FALSE), silent = TRUE)
  if (!inherits(obj, "try-error") && "selection" %in% names(obj) && !"query" %in% names(obj)) {
    return(NULL)
  }
  pxweb_query(x = postfields)
}


#' @rdname pxweb_query
#' @keywords internal
#' @export
pxweb_query.pxweb_explorer <- function(x) {
  checkmate::assert_true(pxe_position_is_full_query(x))
  md_ch <- pxe_metadata_choices(x)
  mdo <- pxe_pxobj_at_position(x)
  mdo_vnm <- pxweb_metadata_dim(mdo)

  obj <- list()
  for (i in seq_along(mdo$variables)) {
    var_nm <- mdo$variables[[i]]$code
    if (md_ch[[var_nm]][1] == "eliminate") {
      next
    }
    obj[[var_nm]] <- mdo$variables[[i]]$values[md_ch[[var_nm]]]
  }
  pxq <- pxweb_query(obj)
  pxweb_validate_query_with_metadata(pxq, mdo)
  pxq
}

#' Assert a pxweb_query object
#'
#' @param x an object to assert conferms to the structure of an pxweb_query object.
#'
#' @keywords internal
assert_pxweb_query <- function(x, check_response_format = TRUE) {
  checkmate::assert_class(x, c("pxweb_query", "list"), .var.name = "pxweb_query")
  checkmate::assert_names(names(x), must.include = c("query", "response"), .var.name = "names(pxweb_query)")
  checkmate::assert_names(names(x$response), must.include = c("format"))
  if (check_response_format) {
    checkmate::assert_choice(x$response$format, c("json", "json-stat", "json-stat2", pxweb_file_response_formats()))
  }


  checkmate::assert_named(x$query, "unnamed")
  for (i in seq_along(x$query)) {
    checkmate::assert_character(x$query[[i]]$code, any.missing = FALSE, min.len = 1)
    checkmate::assert_names(names(x$query[[i]]$selection), must.include = c("filter", "values"))
    checkmate::assert_character(x$query[[i]]$selection$filter, len = 1, any.missing = FALSE)
    checkmate::assert_character(x$query[[i]]$selection$values)
    checkmate::assert_named(x$query[[i]]$selection$values, type = "unnamed")
  }

  # Assert filter values
  for (i in seq_along(x$query)) {
    filter_aggr <- FALSE
    if (grepl(x = x$query[[i]]$selection$filter, "^[Vv]s:.*")) {
      filter_aggr <- TRUE
    }
    if (grepl(x = x$query[[i]]$selection$filter, "^[Aa]gg:.*")) {
      filter_aggr <- TRUE
    }
    if (!filter_aggr) {
      checkmate::assert_choice(x$query[[i]]$selection$filter, choices = c("item", "all", "top", "bottom", "agg:[aggregated values]", "vs:[other value set]"))
      if (x$query[[i]]$selection$filter %in% c("all", "top", "bottom")) {
        checkmate::assert_character(x$query[[i]]$selection$values, len = 1, .var.name = paste0("x$query[[", i, "]]$selection$values"))
      }
    }
  }
}



#' @export
print.pxweb_query <- function(x, ...) {
  cat("PXWEB QUERY\n")
  cat("query:\n")
  for (i in seq_along(x$query)) {
    cat(" [[", i, "]] ", x$query[[i]]$code, " (", x$query[[i]]$selection$filter, "):\n", sep = "")
    cat("   ", paste(x$query[[i]]$selection$values, collapse = ", "), "\n", sep = "")
  }
  if (x$response$format == "json-stat") {
    cat("return: json-stat\n")
  }
}



#' Validate a \code{pxweb_query} with a \code{pxweb_metadata} object
#'
#' @details
#' Validate a query with a metadata object to asses that the query can be used to
#' query the table.
#'
#' @param pxq a \code{pxweb_query} object.
#' @param pxmd a \code{pxweb_metadata} object.
#'
#' @examples
#' \dontrun{
#' url <- "https://api.scb.se/OV0104/v1/doris/sv/ssd/BE/BE0101/BE0101A/BefolkningNy"
#' json_query <- file.path(
#'   system.file(package = "pxweb"),
#'   "extdata", "examples", "json_query_example.json"
#' )
#' pxq <- pxweb_query(json_query)
#' pxweb_validate_query_with_metadata(pxq, pxweb_get(url))
#' }
#'
#' @export
pxweb_validate_query_with_metadata <- function(pxq, pxmd) {
  checkmate::assert_class(pxq, "pxweb_query")
  checkmate::assert_class(pxmd, "pxweb_metadata")

  pxweb_metadata_variables <- unlist(lapply(pxmd$variables, function(x) x$code))
  query_variables <- character(length(pxq$query))
  for (i in seq_along(pxq$query)) {
    query_variables[i] <- pxq$query[[i]]$code
    pxweb_query_variable_code <- pxq$query[[i]]$code
    checkmate::assert_choice(pxweb_query_variable_code, choices = pxweb_metadata_variables)
    if (tolower(pxq$query[[i]]$selection$filter) == "item" && !pxweb_query_v2_has_codelist(pxq, pxweb_query_variable_code)) {
      pxweb_query_variable_values <- pxq$query[[i]]$selection$values
      meta_idx <- which(pxweb_metadata_variables %in% pxweb_query_variable_code)
      pxweb_metadata_variable_values <- pxmd$variables[[meta_idx]]$values
      if (!is.null(pxweb_metadata_variable_values)) {
        checkmate::assert_subset(pxweb_query_variable_values, choices = pxweb_metadata_variable_values, .var.name = pxq$query[[i]]$code)
      }
    }
  }
  mandatory_variables <- character(0)
  for (i in seq_along(pxmd$variables)) {
    if (!pxmd$variables[[i]]$elimination) {
      mandatory_variables <- c(mandatory_variables, pxmd$variables[[i]]$code)
    }
  }
  if (!all(mandatory_variables %in% query_variables)) {
    mandatory_variables_missing <- mandatory_variables[!mandatory_variables %in% query_variables]
    stop("Mandatory variable(s) '", paste0(mandatory_variables_missing, collapse = "', '"), "' is missing in the query.", call. = FALSE)
  }
}


#' Add and remove metadata to query
#'
#' @details
#' Add metadata values to variables with a query with filter "all".
#'
#' @param pxq a \code{pxweb_query} object.
#' @param pxmd a \code{pxweb_metadata} object.
#'
#' @keywords internal
pxweb_add_metadata_to_query <- function(pxq, pxmd) {
  checkmate::assert_class(pxq, "pxweb_query")
  checkmate::assert_class(pxmd, "pxweb_metadata")

  # Set values to filter "all"
  pxweb_metadata_variables <- unlist(lapply(pxmd$variables, function(x) x$code))
  for (i in seq_along(pxq$query)) {
    pxweb_query_variable_code <- pxq$query[[i]]$code
    checkmate::assert_choice(pxweb_query_variable_code, choices = pxweb_metadata_variables)
    meta_idx <- which(pxweb_metadata_variables %in% pxweb_query_variable_code)
    if (identical(pxweb_query_v2_selection_type(pxq, pxweb_query_variable_code), "latest")) {
      pxq$query[[i]]$selection$values <- utils::tail(pxmd$variables[[meta_idx]]$values, 1)
      pxq$query[[i]]$selection$filter <- "item"
    }
    if (tolower(pxq$query[[i]]$selection$filter) == "all" && !pxweb_query_v2_has_codelist(pxq, pxweb_query_variable_code)) {
      px_pattern <- pxweb_wildcard_regex(pxq$query[[i]]$selection$values)
      meta_data_values <- pxmd$variables[[meta_idx]]$values
      if (!is.null(meta_data_values)) {
        meta_data_values <- meta_data_values[grepl(x = meta_data_values, pattern = px_pattern)]
        pxq$query[[i]]$selection$values <- meta_data_values
        pxq$query[[i]]$selection$filter <- "item"
      }
    }
  }

  assert_pxweb_query(pxq)
  pxq
}

#' Convert a PXWEB "all" filter wildcard to a regular expression
#'
#' @details
#' In the PXWEB API, \code{*} in an "all" selection matches any sequence of
#' characters, including none, and the pattern must match the whole value
#' code. For example, \code{"01*"} matches \code{"01"} and \code{"0114"}, and
#' \code{"*1"} matches codes ending in \code{"1"}. All other characters are
#' matched literally.
#'
#' @param x a wildcard pattern.
#'
#' @return a regular expression.
#'
#' @keywords internal
pxweb_wildcard_regex <- function(x) {
  checkmate::assert_string(x)
  x <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
  x <- gsub("\\\\\\*", ".*", x)
  paste0("^", x, "$")
}

#' @rdname pxweb_add_metadata_to_query
#' @keywords internal
pxweb_remove_metadata_from_query <- function(pxq, pxmd) {
  checkmate::assert_class(pxq, "pxweb_query")
  checkmate::assert_class(pxmd, "pxweb_metadata")

  # set full queries to all *
  pxweb_metadata_variables <- unlist(lapply(pxmd$variables, function(x) x$code))
  for (i in seq_along(pxq$query)) {
    query_size <- length(pxq$query[[i]]$selection$values)
    pxweb_query_variable_code <- pxq$query[[i]]$code
    meta_data_size <- length(pxmd$variables[[which(pxweb_metadata_variables %in% pxweb_query_variable_code)]]$values)
    if (query_size >= meta_data_size & query_size > 1 && !pxweb_query_v2_has_codelist(pxq, pxweb_query_variable_code)) {
      pxq$query[[i]]$selection$filter <- "all"
      pxq$query[[i]]$selection$values <- "*"
    }
  }
  assert_pxweb_query(pxq)
  pxq
}

#' Compute the dimension of the query
#'
#' @param pxq a \code{pxweb_query} object.
#'
#' @keywords internal
pxweb_query_dim <- function(pxq) {
  checkmate::assert_class(pxq, "pxweb_query")
  dim_res <- numeric(length(pxq$query))
  for (i in seq_along(pxq$query)) {
    names(dim_res)[i] <- pxq$query[[i]]$code
    if (tolower(pxq$query[[i]]$selection$filter) == "top") {
      dim_res[i] <- as.numeric(pxq$query[[i]]$selection$values)
    } else if (tolower(pxq$query[[i]]$selection$filter) == "bottom") {
      dim_res[i] <- as.numeric(pxq$query[[i]]$selection$values)
    } else if (tolower(pxq$query[[i]]$selection$filter) == "all") {
      if (!pxweb_query_v2_has_codelist(pxq, pxq$query[[i]]$code)) {
        warning("Cannot compute the dimension for a variable with filter 'all', set to 1.", call. = FALSE)
      }
      dim_res[i] <- 1
    } else {
      dim_res[i] <- length(pxq$query[[i]]$selection$values)
    }
  }
  dim_res
}


#' Get query filter
#'
#' @param pxq a \code{pxweb_query} object.
#'
#' @return query variable selection values as a named list of character vectors.
#'
#' @keywords internal
pxweb_query_values <- function(pxq) {
  checkmate::assert_class(pxq, "pxweb_query")
  res <- lapply(pxq$query, function(x) x$selection$values)
  names(res) <- unlist(lapply(pxq$query, function(x) x$code))
  res
}


#' Get query values
#'
#' @param pxq a \code{pxweb_query} object.
#'
#' @return query variable selection filters as a named character vector.
#'
#' @keywords internal
pxweb_query_filter <- function(pxq) {
  checkmate::assert_class(pxq, "pxweb_query")
  res <- unlist(lapply(pxq$query, function(x) x$selection$filter))
  names(res) <- unlist(lapply(pxq$query, function(x) x$code))
  res
}

#' Get PXWEB API v2 extra query parameters.
#'
#' Returns the extra URL query parameters attached to a \code{pxweb_query} by
#' v2 selection helpers, for example aggregation and valueset codelists.
#'
#' @param pxq a \code{pxweb_query} object.
#'
#' @return
#' A named list of extra v2 query parameters, such as
#' \code{codelist[Variable]} and \code{outputValues[Variable]}.
#'
#' @keywords internal
pxweb_query_v2_extra_query <- function(pxq) {
  checkmate::assert_class(pxq, "pxweb_query")
  extra_query <- pxq$v2_extra_query
  if (is.null(extra_query)) {
    return(list())
  }
  extra_query
}

pxweb_query_v2_selection_type <- function(pxq, variable_code) {
  checkmate::assert_class(pxq, "pxweb_query")
  checkmate::assert_string(variable_code, min.chars = 1)
  selection_type <- pxq$v2_selection_type[[variable_code]]
  if (is.null(selection_type)) {
    return(NULL)
  }
  selection_type
}

pxweb_query_v2_has_codelist <- function(pxq, variable_code) {
  checkmate::assert_class(pxq, "pxweb_query")
  checkmate::assert_string(variable_code, min.chars = 1)
  !is.null(pxweb_query_v2_extra_query(pxq)[[paste0("codelist[", variable_code, "]")]])
}


#' Convert a \code{pxweb_query} object to a \code{json} string
#'
#' @param pxq a \code{pxweb_query} object.
#' @param ... further argument to \code{jsonlite::toJSON()}.
#'
#' @seealso \code{\link{pxweb_query}}, \code{\link{pxweb_query_as_rcode}}
#'
#' @examples
#' json_query <- file.path(
#'   system.file(package = "pxweb"),
#'   "extdata", "examples", "json_query_example.json"
#' )
#' pxq <- pxweb_query(json_query)
#' json <- pxweb_query_as_json(pxq, pretty = TRUE)
#'
#' @export
pxweb_query_as_json <- function(pxq, ...) {
  checkmate::assert_class(pxq, "pxweb_query")
  pxq <- pxq[c("query", "response")]
  pxq$response$format <- jsonlite::unbox(pxq$response$format)
  for (i in seq_along(pxq$query)) {
    pxq$query[[i]]$code <- jsonlite::unbox(pxq$query[[i]]$code)
    pxq$query[[i]]$selection$filter <- jsonlite::unbox(pxq$query[[i]]$selection$filter)
  }
  jsonlite::toJSON(pxq, ...)
}

#' Convert a \code{pxweb_query} object to a PXWEB API v2 query.
#'
#' @param pxq a \code{pxweb_query} object.
#'
#' @return
#' a \code{pxweb_query_v2} object.
#'
#' @keywords internal
pxweb_query_as_v2 <- function(pxq) {
  checkmate::assert_class(pxq, "pxweb_query")

  selection <- lapply(pxq$query, function(query_dim) {
    filter <- tolower(query_dim$selection$filter)
    values <- query_dim$selection$values

    if (filter == "top") {
      values <- paste0("top(", values, ")")
    } else if (filter == "bottom") {
      values <- paste0("bottom(", values, ")")
    } else if (!filter %in% c("item", "all")) {
      stop(
        "PXWEB API v2 query conversion does not support selection filter '",
        query_dim$selection$filter,
        "' for variable '",
        query_dim$code,
        "'. Use PXWEB API v2 helpers such as pxweb_aggregation() or ",
        "pxweb_valueset() for v2 codelists.",
        call. = FALSE
      )
    }

    list(
      variableCode = query_dim$code,
      valueCodes = as.list(values)
    )
  })

  pxweb_query_v2(list(selection = selection))
}

#' Construct a \code{pxweb_query_v2} object.
#'
#' @param x a list with a PXWEB API v2 \code{selection} body.
#'
#' @return
#' a \code{pxweb_query_v2} object.
#'
#' @keywords internal
pxweb_query_v2 <- function(x) {
  checkmate::assert_class(x, "list")
  assert_pxweb_query_v2(x)
  class(x) <- c("pxweb_query_v2", "list")
  x
}

#' Assert a \code{pxweb_query_v2} object.
#'
#' @param x an object to check.
#'
#' @keywords internal
assert_pxweb_query_v2 <- function(x) {
  checkmate::assert_class(x, "list")
  checkmate::assert_names(names(x), must.include = "selection")
  checkmate::assert_list(x$selection, min.len = 1)

  for (i in seq_along(x$selection)) {
    checkmate::assert_names(names(x$selection[[i]]), must.include = c("variableCode", "valueCodes"))
    checkmate::assert_string(x$selection[[i]]$variableCode)
    checkmate::assert_list(x$selection[[i]]$valueCodes, min.len = 1)
    checkmate::assert_character(unlist(x$selection[[i]]$valueCodes, use.names = FALSE), min.len = 1)
  }
}

#' Print a \code{pxweb_query} object as R code
#'
#' @param pxq a \code{pxweb_query} object.
#'
#' @seealso \code{\link{pxweb_query_as_json}}, \code{\link{pxweb_query}}
#'
#' @examples
#' query_file <- system.file(
#'   "extdata", "examples", "json_query_example.json", package = "pxweb"
#' )
#' pxq <- pxweb_query(query_file)
#' pxweb_query_as_rcode(pxq)
#'
#' @export
pxweb_query_as_rcode <- function(pxq) {
  checkmate::assert_class(pxq, "pxweb_query")

  res <- character(length(pxq$query))
  for (i in seq_along(pxq$query)) {
    res[i] <- paste0("\"", pxq$query[[i]]$code, "\"=c(", paste(paste0("\"", pxq$query[[i]]$selection$values, "\""), collapse = ","), ")")
    if (i == 1) {
      res[i] <- paste0("  list(", res[i])
    } else {
      res[i] <- paste0("       ", res[i])
    }
  }
  res[length(res)] <- paste0(res[length(res)], ")")
  if (length(res) > 1) {
    res[-length(res)] <- paste0(res[-length(res)], ",")
  }
  res <- c("pxweb_query_list <- ", res)
  cat(res, sep = "\n")
  invisible(res)
}
