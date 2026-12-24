#' Combine pxweb objects
#'
#' @param x a list with \code{pxweb} objects.
#'
#' @keywords internal
pxweb_c <- function(x) {
  checkmate::assert_class(x, "list")
  if (length(x) == 1) {
    return(x[[1]])
  }

  if (inherits(x[[1]], "pxweb_data")) {
    return(pxweb_data_c(x))
  }

  if (inherits(x[[1]], "pxweb_data_v2")) {
    return(pxweb_data_v2_c(x))
  }

  if (inherits(x[[1]], "json")) {
    return(x)
  }

  if (inherits(x[[1]], "character")) {
    fp <- unlist(x)
    fe <- file.exists(fp)
    if (all(fe)) {
      message("PXWEB API did not return JSON. Files has been stored locally (tempdir) and paths has been returned.")
      return(x)
    } else {
      stop("Files doesn't exist:\n", paste(fp[!fe], collapse = "\n"), call. = FALSE)
    }
  }

  stop("pxweb_c() not implemented for class '", class(x[[1]])[1], "'.", call. = FALSE)
}


#' Combine pxweb objects
#'
#' @param x a list with \code{pxweb} objects.
#'
#' @keywords internal
pxweb_data_c <- function(x) {
  for (i in seq_along(x)) {
    checkmate::assert_class(x[[i]], "pxweb_data")
  }
  full_pxd <- x[[1]]

  # Assert equal columns
  for (i in 2:length(x)) {
    for (j in seq_along(full_pxd$columns)) {
      checkmate::assert_set_equal(full_pxd$columns[[j]]$code, x[[i]]$columns[[j]]$code)
      checkmate::assert_set_equal(full_pxd$columns[[j]]$text, x[[i]]$columns[[j]]$text)
      checkmate::assert_set_equal(full_pxd$columns[[j]]$type, x[[i]]$columns[[j]]$type)
    }
  }

  # Add comments if not duplicated
  json_comments <- character(length(full_pxd$comments))
  for (i in seq_along(full_pxd$comments)) {
    json_comments[i] <- jsonlite::toJSON(full_pxd$comments[[i]])
  }
  for (i in 2:length(x)) {
    for (j in seq_along(x[[i]]$comments)) {
      json_new_comment <- jsonlite::toJSON(x[[i]]$comments[[j]])
      if (!(json_new_comment %in% json_comments)) json_comments <- c(json_comments, json_new_comment)
    }
  }
  full_pxd$comments <- list()
  for (i in seq_along(json_comments)) {
    full_pxd$comments[[i]] <- jsonlite::fromJSON(json_comments[i])
  }

  # Combine data
  for (i in 2:length(x)) {
    full_pxd$data <- c(full_pxd$data, x[[i]]$data)
  }

  checkmate::assert_class(full_pxd, "pxweb_data")
  full_pxd
}

#' Combine PXWEB API v2 data objects.
#'
#' @description
#' Combines a list of \code{pxweb_data_v2} JSON-stat2 data objects returned
#' from split PXWEB API v2 queries. The combined object keeps the v2 data
#' shape and rebuilds dimension indexes, labels, category notes, sizes, values
#' and cell status so it can be converted with \code{as.data.frame()} and
#' \code{pxweb_data_comments()}.
#'
#' @details
#' Dimension values and labels are taken from the batches themselves, in the
#' order they first appear. The table metadata cannot be used for this, since
#' codelist selections (aggregations and value sets) return value codes that
#' are not part of the table metadata. Cell status is stored by position in
#' JSON-stat2, so it is mapped to the position of the cell in the combined
#' object.
#'
#' @param x a list of \code{pxweb_data_v2} objects.
#'
#' @return
#' a combined \code{pxweb_data_v2} object.
#'
#' @keywords internal
pxweb_data_v2_c <- function(x) {
  for (i in seq_along(x)) {
    checkmate::assert_class(x[[i]], "pxweb_data_v2")
  }

  full_pxd <- x[[1]]
  variable_ids <- unlist(full_pxd$id, use.names = FALSE)
  for (i in seq_along(x)) {
    checkmate::assert_set_equal(unlist(x[[i]]$id, use.names = FALSE), variable_ids)
  }

  dimension_values <- list()
  dimension_labels <- list()
  dimension_notes <- list()
  for (variable_id in variable_ids) {
    values <- character(0)
    labels <- character(0)
    notes <- list()
    for (i in seq_along(x)) {
      dim <- x[[i]]$dimension[[variable_id]]
      batch_values <- pxweb_metadata_v2_values(dim)
      batch_labels <- pxweb_metadata_v2_value_texts(dim, batch_values)
      is_new <- !batch_values %in% values
      values <- c(values, batch_values[is_new])
      labels <- c(labels, batch_labels[is_new])
      batch_notes <- dim$category$note
      for (value_code in names(batch_notes)) {
        if (is.null(notes[[value_code]])) {
          notes[[value_code]] <- batch_notes[[value_code]]
        }
      }
    }
    dimension_values[[variable_id]] <- values
    dimension_labels[[variable_id]] <- labels
    dimension_notes[[variable_id]] <- notes
  }

  row_key <- function(dat) {
    do.call(paste, c(unname(as.list(dat[variable_ids])), sep = "\r"))
  }
  dfs <- lapply(x, function(batch) {
    df <- as.data.frame(batch, column.name.type = "code", variable.value.type = "code")
    df$status <- pxweb_data_v2_cell_status(batch)
    df
  })
  df <- do.call(rbind, dfs)

  full_grid <- do.call(
    expand.grid,
    c(rev(dimension_values), list(KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE))
  )
  full_grid <- full_grid[rev(names(full_grid))]
  names(full_grid) <- variable_ids

  row_idx <- match(row_key(full_grid), row_key(df))
  full_pxd$value <- df$value[row_idx]
  full_pxd$size <- as.list(as.integer(vapply(dimension_values, length, integer(1))))

  status <- df$status[row_idx]
  status_idx <- which(!is.na(status))
  if (length(status_idx) > 0) {
    full_pxd$status <- stats::setNames(as.list(status[status_idx]), as.character(status_idx - 1L))
  } else {
    full_pxd$status <- NULL
  }

  for (variable_id in variable_ids) {
    values <- dimension_values[[variable_id]]
    index <- as.list(seq_along(values) - 1L)
    names(index) <- values
    label <- as.list(dimension_labels[[variable_id]])
    names(label) <- values
    full_pxd$dimension[[variable_id]]$category$index <- index
    full_pxd$dimension[[variable_id]]$category$label <- label
    if (length(dimension_notes[[variable_id]]) > 0) {
      full_pxd$dimension[[variable_id]]$category$note <- dimension_notes[[variable_id]]
    }
  }

  checkmate::assert_class(full_pxd, "pxweb_data_v2")
  full_pxd
}

#' Get the status of each cell in a PXWEB API v2 data object.
#'
#' @description
#' JSON-stat2 stores cell status either as an object keyed by the zero-based
#' cell position or as an array aligned with \code{value}. This returns one
#' status string (or \code{NA}) per cell.
#'
#' @param x a \code{pxweb_data_v2} object.
#'
#' @return
#' a character vector with the same length as \code{x$value}.
#'
#' @keywords internal
pxweb_data_v2_cell_status <- function(x) {
  n <- length(x$value)
  res <- rep(NA_character_, n)
  status <- x$status
  if (is.null(status) || length(status) == 0) {
    return(res)
  }
  status <- as.list(status)
  status_names <- names(status)
  if (is.null(status_names)) {
    status_names <- as.character(seq_along(status) - 1L)
  }
  for (i in seq_along(status)) {
    status_text <- pxweb_data_v2_note_text(status[[i]])
    status_idx <- suppressWarnings(as.integer(status_names[[i]])) + 1L
    if (is.null(status_text) || is.na(status_idx) || status_idx < 1L || status_idx > n) {
      next
    }
    res[status_idx] <- status_text
  }
  res
}
