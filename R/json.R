#' Answers and records as JSON
#'
#' Answers travel to the course server, and records come back from it, as
#' JSON in one encoding that keeps what R needs to rebuild them: the type of
#' each vector, the levels of factors, the dimensions and the row and column
#' names of matrices, the columns and row names of data frames. `to_json()`
#' encodes a value and `from_json()` decodes it: a value made of the parts
#' below comes back unchanged, numbers to the last bit, but for the
#' exceptions listed at the end.
#'
#' The encoding is a JSON object with two members: `format`, the string
#' `"aetherworks/1"`, and `value`, the encoded value. An encoded value is an
#' object whose member `class` says what it holds:
#'
#' - `"null"`: `NULL`, with no other member.
#' - `"vector"`: an atomic vector. `type` is `"logical"`, `"integer"`,
#'   `"double"` or `"character"`; `values` is an array, with `null` for `NA`;
#'   `names` is an array of strings, or `null`.
#' - `"factor"`: `levels` and `values` are arrays of strings (the labels of
#'   the values, `null` for `NA`); `ordered` is `true` or `false`; `names` as
#'   for a vector.
#' - `"matrix"`: `type` as for a vector; `dim`, the numbers of rows and
#'   columns; `values`, in column order (the order in which R stores a
#'   matrix); `rownames` and `colnames`, arrays of strings, or `null`.
#' - `"array"`: an array of one or more than two dimensions. `type` as for
#'   a vector; `dim`, the extents; `values`, in the order in which R stores
#'   them (the first index fastest); `dimnames`, an encoded list, or `null`.
#' - `"data.frame"`: `names`, the column names; `columns`, an array of
#'   encoded values, one per column; `rownames`, an array of strings, or
#'   `null` for the row names `1, 2, ..., n`.
#' - `"list"`: `names`, an array of strings, or `null`; `values`, an array of
#'   encoded values.
#'
#' Numbers are written with 17 significant digits, which is enough for a
#' double to be read back exactly. The exceptions:
#'
#' - `NaN` and infinite numbers are written `null` and read back as `NA`.
#' - Classes other than factors and data frames are dropped: a matrix of
#'   loadings returned by [stats::factanal()] travels as a plain matrix, and a
#'   tibble as a data frame. Other attributes are dropped too.
#' - Row names of a data frame other than `1, 2, ..., n` are read back as
#'   strings.
#' - Other values cannot be encoded: functions, environments, complex
#'   numbers, raw bytes.
#'
#' @param x A value made of atomic vectors, factors, matrices, data frames
#'   and lists.
#' @param json A string, JSON in the encoding above: the text itself, never
#'   the path of a file nor an address, which are refused.
#' @returns `to_json()` returns a string (of class `json`). `from_json()`
#'   returns the decoded value.
#' @seealso [aw_submit()], which sends answers in this encoding.
#' @keywords internal
#' @export
#' @examples
#' scores <- matrix(c(0.1, 0.5, 0.9, 0.2), 2,
#'   dimnames = list(c("s001", "s002"), c("phlogiston", "sal"))
#' )
#' answer <- list(scores = scores, count = 2L)
#' json <- to_json(answer)
#' json
#' identical(from_json(json), answer)
#' # the records of the server come back with their types, factors included
#' sheet <- canon_data("week1")
#' identical(from_json(to_json(sheet)), sheet)
to_json <- function(x) {
  jsonlite::toJSON(
    list(format = "aetherworks/1", value = encode_value(x)),
    auto_unbox = TRUE, digits = I(17), na = "null", null = "null"
  )
}

#' @rdname to_json
#' @export
from_json <- function(json) {
  if (is.raw(json)) json <- rawToChar(json)
  if (!is.character(json) || length(json) != 1 || is.na(json)) {
    stop("`json` must be a single string.", call. = FALSE)
  }
  parsed <- tryCatch(
    jsonlite::parse_json(json, simplifyVector = TRUE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE),
    error = function(e) stop("The text is not valid JSON.", call. = FALSE)
  )
  if (!is.list(parsed) || !identical(parsed$format, "aetherworks/1") || is.null(parsed$value)) {
    stop("The JSON is not in the aetherworks encoding (`format` must be \"aetherworks/1\").", call. = FALSE)
  }
  decode_value(parsed$value)
}

#' Encode a value as a list ready for JSON
#' @param x A value (see [to_json()]).
#' @returns A list: `class` and the members of that class.
#' @noRd
encode_value <- function(x) {
  if (is.null(x)) {
    return(list(class = "null"))
  }
  if (is.data.frame(x)) {
    rn <- rownames(x)
    return(list(
      class = "data.frame",
      names = I(names(x)),
      columns = lapply(unname(as.list(x)), encode_value),
      rownames = if (identical(rn, as.character(seq_len(nrow(x))))) NULL else I(rn)
    ))
  }
  if (is.factor(x)) {
    return(list(
      class = "factor", levels = I(levels(x)), values = I(as.character(x)),
      ordered = is.ordered(x), names = if (is.null(names(x))) NULL else I(names(x))
    ))
  }
  if (is.atomic(x)) {
    type <- atomic_type(x)
    d <- dim(x)
    if (is.null(d)) {
      return(list(
        class = "vector", type = type, values = I(as.vector(x)),
        names = if (is.null(names(x))) NULL else I(names(x))
      ))
    }
    if (length(d) != 2) {
      return(list(
        class = "array", type = type, dim = I(as.integer(d)), values = I(as.vector(x)),
        dimnames = if (is.null(dimnames(x))) NULL else encode_value(dimnames(x))
      ))
    }
    dn <- dimnames(x)
    return(list(
      class = "matrix", type = type, dim = I(as.integer(d)), values = I(as.vector(x)),
      rownames = if (is.null(dn[[1]])) NULL else I(dn[[1]]),
      colnames = if (is.null(dn[[2]])) NULL else I(dn[[2]])
    ))
  }
  if (is.list(x)) {
    return(list(
      class = "list", names = if (is.null(names(x))) NULL else I(names(x)),
      values = lapply(unname(x), encode_value)
    ))
  }
  stop(sprintf("Cannot encode a value of type `%s`.", typeof(x)), call. = FALSE)
}

#' The type of an atomic vector in the encoding
#' @param x An atomic vector.
#' @returns `"logical"`, `"integer"`, `"double"` or `"character"`; an error
#'   for other types.
#' @noRd
atomic_type <- function(x) {
  type <- typeof(x)
  if (!type %in% c("logical", "integer", "double", "character")) {
    stop(sprintf("Cannot encode a vector of type `%s`.", type), call. = FALSE)
  }
  type
}

#' Decode a value parsed from JSON
#' @param v A list, an encoded value as parsed by jsonlite.
#' @returns The value.
#' @noRd
decode_value <- function(v) {
  if (!is.list(v) || !is.character(v$class) || length(v$class) != 1) {
    stop("Each encoded value must be an object with a `class`.", call. = FALSE)
  }
  switch(v$class,
    null = NULL,
    vector = {
      x <- as_type(v$values, v$type)
      if (!is.null(v$names)) names(x) <- as_strings(v$names, length(x), "names")
      x
    },
    factor = {
      levels <- as_strings(v$levels, NULL, "levels")
      x <- factor(as_type(v$values, "character"), levels = levels, ordered = isTRUE(v$ordered))
      if (!is.null(v$names)) names(x) <- as_strings(v$names, length(x), "names")
      x
    },
    matrix = {
      d <- as_type(v$dim, "integer")
      if (length(d) != 2 || anyNA(d) || any(d < 0)) {
        stop("A matrix needs `dim`, two counts.", call. = FALSE)
      }
      values <- as_type(v$values, v$type)
      if (length(values) != prod(d)) {
        stop("A matrix needs `dim[1] * dim[2]` values.", call. = FALSE)
      }
      rn <- if (is.null(v$rownames)) NULL else as_strings(v$rownames, d[1], "rownames")
      cn <- if (is.null(v$colnames)) NULL else as_strings(v$colnames, d[2], "colnames")
      dn <- if (is.null(rn) && is.null(cn)) NULL else list(rn, cn)
      matrix(values, d[1], d[2], dimnames = dn)
    },
    array = {
      d <- as_type(v$dim, "integer")
      if (!length(d) || anyNA(d) || any(d < 0)) {
        stop("An array needs `dim`, one count per dimension.", call. = FALSE)
      }
      values <- as_type(v$values, v$type)
      if (length(values) != prod(d)) {
        stop("An array needs `prod(dim)` values.", call. = FALSE)
      }
      dn <- if (is.null(v$dimnames)) NULL else decode_value(v$dimnames)
      if (!is.null(dn) && (!is.list(dn) || length(dn) != length(d))) {
        stop("The `dimnames` of an array must be a list with one entry per dimension.", call. = FALSE)
      }
      array(values, d, dimnames = dn)
    },
    data.frame = {
      columns <- lapply(as_list(v$columns), decode_value)
      names(columns) <- as_strings(v$names, length(columns), "names")
      n <- if (length(columns)) NROW(columns[[1]]) else length(v$rownames)
      if (any(vapply(columns, NROW, 1L) != n)) {
        stop("The columns of a data frame must have the same length.", call. = FALSE)
      }
      rn <- if (is.null(v$rownames)) seq_len(n) else as_strings(v$rownames, n, "rownames")
      structure(columns, class = "data.frame", row.names = rn)
    },
    list = {
      x <- lapply(as_list(v$values), decode_value)
      if (!is.null(v$names)) names(x) <- as_strings(v$names, length(x), "names")
      x
    },
    stop(sprintf("Unknown class `%s` in the encoding.", v$class), call. = FALSE)
  )
}

#' Coerce parsed JSON values to an atomic type
#' @param x Values as parsed by jsonlite: an atomic vector, or an empty list
#'   for an empty array.
#' @param type `"logical"`, `"integer"`, `"double"` or `"character"`.
#' @returns A vector of that type.
#' @noRd
as_type <- function(x, type) {
  if (!is.character(type) || length(type) != 1 ||
    !type %in% c("logical", "integer", "double", "character")) {
    stop("A vector needs a `type`: logical, integer, double or character.", call. = FALSE)
  }
  if (is.null(x) || (is.list(x) && !length(x))) {
    return(vector(type, 0))
  }
  if (!is.atomic(x)) {
    stop("The values of a vector must be an array of scalars.", call. = FALSE)
  }
  ok <- switch(type,
    logical = is.logical(x),
    integer = is.logical(x) || (is.numeric(x) && all(is.na(x) | x == round(x))),
    double = is.logical(x) || is.numeric(x),
    character = is.logical(x) || is.character(x)
  )
  if (!ok || (is.logical(x) && type != "logical" && !all(is.na(x)))) {
    stop(sprintf("The values do not match their type `%s`.", type), call. = FALSE)
  }
  storage.mode(x) <- type
  x
}

#' Read an array of strings of a given length
#' @param x Parsed values.
#' @param n The expected length, or `NULL` for any.
#' @param what The member's name, for the error message.
#' @returns A character vector.
#' @noRd
as_strings <- function(x, n, what) {
  x <- as_type(x, "character")
  if (!is.null(n) && length(x) != n) {
    stop(sprintf("`%s` has %d strings for %d values.", what, length(x), n), call. = FALSE)
  }
  x
}

#' An array of encoded values as a list
#' @param x Parsed values: a list, or `NULL` for an empty array.
#' @returns A list.
#' @noRd
as_list <- function(x) {
  if (is.null(x)) {
    return(list())
  }
  if (!is.list(x)) {
    stop("Expected an array of encoded values.", call. = FALSE)
  }
  x
}
