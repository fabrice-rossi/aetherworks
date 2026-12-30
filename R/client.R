#' Connect to the course server
#'
#' The course server holds each student's own world. It sends its records,
#' scores your answers and counts your attempts. `aw_connect()` gives the
#' session the server's address and your token, which the instructor sends
#' you. [aw_data()], [aw_submit()], [aw_purse()] and [aw_reading()] then use
#' them.
#'
#' The functions whose names start with `aw_` are those that talk to the
#' server: they act on your own world, which it knows by your token. All the
#' other functions run on your computer, without a connection.
#'
#' The address and the token are kept in two options, `aetherworks.url` and
#' `aetherworks.token`. When an option is not set, the functions read the
#' environment variables `AETHERWORKS_URL` and `AETHERWORKS_TOKEN` instead.
#' Setting these in your `~/.Renviron` file (`usethis::edit_r_environ()`
#' opens it) connects every session and keeps the token out of your scripts.
#' Your token is yours alone: never share it, nor commit it to a repository.
#'
#' @param url The address of the server, for instance
#'   `"https://aetherworks.example.org"`. An address in `http://` is refused,
#'   since it would send your token in clear, but for a server on your own
#'   computer.
#' @param token Your token: 32 hexadecimal characters.
#' @param check Whether to check the address and the token by reading your
#'   attempts on the server.
#' @returns The previous values of the two options, invisibly: give them to
#'   [options()] to restore them.
#' @seealso [aw_purse()], [aw_submit()], [aw_data()].
#' @export
#' @examples
#' # store an address and a token for this session, without calling the server
#' old <- aw_connect("https://aetherworks.example.org", strrep("0", 32), check = FALSE)
#' getOption("aetherworks.url")
#' options(old)
aw_connect <- function(url, token, check = TRUE) {
  url <- check_url(url)
  token <- check_token(token)
  old <- options(aetherworks.url = url, aetherworks.token = token)
  if (check) {
    ok <- FALSE
    on.exit(if (!ok) options(old), add = TRUE)
    aw_purse()
    ok <- TRUE
  }
  invisible(old)
}

#' Submit an answer to an exercise
#'
#' The server scores the answer against the truth of your own world. It
#' returns the score, rounded to two decimals, one line of feedback and the
#' number of attempts left. Each exercise allows a few attempts (three
#' unless the instructor says otherwise) until its deadline, and the last
#' one counts. An answer that the server cannot read is refused without
#' using an attempt: a missing component, a wrong number of rows, a column
#' named neither after an essence of the pool nor `binding`.
#'
#' The answer travels in the JSON encoding of [to_json()], which keeps the
#' row and column names of matrices.
#'
#' @param exercise The exercise, for instance `"week1"`.
#' @param answer A list with the components the exercise asks for, which
#'   the exercise of the week describes. Week 1: `list(loadings = L, scores
#'   = S)`, where `L` is a matrix with one row per trait and `S` a matrix
#'   with one row per ingredient, in the order of the cabinet; both have
#'   one column per factor, named after an essence of [essence_pool()], or
#'   `binding` for the bound share. Week 2:
#'   `list(coords = X, angle = theta, order = o)`, where `X` is a matrix
#'   with two columns and one row per reading of the series, `theta` gives
#'   one angle per reading, in radians, and `o` names the essences of the
#'   world in the order of its wheel: the essences of [essence_pool()] that the
#'   ingredients carry, and the elusive ones as `"elusive1"`,
#'   `"elusive2"`. Week 3: `list(clusters = C)`, where `C` is a data frame
#'   with one row per ingredient of the purchase, the new ones included: its
#'   `id` and its `cluster`, a number or a name. The labels of the clusters
#'   are yours, and the same label in two collections means nothing.
#'   Week 4: `list(clusters = C)` too, with one row per bottle; the cluster
#'   `0` is for sludge, and any other label for a potion. Week 5:
#'   `list(suspects = S)`, where `S` is a data frame with one row per
#'   consignment: its `id`; its `suspicion`, a number, the larger the more
#'   suspect; `open`, `TRUE` for each crate you would open; and `kind`, the
#'   fraud you expect in a crate to open, `"cut"`, `"swapped"` or
#'   `"mispriced"` (`NA` for the others). The briefs of the homework and of
#'   its epilogue describe their answers.
#' @returns An object of class `aw_submission`, printed on one line: a list
#'   with `exercise`, `score`, `feedback` and `attempts_left`.
#' @seealso [aw_connect()], [aw_purse()].
#' @export
#' @examples
#' # an answer to week 1, from a quick principal component analysis of a
#' # few traits of the canonical cabinet
#' cabinet <- canon_data("week1")
#' traits <- c("density", "hardness", "porosity", "lustre", "flammability")
#' pca <- prcomp(cabinet[traits], scale. = TRUE)
#' essences <- c("ferrum", "sal")
#' loadings <- pca$rotation[, 1:2]
#' scores <- pca$x[, 1:2]
#' colnames(loadings) <- colnames(scores) <- essences
#' answer <- list(loadings = loadings, scores = scores)
#' # what travels to the server
#' substr(to_json(answer), 1, 80)
#' \dontrun{
#' # once connected (see aw_connect()), score it on your own world
#' aw_submit("week1", answer)
#' }
aw_submit <- function(exercise, answer) {
  exercise <- check_name(exercise, "exercise")
  if (!is.list(answer) || is.data.frame(answer) || is.null(names(answer)) || any(!nzchar(names(answer)))) {
    stop("`answer` must be a list with named components.", call. = FALSE)
  }
  body <- to_json(answer)
  out <- server_request(paste0("submit/", exercise), body = body)
  structure(
    list(
      exercise = exercise, score = out$score, feedback = out$feedback,
      attempts_left = out$attempts_left
    ),
    class = "aw_submission"
  )
}

#' @export
print.aw_submission <- function(x, ...) {
  cat(sprintf(
    "%s: score %s. %s (%d attempt%s left)\n", x$exercise, format(as.numeric(x$score), nsmall = 2),
    x$feedback, x$attempts_left, if (x$attempts_left == 1) "" else "s"
  ))
  invisible(x)
}

#' Ask for readings of the aetheroscope
#'
#' Some records of your own world hold items that an aetheroscope can still
#' read, but only a few times: the sheet of the exercise says which items,
#' and how many readings you have. `aw_reading()` asks the course server for
#' the readings of the items that you choose.
#'
#' An item that you have read stays read: asking for it again gives the same
#' reading and uses nothing, so a script can be run as often as needed. A
#' request for more readings than you have left is refused and uses nothing,
#' and so is a request for an item that does not exist.
#'
#' @param id The ids of the items to read, as their record gives them.
#'   Without it, the function returns every reading that you have asked for
#'   so far.
#' @param record The record that holds them, the homework's by default.
#' @returns A data frame with one row per item, in the order asked: its `id`,
#'   then one column per channel of the aetheroscope, as in the heating
#'   series of [canon_data()]. A message tells how many readings are left.
#' @seealso [aw_connect()], [aw_data()], [canon_aetheroscope()].
#' @export
#' @examples
#' # the readings come from the course server: connect first (see aw_connect())
#' \dontrun{
#' aw_reading(c("brew_0001", "brew_0002"))
#' # all those asked for so far
#' aw_reading()
#' }
#' # without a connection, it says how to connect
#' old <- options(aetherworks.url = NULL, aetherworks.token = NULL)
#' if (!nzchar(Sys.getenv("AETHERWORKS_TOKEN"))) try(aw_reading("brew_0001"))
#' options(old)
aw_reading <- function(id = NULL, record = "homework") {
  record <- check_name(record, "record")
  if (!is.null(id)) {
    if (is.factor(id)) id <- as.character(id)
    if (!is.character(id) || !length(id) || anyNA(id)) {
      stop("`id` must be the names of the items to read.", call. = FALSE)
    }
  }
  body <- to_json(list(items = unique(id)))
  out <- from_json(server_request(paste0("reading/", record), body = body, parse = FALSE))
  message(sprintf("%d of %d readings left.", out$left, out$allowed))
  if (is.null(id)) {
    return(out$readings)
  }
  readings <- out$readings[match(id, out$readings$id), , drop = FALSE]
  rownames(readings) <- NULL
  readings
}

#' Your attempts, your scores and the deadlines
#'
#' Reads on the course server, for each exercise of the course, when it
#' opens, its deadline, the attempts used and left, and the score of your
#' last attempt, which is the one that counts.
#'
#' @returns An object of class `aw_purse`: a list with `student`; `crowns`,
#'   the money of your purse, 0 when the course gives none, and printed only
#'   when there is some; and `exercises`, a data frame with one row per
#'   exercise: `exercise`, its name; `unlock` and `deadline`, when it opens
#'   and closes, as strings; `open`, whether its record can be read; `closed`,
#'   whether its deadline has passed; `attempts`, the number of attempts that
#'   it allows; `used` and `left`, how many of them you have used and how many
#'   remain; and `score`, that of the last attempt, `NA` before the first one.
#'   The record of a closed exercise can still be read, but the server takes
#'   no more answers to it.
#' @seealso [aw_connect()], [aw_submit()].
#' @export
#' @examples
#' # the attempts come from the course server: connect first (see aw_connect())
#' \dontrun{
#' aw_purse()
#' }
#' # without a connection, it says how to connect
#' old <- options(aetherworks.url = NULL, aetherworks.token = NULL)
#' if (!nzchar(Sys.getenv("AETHERWORKS_TOKEN"))) try(aw_purse())
#' options(old)
aw_purse <- function() {
  out <- server_request("purse")
  ex <- out$exercises
  exercises <- data.frame(
    exercise = vapply(ex, function(e) e$exercise, ""),
    unlock = vapply(ex, function(e) e$unlock, ""),
    deadline = vapply(ex, function(e) e$deadline, ""),
    open = vapply(ex, function(e) isTRUE(e$open), TRUE),
    closed = vapply(ex, function(e) isTRUE(e$closed), TRUE),
    attempts = vapply(ex, function(e) as.integer(e$attempts), 1L),
    used = vapply(ex, function(e) as.integer(e$used), 1L),
    left = vapply(ex, function(e) as.integer(e$left), 1L),
    score = vapply(ex, function(e) if (length(e$score) == 1) as.numeric(e$score) else NA_real_, 1)
  )
  structure(
    list(student = out$student, crowns = out$crowns, exercises = exercises),
    class = "aw_purse"
  )
}

#' @export
print.aw_purse <- function(x, ...) {
  purse <- if (isTRUE(x$crowns > 0)) sprintf(" (%s crowns)", format(x$crowns)) else ""
  cat(sprintf("Attempts of %s%s\n", x$student, purse))
  if (nrow(x$exercises)) {
    print(x$exercises, row.names = FALSE)
  }
  invisible(x)
}

#' Send a request to the course server
#'
#' A 503 answer means that the server is restarting: the request is tried
#' again, a few times.
#' @param path The path of the endpoint, after the server's address.
#' @param body `NULL` for a GET request, or the JSON body of a POST request.
#' @param query A list of query parameters.
#' @param parse Whether to parse the JSON answer into a list.
#' @returns The parsed answer, or its text.
#' @noRd
server_request <- function(path, body = NULL, query = list(), parse = TRUE) {
  rlang::check_installed("httr2", reason = "to talk to the course server.")
  conn <- server_connection()
  req <- httr2::request(conn$url) |>
    httr2::req_url_path_append(path) |>
    httr2::req_auth_bearer_token(conn$token) |>
    httr2::req_user_agent(paste0("aetherworks/", utils::packageVersion("aetherworks"))) |>
    httr2::req_timeout(120) |>
    httr2::req_retry(max_tries = 6, is_transient = function(resp) httr2::resp_status(resp) == 503) |>
    httr2::req_error(is_error = function(resp) FALSE)
  if (length(query)) {
    req <- httr2::req_url_query(req, !!!query)
  }
  if (!is.null(body)) {
    req <- httr2::req_body_raw(req, body, type = "application/json")
  }
  resp <- httr2::req_perform(req)
  status <- httr2::resp_status(resp)
  if (status >= 400) {
    msg <- tryCatch(httr2::resp_body_json(resp)$error, error = function(e) NULL)
    if (!is.character(msg) || length(msg) != 1) msg <- httr2::resp_status_desc(resp)
    stop(sprintf("The course server refused the request (%d): %s", status, msg), call. = FALSE)
  }
  if (parse) httr2::resp_body_json(resp) else httr2::resp_body_string(resp)
}

#' The address and token of the course server
#' @returns A list with `url` and `token`; an error when either is missing.
#' @noRd
server_connection <- function() {
  url <- getOption("aetherworks.url", Sys.getenv("AETHERWORKS_URL"))
  token <- getOption("aetherworks.token", Sys.getenv("AETHERWORKS_TOKEN"))
  if (!nzchar(url) || !nzchar(token)) {
    stop("Not connected to the course server: call `aw_connect(url, token)`, ",
      "or set AETHERWORKS_URL and AETHERWORKS_TOKEN in your ~/.Renviron.",
      call. = FALSE
    )
  }
  list(url = check_url(url), token = check_token(token))
}

#' Check a server address
#' @param url The value to check.
#' @returns `url` without a trailing slash; an error otherwise.
#' @noRd
check_url <- function(url) {
  if (!is.character(url) || length(url) != 1 || is.na(url) || !grepl("^https?://[^ ]+$", url)) {
    stop("The address of the server must be a single string starting with https:// (or http://).",
      call. = FALSE
    )
  }
  if (grepl("^http://", url) && !grepl("^http://(localhost|127[.]0[.]0[.]1)(:[0-9]+)?(/|$)", url)) {
    stop("The address must start with https://: with http://, anyone on the way could read your token.",
      call. = FALSE
    )
  }
  sub("/+$", "", url)
}

#' Check a token
#' @param token The value to check.
#' @returns `token`, in lower case; an error otherwise.
#' @noRd
check_token <- function(token) {
  if (!is.character(token) || length(token) != 1 || is.na(token) ||
    !grepl("^[0-9a-fA-F]{32}$", token)) {
    stop("A token is a single string of 32 hexadecimal characters.", call. = FALSE)
  }
  tolower(token)
}

#' Check the name of an exercise or a record
#' @param x The value to check.
#' @param what Its argument name, for the message.
#' @returns `x`; an error otherwise.
#' @noRd
check_name <- function(x, what) {
  if (!is.character(x) || length(x) != 1 || is.na(x) || !grepl("^[a-z0-9_]+$", x)) {
    stop(sprintf("`%s` must be a name such as \"week1\".", what), call. = FALSE)
  }
  x
}
