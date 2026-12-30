mock_server <- function(routes, seen = new.env()) {
  function(req) {
    seen$req <- req
    path <- sub("^https://aw[.]test/", "", sub("[?].*$", "", req$url))
    route <- routes[[path]]
    if (is.null(route)) {
      return(httr2::response_json(404L, body = list(error = "Not found.")))
    }
    route(req)
  }
}

test_that("aw_connect() stores the credentials in options and checks them", {
  skip_if_not_installed("httr2")
  token <- strrep("ab", 16)
  withr::local_options(aetherworks.url = NULL, aetherworks.token = NULL)
  withr::local_envvar(AETHERWORKS_URL = NA, AETHERWORKS_TOKEN = NA)
  old <- aw_connect("https://aw.test/", toupper(token), check = FALSE)
  expect_identical(old, list(aetherworks.url = NULL, aetherworks.token = NULL))
  expect_identical(getOption("aetherworks.url"), "https://aw.test")
  expect_identical(getOption("aetherworks.token"), token)
  expect_error(aw_connect("aw.test", token), "https://")
  for (url in c("http://aw.test", "http://127.0.0.1.aw.test", "http://localhost@aw.test", "http://localhost.aw.test/")) {
    expect_error(aw_connect(url, token, check = FALSE), "could read your token")
  }
  for (url in c("http://127.0.0.1:8000", "http://localhost")) {
    withr::with_options(list(aetherworks.url = NULL), {
      aw_connect(url, token, check = FALSE)
      expect_identical(getOption("aetherworks.url"), url)
    })
  }
  expect_error(aw_connect("https://aw.test", "123"), "32 hexadecimal")
  options(old)
  httr2::local_mocked_responses(mock_server(list(
    purse = function(req) httr2::response_json(401L, body = list(error = "Unknown token."))
  )))
  expect_error(aw_connect("https://aw.test", token), "\\(401\\): Unknown token")
  expect_null(getOption("aetherworks.url"))
})

test_that("the functions say how to connect when the credentials are missing", {
  skip_if_not_installed("httr2")
  token <- strrep("ab", 16)
  withr::local_options(aetherworks.url = NULL, aetherworks.token = NULL)
  withr::local_envvar(AETHERWORKS_URL = NA, AETHERWORKS_TOKEN = NA)
  expect_error(aw_purse(), "aw_connect")
  withr::local_envvar(AETHERWORKS_URL = "https://aw.test", AETHERWORKS_TOKEN = token)
  seen <- new.env()
  httr2::local_mocked_responses(mock_server(list(
    purse = function(req) {
      httr2::response_json(body = list(student = "s01", crowns = 60, exercises = list()))
    }
  ), seen))
  expect_identical(aw_purse()$crowns, 60L)
  auth <- httr2::req_get_headers(seen$req, redacted = "reveal")$Authorization
  expect_identical(auth, paste("Bearer", token))
})

test_that("aw_purse() reads the crowns and the attempts", {
  skip_if_not_installed("httr2")
  token <- strrep("ab", 16)
  withr::local_options(aetherworks.url = "https://aw.test", aetherworks.token = token)
  httr2::local_mocked_responses(mock_server(list(
    purse = function(req) {
      httr2::response_json(body = list(
        student = "s01", crowns = 60,
        exercises = list(
          list(
            exercise = "week1", unlock = "2027-01-04 09:00", deadline = "2027-01-09 23:59",
            open = TRUE, closed = TRUE, attempts = 3, used = 1, left = 2, score = 0.73
          ),
          list(
            exercise = "week2", unlock = "2027-01-11 09:00", deadline = "2027-01-16 23:59",
            open = FALSE, closed = FALSE, attempts = 3, used = 0, left = 3, score = NULL
          )
        )
      ))
    }
  )))
  p <- aw_purse()
  expect_s3_class(p, "aw_purse")
  expect_identical(p$exercises$exercise, c("week1", "week2"))
  expect_identical(p$exercises$open, c(TRUE, FALSE))
  expect_identical(p$exercises$closed, c(TRUE, FALSE))
  expect_identical(p$exercises$left, c(2L, 3L))
  expect_identical(p$exercises$score, c(0.73, NA))
  expect_output(print(p), "Attempts of s01 (60 crowns)", fixed = TRUE)
  p$crowns <- 0
  expect_output(print(p), "Attempts of s01\n", fixed = TRUE)
  expect_no_match(capture.output(print(p)), "crowns")
})

test_that("aw_submit() sends the answer in the JSON encoding", {
  skip_if_not_installed("httr2")
  token <- strrep("ab", 16)
  withr::local_options(aetherworks.url = "https://aw.test", aetherworks.token = token)
  seen <- new.env()
  httr2::local_mocked_responses(mock_server(list(
    "submit/week1" = function(req) {
      seen$answer <- from_json(httr2::req_get_body(req))
      httr2::response_json(body = list(score = 0.7, feedback = "Good.", attempts_left = 2))
    }
  ), seen))
  scores <- matrix(1:4 / 7, 2, dimnames = list(NULL, c("sal", "ferrum")))
  loadings <- matrix(4:1 / 3, 2, dimnames = list(c("density", "hardness"), c("sal", "ferrum")))
  answer <- list(loadings = loadings, scores = scores)
  res <- aw_submit("week1", answer)
  expect_identical(httr2::req_get_method(seen$req), "POST")
  expect_identical(seen$answer, answer)
  expect_identical(res$attempts_left, 2L)
  expect_output(print(res), "week1: score 0.70. Good. \\(2 attempts left\\)")
  httr2::local_mocked_responses(mock_server(list(
    "submit/week1" = function(req) httr2::response_json(body = list(score = 1, feedback = "Good.", attempts_left = 1))
  )))
  expect_output(print(aw_submit("week1", answer)), "week1: score 1.00. Good. \\(1 attempt left\\)")
  expect_error(aw_submit("week 1", answer), "such as \"week1\"")
  expect_error(aw_submit("week1", scores), "named components")
})

test_that("the refusals of the server come back as errors with its message", {
  skip_if_not_installed("httr2")
  token <- strrep("ab", 16)
  withr::local_options(aetherworks.url = "https://aw.test", aetherworks.token = token)
  httr2::local_mocked_responses(mock_server(list(
    "submit/week1" = function(req) {
      httr2::response_json(403L, body = list(error = "No attempt left for week1 (3 used)."))
    },
    "dataset/week2" = function(req) httr2::response(403L)
  )))
  expect_error(aw_submit("week1", list(scores = 1)), "\\(403\\): No attempt left")
  expect_error(aw_data("week2"), "\\(403\\): Forbidden")
})

test_that("aw_data() reads the own world's records with their types", {
  skip_if_not_installed("httr2")
  token <- strrep("ab", 16)
  withr::local_options(aetherworks.url = "https://aw.test", aetherworks.token = token)
  sheet <- canon_data("week1")
  seen <- new.env()
  httr2::local_mocked_responses(mock_server(list(
    "dataset/week1" = function(req) {
      httr2::response(
        headers = list("Content-Type" = "application/json"),
        body = charToRaw(to_json(sheet))
      )
    }
  ), seen))
  expect_identical(aw_data("week1"), sheet)
  expect_match(seen$req$url, "dataset/week1[?]format=json$")
  options(aetherworks.url = NULL, aetherworks.token = NULL)
  withr::local_envvar(AETHERWORKS_URL = NA, AETHERWORKS_TOKEN = NA)
  expect_error(aw_data("week1"), "aw_connect")
})

test_that("aw_reading() asks for readings and gives them in the order asked", {
  skip_if_not_installed("httr2")
  withr::local_options(aetherworks.url = "https://aw.test", aetherworks.token = strrep("ab", 16))
  all <- data.frame(id = c("brew_0001", "brew_0002", "brew_0003"), ch001 = c(0.1, 0.2, 0.3), ch002 = c(1, 2, 3))
  seen <- new.env()
  httr2::local_mocked_responses(mock_server(list(
    "reading/homework" = function(req) {
      seen$items <- from_json(httr2::req_get_body(req))$items
      rows <- all[all$id %in% seen$items, ]
      httr2::response(
        headers = list("Content-Type" = "application/json"),
        body = charToRaw(to_json(list(readings = rows, allowed = 12L, left = 10L)))
      )
    }
  ), seen))
  expect_message(read <- aw_reading(c("brew_0003", "brew_0001")), "10 of 12 readings left")
  expect_identical(httr2::req_get_method(seen$req), "POST")
  expect_identical(read, `rownames<-`(all[c(3, 1), ], NULL))
  suppressMessages(twice <- aw_reading(factor(c("brew_0002", "brew_0002"))))
  expect_identical(seen$items, "brew_0002")
  expect_identical(twice$ch001, c(0.2, 0.2))
  suppressMessages(before <- aw_reading())
  expect_null(seen$items)
  expect_identical(names(before), names(all))
  expect_identical(nrow(before), 0L)
  for (bad in list(1:2, NA_character_, character())) expect_error(aw_reading(bad), "names of the items")
  expect_error(aw_reading("brew_0001", "week 6"), "record")
})
