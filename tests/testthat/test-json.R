test_that("values come back from JSON unchanged", {
  m <- matrix(c(pi, -1 / 3, 1e-300, 2), 2, dimnames = list(c("a", "b"), c("phlogiston", "sal")))
  x <- list(
    m = m,
    plain = matrix(1:6, 2),
    rows_only = matrix(c(TRUE, NA), 2, 1, dimnames = list(c("r1", "r2"), NULL)),
    d = c(0.1, NA, 123456789.123456789),
    i = c(a = 1L, b = NA),
    l = c(TRUE, FALSE, NA),
    s = c("x", NA, "\u00e9"),
    f = factor(c("b", NA, "a"), levels = c("b", "a")),
    o = factor("lo", levels = c("lo", "hi"), ordered = TRUE),
    empty = character(),
    nothing = NULL,
    nested = list(1, list(z = "deep")),
    cube = array(1:24 / 7, 2:4, dimnames = list(c("a", "b"), NULL, w = paste0("w", 1:4))),
    line = array(c(2.5, 1), 2, dimnames = list(c("u", "v"))),
    bare = array(1:8, c(2, 2, 2))
  )
  expect_identical(from_json(to_json(x)), x)
  df <- data.frame(id = c("p", "q"), n = c(1L, 2L), v = c(0.5, NA), ok = c(TRUE, FALSE))
  df$f <- factor(c("u", "v"))
  expect_identical(from_json(to_json(df)), df)
  expect_identical(from_json(to_json(df[0, ])), df[0, ])
  rownames(df) <- c("first", "second")
  expect_identical(from_json(to_json(df)), df)
  sheet <- canon_data("week1")
  expect_identical(from_json(to_json(sheet)), sheet)
})

test_that("the encoding drops classes it does not know and refuses what it cannot write", {
  z <- matrix(c(0.2, 0.8, 0.6, 0.4), 2, dimnames = list(c("t1", "t2"), c("e1", "e2")))
  class(z) <- "loadings"
  back <- from_json(to_json(list(loadings = z)))
  expect_identical(back$loadings, unclass(z))
  expect_identical(from_json(to_json(c(NaN, Inf))), c(NA_real_, NA_real_))
  tab <- table(c("a", "b", "a"))
  expect_identical(from_json(to_json(tab)), unclass(tab))
  expect_error(to_json(as.raw(1)), "type `raw`")
  expect_error(to_json(list(f = mean)), "type `closure`")
  expect_error(to_json(1i), "type `complex`")
})

test_that("from_json() never opens a file nor an address", {
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(to_json(list(a = 1)), path)
  expect_identical(from_json(readLines(path)), list(a = 1))
  expect_error(from_json(path), "not valid JSON")
  expect_error(from_json(paste0("file://", path)), "not valid JSON")
  opened <- FALSE
  suppressMessages(trace("url", where = baseenv(), print = FALSE, tracer = function() opened <<- TRUE))
  withr::defer(suppressMessages(untrace("url", where = baseenv())))
  expect_error(from_json("http://127.0.0.1:1/x"), "not valid JSON")
  expect_false(opened)
})

test_that("malformed JSON is refused with a clear message", {
  expect_error(from_json("{"), "not valid JSON")
  expect_error(from_json("{\"value\": 1}"), "aetherworks encoding")
  bad <- function(value) sprintf("{\"format\": \"aetherworks/1\", \"value\": %s}", value)
  expect_error(from_json(bad("{\"class\": \"vector\", \"type\": \"integer\", \"values\": [1.5]}")), "type `integer`")
  expect_error(from_json(bad("{\"class\": \"vector\", \"type\": \"double\", \"values\": [\"a\"]}")), "type `double`")
  expect_error(from_json(bad("{\"class\": \"vector\", \"type\": \"complex\", \"values\": []}")), "needs a `type`")
  expect_error(
    from_json(bad("{\"class\": \"matrix\", \"type\": \"double\", \"dim\": [2, 2], \"values\": [1, 2, 3]}")),
    "dim\\[1\\] \\* dim\\[2\\]"
  )
  expect_error(
    from_json(bad(paste0(
      "{\"class\": \"matrix\", \"type\": \"double\", \"dim\": [1, 2], \"values\": [1, 2],",
      " \"rownames\": null, \"colnames\": [\"a\"]}"
    ))),
    "`colnames` has 1 strings for 2 values"
  )
  expect_error(from_json(bad("{\"class\": \"closure\"}")), "Unknown class")
  expect_error(from_json(bad("3")), "with a `class`")
})
