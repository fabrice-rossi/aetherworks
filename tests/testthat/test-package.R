test_that("the package carries a development version between releases", {
  expect_match(as.character(utils::packageVersion("aetherworks")), "\\.9000$")
})

test_that("the package knows its sources, or says that it does not", {
  id <- source_id()
  expect_length(id, 1)
  expect_true(is.na(id) || grepl("^[0-9a-f]{40}$", id))
})
