test_that("the news start with the version of the package", {
  version <- as.character(utils::packageVersion("aetherworks"))
  heading <- if (grepl("\\.9000$", version)) "(development version)" else version
  news <- readLines(system.file("NEWS.md", package = "aetherworks"), n = 1)
  expect_identical(news, paste("# aetherworks", heading))
})

test_that("the package knows its sources, or says that it does not", {
  id <- source_id()
  expect_length(id, 1)
  expect_true(is.na(id) || grepl("^[0-9a-f]{40}$", id))
})
