test_that("the canonical world has six essences in the pool order and a Codex", {
  w <- canonical_world()
  expect_s3_class(w, "aw_world")
  expect_identical(w$essences, essence_pool()$essence[1:6])
  expect_identical(nrow(w$ingredients), 24L)
  expect_identical(nrow(w$potions), 15L)
  expect_identical(sum(w$potions$hidden), 4L)
  expect_true(all(w$potions$class %in% c("common", "crafted", "compound")))
  for (i in seq_len(nrow(w$potions))) {
    expect_identical(brew(w, w$potions$reference[i])$potion, w$potions$id[i])
  }
  expect_output(print(w), "canonical: 6 essences")
  expect_named(w$traits$a_ref, w$essences)
  expect_true(all(w$traits$rows$fechner))
})

test_that("worlds survive a round trip through JSON", {
  for (w in test_worlds()) {
    path <- withr::local_tempfile(fileext = ".json")
    write_world(w, path)
    expect_equal(read_world(path), w)
  }
})

test_that("make_world() rejects inconsistent worlds", {
  w <- test_worlds()$n5
  expect_error(
    make_world(c("gelum", "umbra", "sal", "fulgur"), w$ingredients, w$potions),
    "at least five"
  )
  expect_error(
    make_world(c(w$essences[-1], "nonsense"), w$ingredients, w$potions),
    "pool ids"
  )
  bad <- w$potions
  bad$keys[[2]] <- c("gelum", "phlogiston")
  expect_error(make_world(w$essences, w$ingredients, bad), "essences of the world")
  bad$keys[[2]] <- c("umbra", "gelum")
  expect_error(make_world(w$essences, w$ingredients, bad), "at most one potion")
  ing <- w$ingredients
  ing$gelum[1] <- 0.99
  expect_error(make_world(w$essences, ing, w$potions), "at most 1")
})

test_that("world checks catch malformed parts", {
  w <- test_worlds()$n5
  ing <- w$ingredients
  ing$id[2] <- ing$id[1]
  expect_error(make_world(w$essences, ing, w$potions), "distinct")
  expect_error(make_world(w$essences, ing[c("id", "beta")], w$potions), "one per essence")
  pot <- w$potions
  pot$id[2] <- pot$id[1]
  expect_error(make_world(w$essences, w$ingredients, pot), "Potion ids")
  pot <- w$potions
  pot$keys[[1]] <- w$essences[1:5]
  pot$target[[1]] <- rep(0.2, 5)
  expect_error(make_world(w$essences, w$ingredients, pot), "two to four")
  pot$keys[[1]] <- w$essences[1]
  pot$target[[1]] <- 1
  expect_error(make_world(w$essences, w$ingredients, pot), "two to four")
  pot <- w$potions
  pot$target[[1]] <- c(1, 1, 1)
  expect_error(make_world(w$essences, w$ingredients, pot), "target per key")
  expect_error(
    make_world(w$essences, w$ingredients, w$potions,
      effects = list(map = matrix(0, 3, 5), residue = numeric(15), emax = 10)
    ),
    "15 x n"
  )
})

test_that("no canonical ingredient carries Aether, the elusive essence", {
  w <- canonical_world()
  expect_true(all(w$ingredients$aether == 0))
  expect_true(all(colSums(w$ingredients[setdiff(w$essences, "aether")]) > 0.1))
  on_aether <- vapply(w$potions$keys, function(k) "aether" %in% k, logical(1))
  for (ref in w$potions$reference[on_aether]) {
    expect_true(brew(w, ref)$vessel$free[match("aether", w$essences)] > 0)
  }
})

test_that("a potion of four essences is matched, survives JSON and leaves the others alone", {
  w <- test_worlds()$n5
  four <- data.frame(id = "four", name = "Four")
  four$keys <- list(w$essences[1:4])
  made <- make_world(w$essences, w$ingredients, four)
  target <- made$potions$target[[1]]
  expect_length(target, 4)
  expect_equal(sum(target), 1)
  expect_true(all(diff(target) < 0))
  p <- stats::setNames(numeric(5), w$essences)
  p[made$potions$keys[[1]]] <- target
  expect_gt(score_potions(made, rbind(p))[1, "four"], 0.99)
  path <- withr::local_tempfile(fileext = ".json")
  write_world(made, path)
  expect_equal(read_world(path)$potions$target, made$potions$target)
})
