test_that("the pool holds twelve essences, the canonical six first", {
  pool <- essence_pool()
  expect_identical(nrow(pool), 12L)
  expect_identical(
    pool$essence[1:6],
    c("phlogiston", "vapor", "aether", "quintessence", "sal", "ferrum")
  )
  expect_identical(pool$essence[pool$flammable], c("phlogiston", "fulgur"))
})

test_that("wheel distances and consuming pairs hold for any n", {
  for (n in 5:8) {
    expect_identical(wheel_distance(1, n, n), 1L)
    expect_identical(wheel_distance(1, 3, n), 2L)
    pairs <- consuming_pairs(n)
    expect_identical(nrow(pairs), n)
    expect_true(all(wheel_distance(pairs[, 1], pairs[, 2], n) == 2L))
    expect_identical(unname(pairs[1, ]), c(n - 1L, 1L))
  }
})

test_that("three essences are always perilous when n is 5 or 6, not when n is 7 or 8", {
  stable_trines <- function(n) {
    sum(apply(utils::combn(n, 3), 2, function(k) !is_perilous(k, n)))
  }
  expect_identical(stable_trines(5), 0L)
  expect_identical(stable_trines(6), 0L)
  expect_identical(stable_trines(7), 7L)
  expect_identical(stable_trines(8), 16L)
})
