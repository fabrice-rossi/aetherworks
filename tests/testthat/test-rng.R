test_that("derive_seed() gives the HMAC-SHA-256 digest of a message", {
  key <- strrep("0", 64)
  h <- derive_seed(key, "world:w-01")
  expect_match(h, "^[0-9a-f]{64}$")
  expect_identical(h, digest::hmac(key, "world:w-01", algo = "sha256"))
  expect_false(identical(h, derive_seed(key, "world:w-02")))
})

test_that("seeds are 256-bit hexadecimal digests, never integers", {
  expect_error(with_rng(42, runif(1)), "never an integer")
  expect_error(with_rng("abc", runif(1)), "64-character")
  expect_error(derive_seed(42, "x"), "never an integer")
})

test_that("with_rng() is reproducible and fills the whole state from the seed", {
  seed <- test_seed("rng")
  x <- with_rng(seed, runif(5))
  expect_identical(x, with_rng(seed, runif(5)))
  expect_false(identical(x, with_rng(test_seed("other"), runif(5))))
  state <- seed_state(seed)
  expect_length(state, 624)
  expect_false(anyNA(state))
})

test_that("with_rng() leaves the global stream and the user's RNG kind untouched", {
  withr::local_seed(1)
  before <- .Random.seed
  with_rng(test_seed("rng"), runif(10))
  expect_identical(.Random.seed, before)

  seed <- test_seed("kind")
  reference <- with_rng(seed, c(runif(2), rnorm(2), sample(10)))
  withr::with_preserve_seed({
    suppressWarnings(RNGkind("Knuth-TAOCP-2002", "Box-Muller", "Rounding"))
    other <- with_rng(seed, c(runif(2), rnorm(2), sample(10)))
    expect_identical(RNGkind()[1], "Knuth-TAOCP-2002")
  })
  expect_identical(other, reference)
})

test_that("derive_seed() needs a single string as message", {
  expect_error(derive_seed(strrep("0", 64), c("a", "b")), "single string")
})
