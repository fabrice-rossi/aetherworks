#' Keyed hashes and local random streams
#'
#' Every random draw of the engine comes from a local Mersenne-Twister stream
#' whose whole state is derived from a 256-bit seed: `with_rng()` runs code on
#' that stream and leaves the caller's random number generator untouched,
#' whatever its kind. Seeds are hexadecimal digests, never integers: an
#' integer seed would leave only 2^31 possible streams.
#'
#' `derive_seed()` computes the HMAC-SHA-256 of a message, the way seeds and their
#' sub-streams are derived: the sub-stream of a part of a world is
#' `derive_seed(seed, part)`.
#'
#' @param key,seed A 64-character hexadecimal string (a SHA-256 digest).
#' @param message A character string.
#' @param code Code to run on the local stream.
#'
#' @returns `derive_seed()` returns a 64-character hexadecimal string. `with_rng()`
#'   returns the value of `code`.
#' @keywords internal
#' @export
#' @examples
#' seed <- derive_seed(strrep("0", 64), "example")
#' with_rng(seed, runif(3))
#' # the same seed gives the same draws, and the global stream is untouched
#' identical(with_rng(seed, runif(3)), with_rng(seed, runif(3)))
#' with_rng(derive_seed(seed, "ingredients"), sample(10))
derive_seed <- function(key, message) {
  check_seed(key)
  if (!is.character(message) || length(message) != 1 || is.na(message)) {
    stop("`message` must be a single string.", call. = FALSE)
  }
  digest::hmac(key, message, algo = "sha256")
}

#' @rdname derive_seed
#' @export
with_rng <- function(seed, code) {
  words <- seed_state(seed)
  withr::with_preserve_seed({
    assign(".Random.seed", c(10403L, 624L, words), envir = globalenv())
    code
  })
}

#' Check that a seed is a 64-character hexadecimal string
#' @param seed The value to check.
#' @returns `seed`, invisibly; an error otherwise.
#' @noRd
check_seed <- function(seed) {
  if (!is.character(seed) || length(seed) != 1 || is.na(seed) ||
    !grepl("^[0-9a-f]{64}$", seed)) {
    stop("A seed must be a 64-character lower-case hexadecimal string ",
      "(a SHA-256 digest), never an integer.",
      call. = FALSE
    )
  }
  invisible(seed)
}

#' Expand a seed into the 624 words of a Mersenne-Twister state
#'
#' SHA-256 in counter mode: block i is the digest of `<seed>:<i>`, 78 blocks of
#' eight 32-bit words. R stores the words as signed integers, where the bit
#' pattern 0x80000000 is `NA`; that single value is replaced by 0x80000001.
#' @param seed A 64-character hexadecimal string.
#' @returns An integer vector of length 624.
#' @noRd
seed_state <- function(seed) {
  check_seed(seed)
  hex <- vapply(0:77, function(i) {
    digest::digest(paste0(seed, ":", i), algo = "sha256", serialize = FALSE)
  }, character(1))
  hex <- substring(paste(hex, collapse = ""), seq(1, 4992, by = 8), seq(8, 4992, by = 8))
  hi <- strtoi(substr(hex, 1, 4), 16L)
  lo <- strtoi(substr(hex, 5, 8), 16L)
  value <- hi * 65536 + lo
  value[value == 2^31] <- 2^31 + 1
  value <- ifelse(value >= 2^31, value - 2^32, value)
  as.integer(value)
}
