#' Score compositions against the potions of a world
#'
#' @param world A world.
#' @param composition Free essence, in grams or shares, in the order of the
#'   world's wheel: a vector, or a matrix with one row per composition.
#' @returns A matrix of scores, one row per composition and one column per
#'   potion of the world.
#' @noRd
score_potions <- function(world, composition) {
  check_world(world)
  if (is.null(dim(composition))) {
    composition <- matrix(composition, nrow = 1)
  }
  n <- length(world$essences)
  if (!is.numeric(composition) || ncol(composition) != n || any(composition < 0)) {
    stop(sprintf(
      "`composition` must hold %d non-negative amounts per row, one per essence.", n
    ), call. = FALSE)
  }
  m <- match_potions(composition, world)
  scores <- m$purity * m$balance
  colnames(scores) <- world$potions$id
  scores
}

#' Match compositions with every potion of a world
#' @param composition A matrix of free essence, one row per composition, in
#'   wheel order.
#' @param world A world.
#' @returns A list of two matrices, `purity` and `balance`, one row per
#'   composition and one column per potion.
#' @noRd
match_potions <- function(composition, world) {
  pot <- world$potions
  total <- rowSums(composition)
  p <- composition / ifelse(total > 0, total, 1)
  k <- nrow(pot)
  purity <- balance <- matrix(0, nrow(p), k)
  two_w2 <- 2 * world$globals$w^2
  for (i in seq_len(k)) {
    keys <- match(pot$keys[[i]], world$essences)
    sub <- p[, keys, drop = FALSE]
    pur <- rowSums(sub)
    l <- log(sub + 0.01 * pur) - rep(log(pot$target[[i]]), each = nrow(p))
    l <- l - rowMeans(l)
    purity[, i] <- pur
    balance[, i] <- ifelse(pur > 0, exp(-rowSums(l^2) / two_w2), 0)
  }
  list(purity = purity, balance = balance)
}

#' Score every potion of a world against a vessel
#' @param free Free essence masses, in wheel order.
#' @param world A world.
#' @returns A data frame with one row per potion: `potion`, `purity`,
#'   `balance`, `score`, `perilous`.
#' @noRd
potion_scores <- function(free, world) {
  m <- match_potions(matrix(free, nrow = 1), world)
  n <- length(world$essences)
  perilous <- vapply(world$potions$keys, function(keys) {
    is_perilous(match(keys, world$essences), n)
  }, logical(1))
  list2DF(list(
    potion = as.character(world$potions$id), purity = m$purity[1, ],
    balance = m$balance[1, ], score = m$purity[1, ] * m$balance[1, ],
    perilous = perilous
  ))
}

#' Grade of a score
#' @param score A score between 0 and 1.
#' @param world A world.
#' @returns `"pure"`, `"refined"`, `"crude"` or `NA` below the crude grade.
#' @noRd
grade_of <- function(score, world) {
  g <- world$globals$grades
  if (score >= g[["pure"]]) {
    "pure"
  } else if (score >= g[["refined"]]) {
    "refined"
  } else if (score >= g[["crude"]]) {
    "crude"
  } else {
    NA_character_
  }
}
