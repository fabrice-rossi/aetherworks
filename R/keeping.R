#' How long a brew keeps
#'
#' A brew changes slowly as it rests: time turns the wheel forward, and
#' consuming pairs unite. Cold slows these changes down. `shelf_life()` rests
#' a brew at a temperature for each number of days in `days`, and reads what
#' it has become. It tells how many days the brew keeps its grade, which is
#' the best-before date of a bottle, and how many days it stays the same
#' potion, at any grade. The manufactories keep their bottles in a cold store
#' at `keep_celsius` degrees (4 in every world), and bottle a potion only if
#' its reference brew is still that potion after `keep_days` days there (90).
#'
#' @param world A world.
#' @param recipe A recipe, or its signature: a potion's reference recipe for
#'   the shelf life of its bottles.
#' @param celsius Where the brew is kept, in degrees Celsius (0 to 40): the
#'   cold store of the manufactories by default, 18 for the cellar.
#' @param days The days of rest after which the brew is read again.
#' @returns A list (class `aw_shelf_life`): `potion` and `grade`, what the
#'   fresh brew is, as [brew()] gives them; `celsius`; `best_before`, the
#'   largest of `days` until which the brew is the same potion, at the grade
#'   of the fresh brew or a better one; `keeps`, the largest until which it is
#'   the same potion, at any grade (both are 0 when the brew has already
#'   changed at the first of `days`, or when the fresh brew is no potion); and
#'   `checks`, a data frame with one row for each of `days` (`days`, then
#'   `potion` and `grade` as [brew()] gives them).
#' @keywords internal
#' @export
#' @examples
#' w <- canonical_world()
#' r <- w$potions$reference[w$potions$id == "sal_ferrum"]
#' shelf_life(w, r)
#' # in the cellar, which is warmer, it changes faster
#' shelf_life(w, r, celsius = 18)$keeps
shelf_life <- function(world, recipe, celsius = world$globals$keep_celsius,
                       days = c(7, 14, 30, 60, 90, 180, 365, 730)) {
  check_world(world)
  if (is.character(recipe)) {
    recipe <- parse_signature(recipe)
  }
  check_recipe(recipe)
  celsius <- check_rest_temperature(celsius)
  if (!is.numeric(days) || length(days) == 0 || anyNA(days) || any(days <= 0)) {
    stop("`days` must be positive numbers of days.", call. = FALSE)
  }
  days <- sort(unique(days))
  fresh <- brew(world, recipe, metrics = FALSE)
  checks <- data.frame(days = days, potion = NA_character_, grade = NA_character_)
  for (i in seq_along(days)) {
    aged <- brew(world, rest(recipe, days[i], celsius), metrics = FALSE)
    checks$potion[i] <- aged$potion
    checks$grade[i] <- aged$grade
  }
  grades <- names(world$globals$grades)
  is_potion <- fresh$potion %in% world$potions$id
  same <- is_potion & checks$potion %in% fresh$potion
  as_good <- same & match(checks$grade, grades) >= match(fresh$grade, grades)
  last <- function(pass) {
    k <- sum(cumprod(pass))
    if (k == 0) 0 else days[k]
  }
  structure(
    list(
      potion = fresh$potion, grade = fresh$grade, celsius = celsius,
      best_before = last(as_good), keeps = last(same), checks = checks
    ),
    class = "aw_shelf_life"
  )
}

#' @export
print.aw_shelf_life <- function(x, ...) {
  if (is.na(x$grade)) {
    cat(sprintf("<aw_shelf_life> %s, which keeps nothing\n", x$potion))
  } else {
    cat(sprintf(
      "<aw_shelf_life> %s (%s), kept at %s degrees: best before %s days; %s for %s days\n",
      x$potion, x$grade, format(x$celsius), format(x$best_before), x$potion, format(x$keeps)
    ))
  }
  print(x$checks, row.names = FALSE)
  invisible(x)
}
