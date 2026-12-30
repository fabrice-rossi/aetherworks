#' The path of a brew through time
#'
#' Brews a recipe as [brew()] does, and records the vessel at the start and
#' at the end of every step. During the timed steps (heat, galvanize, distill
#' and rest), it also records the vessel after every step of the integration.
#' The path therefore shows how the free essences, the residue, the liquids
#' and the temperature change through time. The other steps (add, grind,
#' dissolve, pressurize, quench, decant and blend) take no time: they appear
#' as two records at the same minute, before and after. A preparation that
#' [blend()] pours in is brewed in a vessel of its own, and its path is in
#' `preparations`.
#'
#' @inheritParams brew
#' @returns A brew path (class `aw_path`), a list with: `path`, a data frame
#'   with one row per record (`minutes` since the start, `step`, the index of
#'   the step, then the grams of each free essence, one column per essence,
#'   named by its pool id, then `residue` in grams, `volume` of the liquids in
#'   ml and `temp` in degrees Celsius); `steps`, a data frame with one row per
#'   step (`step`, its index, `op`, its operation, `token`, its token in the
#'   signature, `start` and `end` in minutes); `outcome`, the outcome of the
#'   brew, as [brew()] gives it; `preparations`, a list of the paths of the
#'   preparations poured in, each named by the index of its step; and `world`,
#'   the id of the world.
#' @seealso [plot_brew()] to draw it.
#' @keywords internal
#' @export
#' @examples
#' w <- canonical_world()
#' p <- brew_path(w, "ember_mica:19.2|pale_alum:4.8|G3|S:water:200|H80:20")
#' p
#' head(p$path)
#' p$steps
brew_path <- function(world, recipe) {
  check_world(world)
  if (is.character(recipe)) {
    recipe <- parse_signature(recipe)
  }
  check_recipe(recipe)
  n <- length(world$essences)
  rows <- list()
  clock <- 0
  step <- 0L
  record <- function(minutes, state) {
    rows[[length(rows) + 1]] <<- c(clock + minutes, step, state$free, state$residue, state$volume, state$temp)
  }
  snap <- function(vessel) {
    record(0, list(
      free = vessel$free, residue = vessel$residue,
      volume = sum(vessel_volumes(vessel)), temp = vessel$temp
    ))
  }
  vessel <- new_vessel(world)
  steps <- data.frame(
    step = seq_along(recipe$steps), op = character(length(recipe$steps)),
    token = step_tokens(recipe), start = NA_real_, end = NA_real_
  )
  preparations <- list()
  for (i in seq_along(recipe$steps)) {
    s <- recipe$steps[[i]]
    step <- i
    steps$op[i] <- s$op
    steps$start[i] <- clock
    if (vessel$exploded) {
      steps$end[i] <- clock
      next
    }
    if (s$op == "blend") {
      preparations[[as.character(i)]] <- brew_path(world, s$preparation)
    }
    snap(vessel)
    vessel <- apply_step(vessel, s, world, record = record)
    clock <- clock + step_minutes(s)
    snap(vessel)
    steps$end[i] <- clock
  }
  path <- as.data.frame(do.call(rbind, rows))
  names(path) <- c("minutes", "step", world$essences, "residue", "volume", "temp")
  path$step <- as.integer(path$step)
  structure(
    list(
      path = path, steps = steps, outcome = read_outcome(vessel, world),
      preparations = preparations, world = world$id
    ),
    class = "aw_path"
  )
}

#' Minutes a step lasts
#' @param step A recipe step.
#' @returns Minutes (0 for an instantaneous step).
#' @noRd
step_minutes <- function(step) {
  switch(step$op,
    heat = ,
    galvanize = ,
    distill = step$minutes,
    rest = step$days * 1440,
    0
  )
}

#' @export
print.aw_path <- function(x, ...) {
  out <- x$outcome
  cat(sprintf(
    "<aw_path> %d steps over %s minutes, %d records; outcome: %s",
    nrow(x$steps), format(max(c(0, x$steps$end))), nrow(x$path), out$potion
  ))
  if (!is.na(out$grade)) {
    cat(sprintf(" (%s)", out$grade))
  }
  cat("\n")
  invisible(x)
}
