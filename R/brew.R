#' Brew a recipe
#'
#' Applies the operations of a recipe to an empty vessel of a world, then
#' gives the outcome. A brew is a potion when its free essence is close enough
#' to that of one of the world's potions, and its grade tells how close it is.
#' This page does not say how the two are compared: the Guild does not know
#' it either, and judges a potion by its effects.
#'
#' Three conditions are known. A brew that does not meet them is sludge:
#'
#' - **coction**: after its last addition, the brew must have been heated for
#'   at least 20 minutes in all, at 80 degrees Celsius or more (the world's
#'   `coction_minutes` and `coction_temp`);
#' - **dose**: the brew must still hold enough essence (the world's
#'   `min_yield`, in grams);
#' - **quench**: a perilous potion must end quenched. Two of its key essences
#'   are a consuming pair, and without a quench they go on uniting into the
#'   essence between them.
#'
#' @param world A world.
#' @param recipe A recipe, or its signature.
#' @param trace If `TRUE`, the outcome carries the state of the vessel after
#'   each step, as a data frame (`trace`): `step`, `op`, `temp`, `pressure`,
#'   `fired` (minutes of coction), the volume of each liquid layer
#'   (`ml_water`, `ml_oil`, `ml_mercury`), the free and bound essence of each
#'   essence, `residue` and `filler` in grams, and `removed`, the grams that
#'   left the vessel.
#' @param metrics If `FALSE`, skip what does not decide the potion: toxicity,
#'   stability and colour are then `NA`, and effects `NULL`. This is several
#'   times faster, for searches over many recipes.
#'
#' @returns An outcome (class `aw_outcome`), a list with: `potion` (a potion
#'   id, `"sludge"` or `"explosion"`), `grade` (`"crude"`, `"refined"`,
#'   `"pure"` or `NA`), `potency` (the strength of the potion, in grams per
#'   100 ml; 0 for a sludge), `toxicity`, `stability` (half-life in days),
#'   `colour` (hexadecimal), `effects` (the fifteen effects of the trial,
#'   without noise), `events` (the accidents, among `"explosion"`,
#'   `"runaway"`, `"boil_over"` and `"ignition"`), `fired` (whether the brew
#'   had its coction), `vessel` (the final state of the vessel) and `trace`,
#'   when it is asked for. Concentrations are in grams per 100 ml of the
#'   liquids, all layers together, or per 100 g of content in a brew without
#'   liquid. Less than 10 ml of liquids count as 10 ml, as in the laws.
#' @keywords internal
#' @export
#' @examples
#' w <- canonical_world()
#' r <- recipe() |>
#'   add("ember_mica", 19.2) |>
#'   add("pale_alum", 4.8) |>
#'   grind(3) |>
#'   dissolve("water", 200) |>
#'   heat(80, 20)
#' out <- brew(w, r)
#' out
#' out$effects
#' # without its coction, the same mixture is sludge
#' brew(w, "ember_mica:19.2|pale_alum:4.8|G3|S:water:200|H60:20")
#' brew(w, "ember_mica:19.2|pale_alum:4.8|G3|S:water:200|H80:20", trace = TRUE)$trace
#' # a perilous potion in two phases: heat makes Aether, which is distilled;
#' # Sal is then added, and the brew must end quenched
#' brew(w, w$potions$reference[w$potions$id == "aether_sal"])
brew <- function(world, recipe, trace = FALSE, metrics = TRUE) {
  check_world(world)
  if (is.character(recipe)) {
    recipe <- parse_signature(recipe)
  }
  check_recipe(recipe)
  vessel <- new_vessel(world)
  states <- vector("list", length(recipe$steps))
  for (i in seq_along(recipe$steps)) {
    vessel <- apply_step(vessel, recipe$steps[[i]], world)
    if (trace) {
      states[[i]] <- trace_row(vessel, world, i, recipe$steps[[i]]$op)
    }
  }
  out <- read_outcome(vessel, world, metrics)
  out$trace <- if (trace && length(states)) do.call(rbind, states) else NULL
  out
}

#' The outcome of a vessel
#' @param vessel A vessel.
#' @param world A world.
#' @param metrics Whether to compute toxicity, stability, colour and effects.
#' @returns An outcome.
#' @noRd
read_outcome <- function(vessel, world, metrics = TRUE) {
  gl <- world$globals
  k <- world$constants
  n <- length(world$essences)
  content <- vessel_content(vessel)
  parts <- body_parts(list(vessel), n)
  concentrations <- body_concentrations(parts)
  conc <- drop(concentrations$free)
  conc_residue <- concentrations$residue
  total_free <- sum(vessel$free)
  p <- if (total_free > 0) vessel$free / total_free else numeric(n)

  toxicity <- stability <- NA_real_
  colour <- NA_character_
  effects <- NULL
  if (metrics) {
    pairs <- consuming_pairs(n)
    active <- sum(p[pairs[, "consumer"]] > 0.05 & p[pairs[, "consumed"]] > 0.05)
    unquenched <- if (vessel$quenched) 0 else active
    toxicity <- gl$k_r * (if (content > 0) vessel$residue / content else 0) +
      gl$k_t * unquenched
    fleeting <- sum(p[k$boils < 100])
    stability <- 60 / (1 + 3 * fleeting) / 3^unquenched * (if (vessel$quenched) 2 else 1)

    rgb <- colour_of(parts, world)
    colour <- grDevices::rgb(rgb[1], rgb[2], rgb[3])
    effects <- effects_of(concentrations$free, conc_residue, world)[1, ]
  }

  scores <- potion_scores(vessel$free, world)
  fired <- vessel$fired >= gl$coction_minutes
  potion <- "sludge"
  grade <- NA_character_
  potency <- 0
  if (vessel$exploded) {
    potion <- "explosion"
  } else if (nrow(scores) && total_free > 0) {
    best <- which.max(scores$score)
    g <- grade_of(scores$score[best], world)
    best_keys <- match(world$potions$keys[[best]], world$essences)
    dose <- sum(vessel$free[best_keys]) * scores$balance[best]
    enough <- dose >= gl$min_yield
    if (!is.na(g) && fired && enough && (!scores$perilous[best] || vessel$quenched)) {
      potion <- scores$potion[best]
      grade <- g
      keys <- match(world$potions$keys[[best]], world$essences)
      potency <- sum(conc[keys]) * scores$balance[best]
    }
  }
  structure(list(
    potion = potion, grade = grade, potency = potency, toxicity = toxicity, stability = stability,
    colour = colour, effects = effects, events = vessel$events,
    fired = fired, vessel = vessel
  ), class = "aw_outcome")
}

#' Absorbance per g/100 ml of a pigment
#'
#' A solution of 5 g per 100 ml shows the pigment's colour.
#' @param hex A colour.
#' @returns Absorbance in red, green and blue.
#' @noRd
absorbance <- function(hex) {
  rgb <- grDevices::col2rgb(hex)[, 1] / 255
  -log(pmin(pmax(rgb, 0.05), 0.98)) / 5
}

#' Kubelka-Munk absorption of a pigment, per gram per gram
#'
#' The ratio of absorption to scattering of a powder of the pure pigment,
#' (1 - p)^2 / (2 p) on each channel p of its colour, so that such a powder
#' reflects the pigment's colour.
#' @param hex A colour.
#' @returns The ratio on the red, green and blue channels.
#' @noRd
remission_absorption <- function(hex) {
  p <- pmin(pmax(grDevices::col2rgb(hex)[, 1] / 255, 0.05), 0.98)
  (1 - p)^2 / (2 * p)
}

#' One row of the trace of a brew
#' @noRd
trace_row <- function(vessel, world, step, op) {
  free <- stats::setNames(as.list(vessel$free), paste0("free_", world$essences))
  bound <- stats::setNames(as.list(vessel$bound), paste0("bound_", world$essences))
  data.frame(
    step = step, op = op, temp = vessel$temp, pressure = vessel$pressure,
    fired = vessel$fired,
    stats::setNames(as.list(vessel_volumes(vessel)), paste0("ml_", names(vessel$liquids))),
    free, bound, residue = vessel$residue, filler = vessel$filler,
    removed = sum(vessel$removed$essence) + vessel$removed$residue + vessel$removed$filler +
      sum(vessel$removed$liquids)
  )
}

#' @export
print.aw_outcome <- function(x, ...) {
  potion <- if (is.null(x$name) || is.na(x$name)) x$potion else sprintf("%s, %s", x$potion, x$name)
  title <- if (is.na(x$grade)) potion else sprintf("%s (%s)", potion, x$grade)
  cat("<aw_outcome>", title, "\n")
  cat(sprintf(
    "  potency %.2f   toxicity %.2f   stability %.0f days\n",
    x$potency, x$toxicity, x$stability
  ))
  cat("  colour", x$colour, if (!isTRUE(x$fired)) "  (no coction)", "\n")
  if (length(x$events)) {
    cat("  events:", paste(x$events, collapse = ", "), "\n")
  }
  invisible(x)
}
