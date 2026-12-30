#' An empty vessel for a world
#'
#' Masses in grams: `free` and `bound` essence (one entry per essence of the
#' world, in wheel order), `residue` (caput mortuum), `filler` and `liquids`
#' (water, oil and mercury, each a layer when present); `removed` tracks
#' what distillation, evaporation, boil-over and decanting took out, so that
#' the total mass is conserved. Temperature in degrees Celsius, pressure in
#' atmospheres. `fired` counts the minutes of coction since the last
#' addition. `catalyst` holds, per essence j, the grams of ingredient in the
#' vessel that catalyse the gate from j to j + 1 (part of the filler, not
#' extra mass).
#' @param world A world.
#' @returns A vessel (a list).
#' @noRd
new_vessel <- function(world) {
  n <- length(world$essences)
  none <- no_liquids()
  list(
    free = numeric(n), bound = numeric(n), residue = 0, filler = 0, liquids = none,
    removed = list(essence = numeric(n), residue = 0, filler = 0, liquids = none),
    temp = 18, pressure = 1, set_pressure = 1, sealed = FALSE,
    rating = world$globals$rating, quenched = FALSE, fired = 0,
    catalyst = numeric(n), exploded = FALSE, events = character()
  )
}

#' No liquid
#' @returns A named vector of zero grams of each liquid.
#' @noRd
no_liquids <- function() {
  c(water = 0, oil = 0, mercury = 0)
}

#' Total mass of a vessel, removed mass included
#' @param vessel A vessel.
#' @returns The total mass in grams, constant along a recipe.
#' @noRd
vessel_mass <- function(vessel) {
  rm <- vessel$removed
  vessel_content(vessel) + sum(vessel$liquids) +
    sum(rm$essence) + rm$residue + rm$filler + sum(rm$liquids)
}

#' Mass of the essence and solids in a vessel
#' @param vessel A vessel.
#' @returns Free and bound essence, residue and filler, in grams (the
#'   liquids apart).
#' @noRd
vessel_content <- function(vessel) {
  sum(vessel$free) + sum(vessel$bound) + vessel$residue + vessel$filler
}

#' Volumes of the liquid layers of a vessel
#' @param vessel A vessel.
#' @returns A named vector, millilitres of water, oil and mercury.
#' @noRd
vessel_volumes <- function(vessel) {
  vessel$liquids / liquid_constants()$density
}

#' Affinities of a world's essences for the three liquids
#' @param world A world.
#' @returns A matrix, one row per essence in wheel order and one column per
#'   liquid (`water`, `oil`, `mercury`).
#' @noRd
affinity_matrix <- function(world) {
  k <- world$constants
  cbind(water = k$aff_water, oil = k$aff_oil, mercury = k$aff_mercury)
}

#' Shares of each essence in each layer
#'
#' The share of essence j in the layer of liquid k is V_k s_jk / sum_l V_l
#' s_jl, where V is the volume of a layer and s the affinity of the essence
#' for its liquid. Without liquid, every share is 0.
#' @param volumes Volumes of the layers (ml), one per column of `aff`.
#' @param aff Affinities, one row per essence and one column per layer.
#' @returns A matrix of shares, the shape of `aff`; each row sums to 1, or to
#'   0 without liquid.
#' @noRd
layer_shares <- function(volumes, aff) {
  weight <- aff * rep(volumes, each = nrow(aff))
  total <- rowSums(weight)
  weight / ifelse(total > 0, total, 1)
}

#' Dry out the layers of less than 1 ml
#'
#' A liquid that falls below 1 ml is gone: its mass is counted in `removed`,
#' and its essence is shared out again between the layers that remain.
#' @param vessel A vessel.
#' @returns The vessel.
#' @noRd
dry_out <- function(vessel) {
  gone <- vessel$liquids > 0 & vessel_volumes(vessel) < 1
  if (any(gone)) {
    vessel$removed$liquids <- vessel$removed$liquids + vessel$liquids * gone
    vessel$liquids[gone] <- 0
  }
  vessel
}

#' Pressure of a sealed vessel at a temperature
#'
#' P = P_set x (T_K / 291.15) x (1 + 0.05 x grams of free volatile essence).
#' @param vessel A vessel.
#' @param world A world.
#' @param temp Temperature in degrees Celsius.
#' @returns The pressure in atmospheres (1 for an open vessel).
#' @noRd
vessel_pressure <- function(vessel, world, temp = vessel$temp) {
  if (!vessel$sealed) {
    return(1)
  }
  volatile <- world$constants$boils < 200
  vessel$set_pressure * (temp + 273.15) / 291.15 *
    (1 + 0.05 * sum(vessel$free[volatile]))
}
