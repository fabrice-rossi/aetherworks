#' Apply one recipe step to a vessel
#'
#' Each operation is a deterministic map on the vessel state. After
#' an explosion the brew is lost and later steps do nothing.
#' @param vessel A vessel.
#' @param step A recipe step (a list with `op` and its arguments).
#' @param world A world.
#' @param record `NULL`, or a function recording the state during the timed
#'   steps (see `integrate_vessel()`).
#' @returns The vessel after the step.
#' @noRd
apply_step <- function(vessel, step, world, record = NULL) {
  if (vessel$exploded) {
    return(vessel)
  }
  switch(step$op,
    add = op_add(vessel, world, step$ingredient, step$grams),
    grind = op_grind(vessel, step$intensity),
    dissolve = op_dissolve(vessel, step$liquid, step$ml),
    heat = op_heat(vessel, world, step$celsius, step$minutes, record),
    pressurize = op_pressurize(vessel, world, step$atm),
    distill = op_distill(vessel, world, step$keep, step$celsius, step$minutes, step$atm, record),
    galvanize = op_galvanize(vessel, world, step$volts, step$minutes, record),
    quench = op_quench(vessel, world),
    decant = op_decant(vessel, world, step$liquid, step$keep),
    rest = op_rest(vessel, world, step$days, rest_celsius(step), record),
    blend = op_blend(vessel, world, step$preparation),
    stop(sprintf("Unknown operation `%s`.", step$op), call. = FALSE)
  )
}

#' Adding a body: an ingredient, or a bottled potion (an id starting with
#' `@`). Its free essence, bound essence, residue, filler and liquids join
#' those of the vessel, and what it holds of catalysts counts for the gates
#' that they open. The minutes of coction start again from 0.
#' @noRd
op_add <- function(vessel, world, ingredient, grams) {
  body <- if (startsWith(ingredient, "@")) {
    bottled_potion(world, substring(ingredient, 2))
  } else {
    ingredient_body(world, ingredient)
  }
  vessel$free <- vessel$free + grams * body$free
  vessel$bound <- vessel$bound + grams * body$bound
  vessel$residue <- vessel$residue + grams * body$residue
  vessel$filler <- vessel$filler + grams * body$filler
  vessel$liquids <- vessel$liquids + grams * body$liquids
  vessel$catalyst <- vessel$catalyst + grams * body$catalyst
  vessel$fired <- 0
  vessel
}

#' One gram of an ingredient
#' @param world A world.
#' @param ingredient An ingredient id.
#' @returns A body: a list of `free`, `bound` (per essence), `residue`,
#'   `filler`, `liquids` (per liquid) and `catalyst` (per gate), in grams
#'   per gram.
#' @noRd
ingredient_body <- function(world, ingredient) {
  ing <- world$ingredients
  i <- match(ingredient, ing$id)
  if (is.na(i)) {
    stop(sprintf("No ingredient `%s` in world `%s`.", ingredient, world$id), call. = FALSE)
  }
  a <- vapply(world$essences, function(e) ing[[e]][i], numeric(1), USE.NAMES = FALSE)
  beta <- ing$beta[i]
  liquids <- c(water = ing$water[i], oil = ing$oil[i], mercury = ing$mercury[i])
  catalyst <- numeric(length(a))
  cat_on <- match(ing$catalyst[i], world$essences)
  if (!is.na(cat_on)) {
    catalyst[cat_on] <- 1
  }
  list(
    free = (1 - beta) * a, bound = beta * a, residue = 0,
    filler = 1 - sum(a) - sum(liquids), liquids = liquids, catalyst = catalyst
  )
}

#' One gram of a bottled potion
#'
#' The manufactories bottle the potions of the Codex that keep, from their
#' reference recipes: a bottle holds what the fresh reference brew holds, at
#' its grade. A potion keeps when its reference brew still yields it, at any
#' grade, after `keep_days` days of rest in the manufactories' cold store,
#' at `keep_celsius` degrees. Hidden potions and potions without a reference
#' are not bottled, and are refused as unknown.
#' @param world A world.
#' @param potion A potion id.
#' @returns A body, as `ingredient_body()` gives it.
#' @noRd
bottled_potion <- function(world, potion) {
  pot <- world$potions
  i <- match(potion, pot$id)
  if (is.na(i) || pot$hidden[i] || is.na(pot$reference[i])) {
    stop(sprintf("No bottled potion `%s` in world `%s`.", potion, world$id), call. = FALSE)
  }
  reference <- parse_signature(pot$reference[i])
  fresh <- brew(world, reference, metrics = FALSE)
  if (!identical(fresh$potion, potion)) {
    stop(sprintf("The reference recipe of `%s` does not brew it.", potion), call. = FALSE)
  }
  aged <- brew(world, rest(reference, world$globals$keep_days, world$globals$keep_celsius), metrics = FALSE)
  if (!identical(aged$potion, potion)) {
    stop(sprintf("Potion `%s` does not keep, and is not bottled.", potion), call. = FALSE)
  }
  v <- fresh$vessel
  total <- vessel_content(v) + sum(v$liquids)
  list(
    free = v$free / total, bound = v$bound / total, residue = v$residue / total,
    filler = v$filler / total, liquids = v$liquids / total, catalyst = v$catalyst / total
  )
}

#' @noRd
op_grind <- function(vessel, intensity) {
  share <- 1 - exp(-0.7 * intensity)
  freed <- share * vessel$bound
  vessel$bound <- vessel$bound - freed
  vessel$free <- vessel$free + freed
  vessel$temp <- vessel$temp + 5 * intensity
  vessel
}

#' Pouring a pure liquid: it joins the layer of the same liquid when the
#' vessel holds one, and makes a new layer otherwise.
#' @noRd
op_dissolve <- function(vessel, liquid, ml) {
  liq <- liquid_constants()
  vessel$liquids[[liquid]] <- vessel$liquids[[liquid]] + ml * liq$density[[liquid]]
  vessel
}

#' Heat at a set temperature; a heat at the coction temperature or above
#' counts towards the coction that every potion needs.
#' @noRd
op_heat <- function(vessel, world, celsius, minutes, record = NULL) {
  vessel$temp <- celsius
  vessel$quenched <- FALSE
  if (celsius >= world$globals$coction_temp) {
    vessel$fired <- vessel$fired + minutes
  }
  if (vessel$sealed) {
    vessel <- check_explosion(vessel, world)
    if (vessel$exploded) {
      return(vessel)
    }
  } else {
    vessel <- boil_over(vessel, world)
  }
  vessel <- check_ignition(vessel, world)
  vessel <- integrate_vessel(vessel, world, minutes, record = record)
  vessel <- check_explosion(vessel, world)
  check_ignition(vessel, world)
}

#' Seal the vessel at a set pressure (seal() is pressurize(1)).
#' @noRd
op_pressurize <- function(vessel, world, atm) {
  vessel$sealed <- TRUE
  vessel$set_pressure <- atm
  check_explosion(vessel, world)
}

#' Distillation: a heat in an open still, at `celsius` for `minutes`, under
#' `atm` (1, or less under vacuum, which lowers every boiling point). The
#' brew reacts as in any heat while essences and liquids evaporate near
#' their boiling points; the vapour condenses in the receiver. Keeping the
#' distillate keeps what the receiver holds, at room temperature, and
#' removes the boiler (bound essence, residue, filler, catalysts and what did
#' not evaporate); keeping the residue keeps the boiler and removes the
#' distillate. A liquid of less than 1 ml in the receiver is lost.
#' Distilling counts towards the coction, like a heat.
#' @noRd
op_distill <- function(vessel, world, keep, celsius, minutes, atm = 1, record = NULL) {
  vessel$temp <- celsius
  vessel$quenched <- FALSE
  vessel$sealed <- FALSE
  vessel$set_pressure <- atm
  vessel$pressure <- atm
  if (celsius >= world$globals$coction_temp) {
    vessel$fired <- vessel$fired + minutes
  }
  vessel <- check_ignition(vessel, world)
  before <- vessel
  vessel <- integrate_vessel(vessel, world, minutes, still = TRUE, record = record)
  vessel <- check_ignition(vessel, world)
  condensed <- vessel$removed$essence - before$removed$essence
  condensed_liquids <- vessel$removed$liquids - before$removed$liquids
  if (keep == "distillate") {
    rm <- vessel$removed
    rm$essence <- rm$essence - condensed + vessel$free + vessel$bound
    rm$residue <- rm$residue + vessel$residue
    rm$filler <- rm$filler + vessel$filler
    rm$liquids <- rm$liquids - condensed_liquids + vessel$liquids
    vessel$removed <- rm
    vessel$free <- condensed
    vessel$bound <- numeric(length(vessel$bound))
    vessel$residue <- 0
    vessel$filler <- 0
    vessel$catalyst <- numeric(length(vessel$catalyst))
    vessel$liquids <- condensed_liquids
    vessel <- dry_out(vessel)
    vessel$temp <- 18
  }
  vessel$set_pressure <- 1
  vessel$pressure <- 1
  vessel
}

#' Galvanizing: current turns the wheel backward, through the conducting
#' layers only (water and mercury). Heat does not turn the wheel meanwhile
#' (generation is off), and consuming pairs go on uniting, at the temperature
#' of the brew.
#' @noRd
op_galvanize <- function(vessel, world, volts, minutes, record = NULL) {
  vessel <- integrate_vessel(vessel, world, minutes, generation = FALSE, volts = volts, record = record)
  check_explosion(vessel, world)
}

#' Quenching: the brew is cooled to 15 degrees, 30% of every free fixed
#' essence is bound again, and conjunction is a hundred times slower
#' (`quench_slow`) until a later heat.
#' @noRd
op_quench <- function(vessel, world) {
  fixed <- is.infinite(world$constants$boils)
  rebound <- 0.3 * vessel$free * fixed
  vessel$free <- vessel$free - rebound
  vessel$bound <- vessel$bound + rebound
  vessel$temp <- 15
  vessel$quenched <- TRUE
  vessel
}

#' Resting: the same kinetics at a temperature (18 degrees in the cellar)
#' in an open vessel, with every rate multiplied by 0.01.
#' @noRd
op_rest <- function(vessel, world, days, celsius = 18, record = NULL) {
  vessel$sealed <- FALSE
  vessel$set_pressure <- 1
  vessel$pressure <- 1
  vessel$temp <- celsius
  integrate_vessel(vessel, world, days * 1440, slow = 0.01, record = record)
}

#' Decanting: separate the layer of a liquid with its share of the free
#' essence, and keep either that layer (`"layer"`), the layer passed through
#' a filter (`"filtrate"`) or the rest (`"rest"`); the solids stay with the
#' rest: bound essence, residue, filler, catalysts. The layer holds
#' essence j for its share p_j in the layer, dissolved for a share s_j (its
#' affinity for the liquid) and the rest undissolved, as in the kinetics; a
#' filter lets through the dissolved part, p_j s_j, and holds back the
#' undissolved part, which goes with the rest. What is not kept is counted in
#' `removed`. Decanting a liquid that the vessel does not hold separates an
#' empty layer. The vessel is open afterwards.
#' @param vessel A vessel.
#' @param world A world.
#' @param liquid `"water"`, `"oil"` or `"mercury"`.
#' @param keep `"layer"`, `"filtrate"` or `"rest"`.
#' @returns The vessel after decanting.
#' @noRd
op_decant <- function(vessel, world, liquid, keep) {
  aff <- affinity_matrix(world)
  share <- layer_shares(vessel_volumes(vessel), aff)[, liquid]
  if (keep == "filtrate") {
    share <- share * aff[, liquid]
  }
  layer <- vessel
  layer$free <- vessel$free * share
  layer$bound <- numeric(length(vessel$bound))
  layer$residue <- 0
  layer$filler <- 0
  layer$catalyst <- numeric(length(vessel$catalyst))
  layer$liquids <- no_liquids()
  layer$liquids[[liquid]] <- vessel$liquids[[liquid]]
  rest <- vessel
  rest$free <- vessel$free - layer$free
  rest$liquids[[liquid]] <- 0
  kept <- if (keep == "rest") rest else layer
  gone <- if (keep == "rest") layer else rest
  rm <- vessel$removed
  rm$essence <- rm$essence + gone$free + gone$bound
  rm$residue <- rm$residue + gone$residue
  rm$filler <- rm$filler + gone$filler
  rm$liquids <- rm$liquids + gone$liquids
  kept$removed <- rm
  kept$sealed <- FALSE
  kept$set_pressure <- 1
  kept$pressure <- 1
  kept
}

#' Blending: brew a preparation in a fresh vessel and pour it into this one
#' @param vessel A vessel.
#' @param world A world.
#' @param preparation A recipe.
#' @returns The vessel after the preparation is poured in.
#' @noRd
op_blend <- function(vessel, world, preparation) {
  other <- new_vessel(world)
  for (step in preparation$steps) {
    other <- apply_step(other, step, world)
  }
  pour(vessel, other)
}

#' Pour a vessel into another
#'
#' The masses and `removed` add up, liquid by liquid for the layers. The
#' temperature is the mean of the two, weighted by content plus volume, and
#' the vessel is open afterwards. The brew is quenched only if both were, and
#' its coction is the shorter of the two; a vessel that holds nothing does not
#' count in either rule. A poured vessel that exploded is lost: all its mass
#' is counted in `removed`.
#' @param vessel The receiving vessel.
#' @param other The vessel poured in.
#' @returns The receiving vessel.
#' @noRd
pour <- function(vessel, other) {
  rm <- vessel$removed
  rm$essence <- rm$essence + other$removed$essence
  rm$residue <- rm$residue + other$removed$residue
  rm$filler <- rm$filler + other$removed$filler
  rm$liquids <- rm$liquids + other$removed$liquids
  vessel$events <- c(vessel$events, other$events)
  if (other$exploded) {
    rm$essence <- rm$essence + other$free + other$bound
    rm$residue <- rm$residue + other$residue
    rm$filler <- rm$filler + other$filler
    rm$liquids <- rm$liquids + other$liquids
    vessel$removed <- rm
    return(vessel)
  }
  vessel$removed <- rm
  weight <- c(
    vessel_content(vessel) + sum(vessel_volumes(vessel)),
    vessel_content(other) + sum(vessel_volumes(other))
  )
  holds <- weight > 0
  if (any(holds)) {
    vessel$temp <- sum(weight * c(vessel$temp, other$temp)) / sum(weight)
    vessel$quenched <- all(c(vessel$quenched, other$quenched)[holds])
    vessel$fired <- min(c(vessel$fired, other$fired)[holds])
  }
  vessel$liquids <- vessel$liquids + other$liquids
  vessel$free <- vessel$free + other$free
  vessel$bound <- vessel$bound + other$bound
  vessel$residue <- vessel$residue + other$residue
  vessel$filler <- vessel$filler + other$filler
  vessel$catalyst <- vessel$catalyst + other$catalyst
  vessel$sealed <- FALSE
  vessel$set_pressure <- 1
  vessel$pressure <- 1
  vessel
}

#' Explosion: a sealed vessel above its rating is lost.
#' @noRd
check_explosion <- function(vessel, world) {
  if (!vessel$sealed) {
    return(vessel)
  }
  vessel$pressure <- vessel_pressure(vessel, world)
  if (vessel$pressure > vessel$rating) {
    vessel$exploded <- TRUE
    vessel$events <- c(vessel$events, "explosion")
  }
  vessel
}

#' Boil-over: an open vessel heated above the boiling point of one of its
#' liquids loses 30% of that liquid and of the dissolved volatile essence in
#' its layer.
#' @noRd
boil_over <- function(vessel, world) {
  liq <- liquid_constants()
  volumes <- vessel_volumes(vessel)
  boiling <- volumes > 0 & vessel$temp > liq$boils
  if (!any(boiling)) {
    return(vessel)
  }
  aff <- affinity_matrix(world)
  dissolved <- layer_shares(volumes, aff) * aff
  volatile <- world$constants$boils < 200
  lost <- 0.3 * vessel$free * volatile * rowSums(dissolved[, boiling, drop = FALSE])
  vessel$free <- vessel$free - lost
  vessel$removed$essence <- vessel$removed$essence + lost
  spilt <- 0.3 * vessel$liquids * boiling
  vessel$liquids <- vessel$liquids - spilt
  vessel$removed$liquids <- vessel$removed$liquids + spilt
  vessel$events <- c(vessel$events, "boil_over")
  vessel
}

#' Ignition: the free flammable essence in the layers where it burns (oil)
#' burns to residue when its mass in grams times the temperature in degrees
#' Celsius exceeds 2000.
#' @noRd
check_ignition <- function(vessel, world) {
  flammable <- world$constants$flammable
  burns <- liquid_constants()$burns
  volumes <- vessel_volumes(vessel)
  if (!any(flammable) || !any(volumes[burns] > 0)) {
    return(vessel)
  }
  share <- rowSums(layer_shares(volumes, affinity_matrix(world))[, burns, drop = FALSE])
  burning <- vessel$free * flammable * share
  if (sum(burning) * vessel$temp > 2000) {
    vessel$free <- vessel$free - burning
    vessel$residue <- vessel$residue + sum(burning)
    vessel$events <- c(vessel$events, "ignition")
  }
  vessel
}
