#' The canonical world
#'
#' The canonical world is the one to practise on. It was made as every other
#' world of the course, but everything in it is open: its numbers, what its
#' ingredients hold, the inside of every brew. The functions whose names
#' start with `canon_` all act on it, on your computer, and on it only. What
#' is true of it alone says nothing of your own world.
#'
#' - `canon_essences()`: its essences, in the order of its wheel. Heat changes
#'   each essence into the next one, and the last into the first.
#' - `canon_ingredients()`: its ingredients, one of each type, and what one
#'   gram of each holds.
#' - `canon_potions()`: its potions, with a recipe for each. Its Codex holds
#'   those that are not `hidden`.
#' - `canon_signatures()`: the light that each of its essences absorbs, and
#'   that the residue (caput mortuum) absorbs, on the channels of the
#'   aetheroscope.
#'
#' @returns `canon_essences()` returns a data frame with one row per essence:
#'   `essence`; `elusive`, whether no ingredient carries it; `gate`, how open
#'   the gate to the next essence is, 1 for an open gate and close to 0 for a
#'   nearly closed one; `catalyst`, the ingredient that opens this gate (`NA`
#'   for a gate without one); then the columns of [essence_pool()].
#'
#'   `canon_ingredients()` returns a data frame with one row per ingredient:
#'   `id`; `kind` (see [ingredient_kinds()]); one column per essence, in grams
#'   per gram of the ingredient, free and bound together; `bound`, the share
#'   of its essence that is bound; and `filler`, in grams per gram.
#'
#'   `canon_potions()` returns a data frame with one row per potion: `potion`,
#'   its id, which [canon_brew()] gives; `name`; `key_1`, `key_2` and `key_3`,
#'   its key essences, beginning with the one that must weigh most (`key_3` is
#'   `NA` for a potion of two); `effect`; `nature`, `"stable"` or
#'   `"perilous"`, a perilous potion being lost unless its brew ends quenched;
#'   `class`, `"common"`, `"crafted"` or `"compound"`; `hidden`, whether the
#'   Codex does not know it (its `name` and `effect` are then `NA`); and
#'   `recipe`, the signature of a recipe that brews it (see
#'   [recipe_signature()]).
#'
#'   `canon_signatures()` returns a data frame with one row per channel of the
#'   aetheroscope: `nm`, its wavelength, then one column per essence, in the
#'   order of the wheel, and `residue`. Each gives the absorbance of 1 g per
#'   100 ml.
#' @seealso [canon_brew()] to brew in it, [canon_assay()] to read its bodies,
#'   [canon_data()] for its records of each week.
#' @name canonical
#' @examples
#' canon_essences()[, 1:6]
#' # what a gram of an ingredient holds
#' stuff <- canon_ingredients()
#' stuff[stuff$id == "ember_mica", ]
#' # the potions of the Codex, and the recipe of one of them
#' potions <- canon_potions()
#' potions[!potions$hidden, c("name", "key_1", "key_2", "nature", "class")]
#' potions$recipe[potions$potion == "sal_ferrum"]
#' # the light that its essences absorb
#' curves <- canon_signatures()
#' matplot(curves$nm, curves[, -1], type = "l", xlab = "nm", ylab = "absorbance")
NULL

#' @rdname canonical
#' @export
canon_essences <- function() {
  w <- canonical_world()
  k <- w$constants
  carried <- colSums(w$ingredients[w$essences]) > 0
  opens <- w$ingredients$id[match(w$essences, w$ingredients$catalyst)]
  columns <- setdiff(names(essence_pool()), "essence")
  data.frame(
    essence = w$essences, elusive = unname(!carried), gate = k$gate, catalyst = opens, k[columns]
  )
}

#' @rdname canonical
#' @export
canon_ingredients <- function() {
  w <- canonical_world()
  ing <- w$ingredients
  liquids <- names(liquid_constants()$density)
  data.frame(
    ing[c("id", "kind", w$essences)],
    bound = ing$beta, filler = 1 - rowSums(ing[c(w$essences, liquids)])
  )
}

#' @rdname canonical
#' @export
canon_potions <- function() {
  w <- canonical_world()
  pot <- w$potions
  key <- function(i) vapply(pot$keys, function(k) if (length(k) < i) NA_character_ else k[i], "")
  pages <- canon_data("week4")$codex
  page <- match(pot$id, page_potion(pages))
  perilous <- vapply(pot$keys, function(k) is_perilous(match(k, w$essences), length(w$essences)), TRUE)
  out <- data.frame(
    potion = pot$id, name = pages$name[page], key_1 = key(1), key_2 = key(2), key_3 = key(3),
    effect = pages$effect[page], nature = ifelse(perilous, "perilous", "stable"), class = pot$class,
    hidden = pot$hidden, recipe = pot$reference
  )
  out <- out[order(out$hidden, out$name, out$potion, method = "radix"), ]
  rownames(out) <- NULL
  out
}

#' @rdname canonical
#' @export
canon_signatures <- function() {
  spectra <- canonical_world()$spectra
  data.frame(nm = seq(1000, 2500, length.out = nrow(spectra)), spectra)
}

#' The potion of each page of the Codex
#' @param pages The Codex of the records of week 4.
#' @returns The ids of the potions: their key essences, joined by `_`.
#' @noRd
page_potion <- function(pages) {
  apply(pages[c("key_1", "key_2", "key_3")], 1, function(k) paste(k[!is.na(k)], collapse = "_"))
}

#' Brew in the canonical world
#'
#' Brews a recipe in a vessel of the canonical world. `canon_brew()` gives
#' what comes out, `canon_steps()` what the vessel holds after each step,
#' `canon_plot()` draws the brew through time, and `canon_shelf_life()` tells
#' how many days it keeps its grade, and how many it stays the same potion. A
#' brew has no noise: the same recipe always gives the same result. The
#' instruments read a brew as they read an ingredient (see [canon_assay()]).
#'
#' @param recipe A recipe (see [recipe()]), or its signature (see
#'   [recipe_signature()]).
#' @returns `canon_brew()` returns a list, printed in short: `potion`, the id
#'   of the potion (see [canon_potions()]), `"sludge"` or `"explosion"`;
#'   `name`, its name, `NA` for a brew that is no potion of the Codex;
#'   `grade`, `"crude"`, `"refined"` or `"pure"`, `NA` for a sludge;
#'   `potency`, the strength of the potion, in grams per 100 ml; `toxicity`;
#'   `stability`, a half-life in days; `colour`, in hexadecimal; `effects`,
#'   the fifteen effects of the trial, without noise; `events`, the accidents,
#'   among `"explosion"`, `"runaway"`, `"boil_over"` and `"ignition"`;
#'   `fired`, whether the brew had its coction, that is enough minutes of heat
#'   since its last addition; and `vessel`, the final state of the vessel,
#'   which [canon_contents()] gives as a table.
#'
#'   `canon_steps()` returns a data frame with one row per step: `step`, the
#'   operation in words, as `canon_plot()` shows it; `celsius`, the
#'   temperature of the vessel; the grams that it holds, in the columns of
#'   [canon_contents()]; and `lost`, the grams that have left it so far. The
#'   grams of a row, `lost` included, add up to what was put in.
#'
#'   `canon_plot()` returns a patchwork (a ggplot2 object), printed to draw it:
#'   the free essences, the residue, the liquids and the temperature through
#'   time. It needs the ggplot2 and patchwork packages.
#'
#'   `canon_shelf_life()` returns a list, printed as a table: `potion` and
#'   `grade`, those of the fresh brew; `celsius`; `best_before`, how many days
#'   it keeps its grade; `keeps`, how many days it stays the same potion, at
#'   any grade; and `checks`, a data frame with the `potion` and the `grade`
#'   after each of `days`.
#' @seealso [recipe()] to write a recipe, [canon_potions()] for recipes that
#'   work.
#' @export
#' @examples
#' tonic <- recipe() |>
#'   add("ember_mica", 19.2) |>
#'   add("pale_alum", 4.8) |>
#'   grind(3) |>
#'   dissolve("water", 200) |>
#'   heat(80, 20)
#' canon_brew(tonic)
#' # the same mix, heated for ten hours
#' mix <- recipe() |>
#'   add("ember_mica", 19.2) |>
#'   add("pale_alum", 4.8) |>
#'   grind(3) |>
#'   dissolve("water", 200)
#' canon_brew(mix |> heat(80, 600))
#' # the vessel after each step
#' canon_steps(tonic)
#' # in a cold store, then in a cellar at 18 degrees
#' canon_shelf_life(tonic)
#' canon_shelf_life(tonic, celsius = 18)$keeps
#' if (requireNamespace("ggplot2", quietly = TRUE) &&
#'   requireNamespace("patchwork", quietly = TRUE)) {
#'   recipe() |>
#'     add("brassy_glow_ash", 20) |>
#'     grind(3) |>
#'     dissolve("water", 100) |>
#'     seal() |>
#'     heat(200, 20) |>
#'     canon_plot()
#' }
canon_brew <- function(recipe) {
  out <- brew(canonical_world(), recipe)
  pages <- canon_data("week4")$codex
  out$name <- pages$name[match(out$potion, page_potion(pages))]
  out
}

#' @rdname canon_brew
#' @export
canon_steps <- function(recipe) {
  w <- canonical_world()
  if (is.character(recipe)) {
    recipe <- parse_signature(recipe)
  }
  trace <- brew(w, recipe, trace = TRUE, metrics = FALSE)$trace
  if (is.null(trace)) {
    stop("`recipe` has no step yet.", call. = FALSE)
  }
  bound <- rowSums(trace[paste0("bound_", w$essences)])
  density <- liquid_constants()$density
  liquids <- sweep(as.matrix(trace[paste0("ml_", names(density))]), 2, density, "*")
  colnames(liquids) <- names(density)
  tokens <- data.frame(step = seq_along(recipe$steps), token = step_tokens(recipe))
  data.frame(
    step = vapply(tokens$step, function(i) step_text(tokens, i), ""), celsius = trace$temp,
    stats::setNames(trace[paste0("free_", w$essences)], w$essences),
    bound = bound, residue = trace$residue, filler = trace$filler, liquids, lost = trace$removed
  )
}

#' @rdname canon_brew
#' @param potion The potion whose key essences are in colour: by default the
#'   one that the recipe brews, none for a sludge; `NA` for none.
#' @param title A title; by default the potion and the outcome.
#' @param theme A ggplot2 theme to draw on, complete or not, added to
#'   `ggplot2::theme_minimal(base_size = 9)`.
#' @param colours Named colours replacing some of the defaults: `key`, the key
#'   essences; `other`, the other essences and the instantaneous steps; `ink`,
#'   the vessel and the labels; and the shading of the timed steps, `heat`,
#'   `galvanize`, `distill` and `rest`.
#' @export
canon_plot <- function(recipe, potion = NULL, title = NULL, theme = NULL, colours = NULL) {
  plot_brew(canonical_world(), recipe, potion = potion, title = title, theme = theme, colours = colours)
}

#' @rdname canon_brew
#' @param celsius Where the brew is kept, in degrees Celsius: the cold store of
#'   the manufactories by default, 18 for a cellar.
#' @param days The days of rest after which the brew is read again.
#' @export
canon_shelf_life <- function(recipe, celsius = 4, days = c(7, 14, 30, 60, 90, 180, 365, 730)) {
  shelf_life(canonical_world(), recipe, celsius = celsius, days = days)
}

#' What a body of the canonical world holds
#'
#' A body holds five parts and nothing else: free essence, bound essence,
#' residue (the caput mortuum), filler and liquids. No instrument gives them:
#' you can read them here because the canonical world hides nothing.
#'
#' @param bodies What to look into: ids of [canon_ingredients()]; a brew of
#'   [canon_brew()]; or a list of brews and ids, named or not.
#' @param grams The mass of the ingredients: one number, or one for each of
#'   `bodies`. A brew is taken whole.
#' @returns A data frame with one row per body, in grams: `id`; the free
#'   essence, one column per essence in the order of the wheel; `bound`, all
#'   the bound essence together; `residue`; `filler`; and the liquids,
#'   `water`, `oil` and `mercury`. In an ingredient, the bound essence holds
#'   the essences in the same proportions as the free essence.
#' @seealso [canon_ingredients()] for the essence of a gram of each
#'   ingredient, [canon_steps()] for a brew step by step.
#' @export
#' @examples
#' canon_contents(c("ember_mica", "pale_alum"), grams = c(19.2, 4.8))
#' # the brew that these two make
#' recipe() |>
#'   add("ember_mica", 19.2) |>
#'   add("pale_alum", 4.8) |>
#'   grind(3) |>
#'   dissolve("water", 200) |>
#'   heat(80, 20) |>
#'   canon_brew() |>
#'   canon_contents()
canon_contents <- function(bodies = canon_ingredients()$id, grams = 1) {
  w <- canonical_world()
  if (inherits(bodies, c("aw_body", "aw_outcome"))) {
    bodies <- list(bodies)
  }
  if (!length(grams) %in% c(1L, length(bodies))) {
    stop("`grams` must be one number, or one for each of `bodies`.", call. = FALSE)
  }
  ids <- if (is.character(bodies)) bodies else names(bodies)
  held <- Map(
    function(x, g) if (inherits(x, "aw_body")) x else as_body(w, x, g),
    as.list(bodies), rep_len(grams, length(bodies))
  )
  held <- as_bodies(w, stats::setNames(held, ids))
  parts <- body_parts(held, length(w$essences))
  colnames(parts$free) <- w$essences
  data.frame(
    id = names(held), parts$free, bound = rowSums(parts$bound), residue = parts$residue,
    filler = parts$filler, parts$liquids
  )
}

#' The instruments, on the canonical world
#'
#' Each function reads bodies of the canonical world with one instrument of the
#' Guild, or with the aetheroscope. Every reading is noisy, and reading a body
#' again gives a different one: call [set.seed()] first to get the same
#' reading again. `noise = FALSE` gives what the instrument would read
#' without its noise, that is what the laws give.
#'
#' - `canon_assay()`: the sheet of the assay office, the state of the body and
#'   the traits of its dry matter (see [assay_traits()]).
#' - `canon_acidity()`: the pH of a water extract of the dry matter.
#' - `canon_loss_on_heating()`: what 1 g of dry matter loses in an hour in an
#'   open dish.
#' - `canon_examine()`: a body in a vessel, read by the examiner (its colour,
#'   viscosity and smells) and by the trial (its effects on test subjects).
#' - `canon_aetheroscope()`: the light that a body absorbs, on 200 channels
#'   from 1000 to 2500 nm.
#'
#' A brew that holds several layers is shaken just before `canon_examine()`
#' and `canon_aetheroscope()` read it, so that they read the mixture and not
#' one layer.
#'
#' The records of the weeks were read in the same way, on other bodies (see
#' [canon_data()]).
#'
#' @inheritParams canon_contents
#' @param bodies What to read: ids of [canon_ingredients()]; a brew of
#'   [canon_brew()]; or a list of brews and ids, named or not. By default,
#'   the instruments of the assay office read all the ingredients;
#'   `canon_examine()` and `canon_aetheroscope()` have no default.
#' @param panelists How many panelists smell and taste each body. The reading
#'   is the mean of their ratings.
#' @param noise Whether the readings are noisy.
#' @returns A data frame with one row per body, `id` first, then the readings:
#'   for `canon_assay()`, one column per trait of
#'   `assay_traits(smell = "A", taste = "C")`; for `canon_acidity()`, `ph`; for
#'   `canon_loss_on_heating()`, `loss_<celsius>` for each temperature, the
#'   share of the mass lost; for `canon_examine()`, `colour_r`, `colour_g`,
#'   `colour_b`, `viscosity` (`NA` for a body without liquid), the smells
#'   (`smell_<descriptor>`) and the effects (`effect_01` to `effect_15`); for
#'   `canon_aetheroscope()`, `ch001` to `ch200`. A pure liquid has no dry
#'   matter: its readings on the dry matter are `NA`.
#' @seealso [canon_contents()] for what the bodies hold.
#' @export
#' @examples
#' sheet <- canon_assay()
#' dim(sheet)
#' two <- c("ember_mica", "pale_alum")
#' canon_assay(two)[, 1:9]
#' # a second reading differs, and set.seed() gives the same one again
#' canon_acidity(two)
#' canon_acidity(two)
#' set.seed(1)
#' canon_acidity(two)
#' set.seed(1)
#' canon_acidity(two)
#' # Vapor boils below 100 degrees and Phlogiston at 160
#' canon_loss_on_heating(c("brassy_glow_ash", "red_nitre"))
#' # a brew, beside a sludge of the same ingredients
#' mix <- recipe() |>
#'   add("ember_mica", 19.2) |>
#'   add("pale_alum", 4.8) |>
#'   grind(3) |>
#'   dissolve("water", 200)
#' brews <- list(
#'   tonic = canon_brew(mix |> heat(80, 20)),
#'   sludge = canon_brew(mix |> heat(80, 600))
#' )
#' canon_examine(brews)[, 1:8]
#' curve <- canon_aetheroscope(brews$tonic)
#' plot(canon_signatures()$nm, unlist(curve[-1]), type = "l", xlab = "nm", ylab = "absorbance")
canon_assay <- function(bodies = canon_ingredients()$id, panelists = 1, noise = TRUE) {
  assay(practice_world(noise), bodies, session_seed(noise), panelists = panelists)
}

#' @rdname canon_assay
#' @export
canon_acidity <- function(bodies = canon_ingredients()$id, noise = TRUE) {
  acidity(practice_world(noise), bodies, session_seed(noise))
}

#' @rdname canon_assay
#' @param celsius The temperatures of the dish, in degrees Celsius: by default
#'   the two of the assay office.
#' @export
canon_loss_on_heating <- function(bodies = canon_ingredients()$id, celsius = c(80, 150), noise = TRUE) {
  w <- practice_world(noise)
  losses <- lapply(celsius, function(t) loss_on_heating(w, bodies, session_seed(noise), t))
  out <- losses[[1]]["id"]
  for (i in seq_along(celsius)) {
    out[[paste0("loss_", celsius[i])]] <- losses[[i]]$loss
  }
  out
}

#' @rdname canon_assay
#' @export
canon_examine <- function(bodies, panelists = 1, noise = TRUE) {
  seen <- examine(practice_world(noise), bodies, session_seed(noise), panelists = panelists)
  seen[!grepl("^ch[0-9]{3}$", names(seen))]
}

#' @rdname canon_assay
#' @export
canon_aetheroscope <- function(bodies, noise = TRUE) {
  w <- practice_world(noise)
  bodies <- as_bodies(w, bodies)
  conc <- body_concentrations(body_parts(bodies, length(w$essences)))
  y <- aetheroscope(w, conc$free, conc$residue, sigma = w$globals$noise_spectrum, seed = session_seed(noise))
  data.frame(id = names(bodies), y)
}

#' The canonical world, with or without the noise of its instruments
#' @param noise Whether its instruments are noisy.
#' @returns A world.
#' @noRd
practice_world <- function(noise) {
  if (!isTRUE(noise) && !isFALSE(noise)) {
    stop("`noise` must be TRUE or FALSE.", call. = FALSE)
  }
  w <- canonical_world()
  if (!noise) {
    w$globals[startsWith(names(w$globals), "noise_")] <- 0
  }
  w
}

#' A seed of the engine from the session's own random numbers
#'
#' The engine reads its noise from a seed. A reading of the canonical world
#' takes one from the session's stream, so that each call gives a different
#' reading and [set.seed()] gives the same one again. A reading without noise
#' takes nothing from the stream.
#' @param noise Whether the reading is noisy.
#' @returns A seed.
#' @noRd
session_seed <- function(noise = TRUE) {
  draw <- if (noise) paste(sample.int(.Machine$integer.max, 8L), collapse = " ") else "without noise"
  derive_seed(strrep("0", 64), draw)
}
