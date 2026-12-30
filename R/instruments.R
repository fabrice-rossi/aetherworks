#' Bodies
#'
#' A body is what an instrument reads: an ingredient, a bottled potion, a
#' brew or a mixture. It holds free and bound essence (grams, one entry per
#' essence of the world in wheel order), caput mortuum (`residue`), inert
#' `filler` and `liquids` (grams of water, oil and mercury). `as_body()`
#' makes the body of a given mass of an ingredient or of a bottled potion
#' (`"@<potion>"`, see [add()]), or takes the contents of a brewed vessel.
#' Bodies are plain lists of numbers: the body of a mixture is the sum of
#' those of what is mixed, part by part.
#'
#' @param world A world.
#' @param x An ingredient id, `"@"` followed by a potion id, or an outcome
#'   of [brew()].
#' @param grams The mass of the body, for an ingredient or a potion.
#' @returns A body (class `aw_body`): a list of `free`, `bound`, `residue`,
#'   `filler` and `liquids`.
#' @keywords internal
#' @export
#' @examples
#' w <- canonical_world()
#' as_body(w, "glim_borax", 10)
#' as_body(w, brew(w, "glim_borax:10|S:water:100|H90:20"))$liquids
as_body <- function(world, x, grams = 1) {
  check_world(world)
  if (inherits(x, "aw_outcome")) {
    v <- x$vessel
    if (v$exploded) {
      stop("An exploded brew is lost: there is nothing to read.", call. = FALSE)
    }
    return(new_body(v$free, v$bound, v$residue, v$filler, v$liquids))
  }
  if (!is.character(x) || length(x) != 1 || is.na(x)) {
    stop("`x` must be an ingredient id, `@` and a potion id, or an outcome of brew().", call. = FALSE)
  }
  if (!is.numeric(grams) || length(grams) != 1 || !is.finite(grams) || grams <= 0) {
    stop("`grams` must be a single positive number.", call. = FALSE)
  }
  b <- if (startsWith(x, "@")) bottled_potion(world, substring(x, 2)) else ingredient_body(world, x)
  new_body(grams * b$free, grams * b$bound, grams * b$residue, grams * b$filler, grams * b$liquids)
}

#' A body from its parts
#' @param free,bound Grams of free and bound essence, in wheel order.
#' @param residue,filler Grams of residue and filler.
#' @param liquids Grams of water, oil and mercury.
#' @returns A body.
#' @noRd
new_body <- function(free, bound, residue, filler, liquids) {
  structure(
    list(free = free, bound = bound, residue = residue, filler = filler, liquids = liquids),
    class = "aw_body"
  )
}

#' @export
print.aw_body <- function(x, ...) {
  cat(sprintf(
    "<aw_body> %.4g g: essence %.4g g (%.4g bound), residue %.4g g, filler %.4g g, liquids %.4g g\n",
    sum(x$free) + sum(x$bound) + x$residue + x$filler + sum(x$liquids),
    sum(x$free) + sum(x$bound), sum(x$bound), x$residue, x$filler, sum(x$liquids)
  ))
  invisible(x)
}

#' Bodies to read, from what a caller passes
#' @param world A world.
#' @param bodies Ingredient ids (and `@` potion ids), a body or an outcome,
#'   or a list of them.
#' @returns A named list of bodies: names from `bodies`, or the ids, or
#'   `body_<i>`.
#' @noRd
as_bodies <- function(world, bodies) {
  if (inherits(bodies, c("aw_body", "aw_outcome"))) {
    bodies <- list(bodies)
  }
  if (is.character(bodies)) {
    bodies <- stats::setNames(as.list(bodies), bodies)
  }
  if (!is.list(bodies) || !length(bodies)) {
    stop("`bodies` must be ingredient ids, a body or an outcome, or a list of them.", call. = FALSE)
  }
  ids <- names(bodies)
  if (is.null(ids)) {
    ids <- rep("", length(bodies))
  }
  ids[!nzchar(ids)] <- sprintf("body_%d", which(!nzchar(ids)))
  out <- lapply(bodies, function(b) if (inherits(b, "aw_body")) b else as_body(world, b))
  stats::setNames(out, ids)
}

#' The parts of a list of bodies, as matrices
#' @param bodies A list of bodies.
#' @param n Number of essences.
#' @returns A list: `free`, `bound` and `liquids` (one row per body),
#'   `residue` and `filler` (vectors).
#' @noRd
body_parts <- function(bodies, n) {
  part <- function(name, len) {
    matrix(unlist(lapply(bodies, `[[`, name), use.names = FALSE), ncol = len, byrow = TRUE)
  }
  liquids <- part("liquids", 3)
  colnames(liquids) <- names(liquid_constants()$density)
  list(
    free = part("free", n), bound = part("bound", n), liquids = liquids,
    residue = vapply(bodies, `[[`, 0, "residue", USE.NAMES = FALSE),
    filler = vapply(bodies, `[[`, 0, "filler", USE.NAMES = FALSE)
  )
}

#' Noise factor of an instrument grade
#' @param grade `"brass"`, `"silver"` or `"gilded"`.
#' @returns 1, 0.5 or 0.25.
#' @noRd
grade_factor <- function(grade) {
  c(brass = 1, silver = 0.5, gilded = 0.25)[[grade]]
}

#' Latent values of the trait map
#'
#' A row responds to the essence content linearly, or by Fechner's law when
#' the model has a reference content `a_ref` and the row is marked
#' `fechner`. Under Fechner's law, a row responds to log(1 + a / a0) minus
#' its value at the reference content, with its loadings divided by 8. The
#' other rows of such a model respond to a - a_ref. Both are centred on the
#' reference content, so that the offsets `mu` place the typical body.
#' @param model A trait model.
#' @param rows Indices of its latent rows to compute.
#' @param a Essence content (one row per body, one column per essence).
#' @param r Residue content, one per body.
#' @param beta Bound share, one per body.
#' @returns A matrix, one row per body and one column per latent row.
#' @noRd
trait_latent <- function(model, rows, a, r, beta) {
  if (!is.null(model$a_ref)) {
    L <- model$loadings[rows, , drop = FALSE]
    a <- a[, colnames(L), drop = FALSE]
    ref <- matrix(model$a_ref[colnames(L)], nrow(a), ncol(L), byrow = TRUE)
    z <- (a - ref) %*% t(L)
    fe <- which(model$rows$fechner[rows])
    if (length(fe) > 0) {
      z[, fe] <- (log1p(a / model$a0) - log1p(ref / model$a0)) %*% t(L[fe, , drop = FALSE] / 8)
    }
    z <- z + outer(r, model$residue[rows]) + outer(beta, model$rows$beta[rows])
    return(sweep(z, 2, model$rows$mu[rows], "+"))
  }
  z <- a %*% t(model$loadings[rows, , drop = FALSE]) +
    outer(r, model$residue[rows]) + outer(beta, model$rows$beta[rows])
  z <- sweep(z, 2, model$rows$mu[rows], "+")
  inter <- model$interactions
  for (k in seq_len(nrow(inter))) {
    col <- match(inter$row[k], rows)
    if (!is.na(col)) {
      z[, col] <- z[, col] + inter$coef[k] * a[, inter$first[k]] * a[, inter$second[k]]
    }
  }
  z
}

#' Cut latent values into ordinal ratings 0 to 4
#' @param z Latent values.
#' @returns Integer ratings.
#' @noRd
ordinal_ratings <- function(z) {
  findInterval(z, c(-1.5, -0.5, 0.5, 1.5))
}

#' The ratings of a panel
#'
#' Each panelist rates every smell and taste 0 to 4: the latent value plus
#' a noise of their own, cut into ordinal ratings.
#' @param z0 Latent values without noise, one column per smell or taste.
#' @param sd The standard deviation of a panelist's noise, one per smell or
#'   taste.
#' @param first The standard normal noise of the first panelist, as `z0`.
#' @param seed The seed of the other panelists' noise.
#' @param panelists The number of panelists.
#' @returns A list of `panelists` integer matrices as `z0`, one per
#'   panelist.
#' @noRd
panel_ratings_of <- function(z0, sd, first, seed, panelists) {
  rate <- function(noise) {
    matrix(ordinal_ratings(z0 + sweep(noise, 2, sd, "*")), nrow(z0), dimnames = dimnames(z0))
  }
  others <- if (panelists > 1) {
    with_rng(seed, lapply(seq_len(panelists - 1), function(i) {
      matrix(stats::rnorm(length(z0)), nrow(z0))
    }))
  }
  lapply(c(list(first), others), rate)
}

#' The mean ratings of a panel
#'
#' The panel gives the mean of its panelists' ratings
#' (`panel_ratings_of()`); with one panelist, the ratings themselves.
#' @inheritParams panel_ratings_of
#' @returns A matrix as `z0`: integers 0 to 4 with one panelist, the means
#'   of the ratings otherwise.
#' @noRd
panel_means <- function(z0, sd, first, seed, panelists) {
  ratings <- panel_ratings_of(z0, sd, first, seed, panelists)
  if (panelists == 1) {
    return(ratings[[1]])
  }
  Reduce(`+`, ratings) / panelists
}

#' The latent values of an assay and their noise
#'
#' What [assay()] and [panel_ratings()] share: the parts of the bodies,
#' their latent values on the world's trait map, and the instrument's
#' noise on them, drawn from `seed`.
#' @inheritParams assay
#' @param g The grade's factor (`grade_factor()`).
#' @returns A list: `parts` (`body_parts()`), `essence`, `dry`, `has_dry`,
#'   `z0` (latent values, one column per latent row of the trait map),
#'   `noise` (standard normal, as `z0`), `spec` (the world's traits) and
#'   `ord` (the latent rows of the smells and tastes).
#' @noRd
assay_latent <- function(world, bodies, seed, g) {
  model <- world$traits
  if (is.null(model)) {
    stop(sprintf("World `%s` has no trait model.", world$id), call. = FALSE)
  }
  n <- length(world$essences)
  parts <- body_parts(bodies, n)
  essence <- parts$free + parts$bound
  colnames(essence) <- world$essences
  dry <- rowSums(essence) + parts$residue + parts$filler
  has_dry <- dry > 0
  per <- ifelse(has_dry, dry, 1)
  a <- essence / per
  held <- rowSums(essence)
  beta <- ifelse(held > 0, rowSums(parts$bound) / ifelse(held > 0, held, 1), 0)
  rows <- model$rows
  z0 <- trait_latent(model, seq_len(nrow(rows)), a, parts$residue / per, beta)
  noise <- with_rng(seed, matrix(stats::rnorm(length(z0)), nrow(z0)))
  spec <- world_traits(world)
  ord <- which(rows$trait %in% spec$trait[spec$type == "ordinal"])
  list(parts = parts, essence = essence, dry = dry, has_dry = has_dry, z0 = z0, noise = noise,
    spec = spec, ord = ord)
}

#' Check a number of panelists
#' @param panelists The argument.
#' @returns The number of panelists, an integer.
#' @noRd
check_panelists <- function(panelists) {
  if (!is.numeric(panelists) || length(panelists) != 1 || is.na(panelists) || panelists < 1 ||
    panelists != round(panelists)) {
    stop("`panelists` must be a whole number, 1 or more.", call. = FALSE)
  }
  as.integer(panelists)
}

#' Assay bodies
#'
#' The assayers first separate the liquid of a body: they weigh it and name
#' it, then dry what remains and read the dry matter. A sheet holds the three
#' traits of the state and the 40 traits of the dry matter of
#' [assay_traits()], for the world's smell and taste panels:
#'
#' - the **state** follows the composition by law (see [assay_traits()]);
#' - the **density** of the dry matter is its mass divided by its volume, from
#'   the densities of its essences (`world$constants$density`), of the filler
#'   and of the residue;
#' - the **colour** of the dry matter, a powder, is the light it sends back,
#'   by the Kubelka-Munk law of diffuse reflectance (see [examine()]), with
#'   the noise `noise_colour` on each channel;
#' - the **smells** and the **tastes** are rated by a panel. Each of them
#'   depends on some of the essences, by the law of Fechner: above a
#'   threshold, multiplying the content of these essences by the same factor
#'   always adds the same number of points. Free and bound essence count
#'   alike;
#' - **every other trait** depends on the essences too. Some of them follow a
#'   property of the essences, and do so in every world (see
#'   [assay_traits()]).
#'
#' How the smells, the tastes and the traits that follow no property depend
#' on the essences differs from world to world. The residue makes a body
#' darker and more porous, and raises one smell. The filler changes only the
#' density, but it dilutes the essences. The liquids change nothing but the
#' state, since they are removed first.
#'
#' Each panelist rates every smell and every taste from 0 to 4, with a noise
#' of their own, and the sheet gives the mean of their ratings. With one
#' panelist the ratings are whole numbers. With more they are nearly
#' continuous, and their noise is divided by the square root of the number of
#' panelists.
#'
#' An instrument has three grades, brass, silver and gilded, and each grade
#' has half the noise of the one before. The traits of the dry matter are
#' `NA` for a body without any (a pure liquid).
#'
#' @param world A world that has a trait model (see [make_world()]).
#' @param bodies What to assay: ingredient ids (by default every ingredient
#'   of the world; `"@<potion>"` for a gram of a bottled potion), a body (see
#'   [as_body()]) or an outcome of [brew()], or a list of them, named or not.
#' @param seed A seed for the noise (a 64-character hexadecimal digest, see
#'   [with_rng()]): one assay sheet per seed.
#' @param grade The grade of the instrument: `"brass"`, `"silver"` or
#'   `"gilded"`.
#' @param panelists The number of panelists who smell and taste each body
#'   (1 by default).
#' @returns A data frame: `id`, then one column per trait (numeric,
#'   logical, or a factor for the texture and the liquid). The smells and
#'   tastes are integers 0 to 4 with one panelist, and the means of the
#'   panelists' ratings otherwise.
#' @keywords internal
#' @export
#' @examples
#' w <- canonical_world()
#' sheet <- assay(w, seed = derive_seed(strrep("0", 64), "example"))
#' dim(sheet)
#' head(sheet[, 1:8])
#' # the same ingredient, as it is and soaked in its weight of water
#' soaked <- as_body(w, "glim_borax", 10)
#' soaked$liquids[["water"]] <- 30
#' assay(w, list(dry = as_body(w, "glim_borax", 10), soaked = soaked),
#'   derive_seed(strrep("0", 64), "soaked"),
#'   grade = "gilded"
#' )[, 1:8]
#' # the ratings of one panelist, and the means of sixteen
#' one <- assay(w, "dried_syrup_petal", derive_seed(strrep("0", 64), "panel"))
#' sixteen <- assay(w, "dried_syrup_petal", derive_seed(strrep("0", 64), "panel"), panelists = 16)
#' senses <- grep("^(smell|taste)_", names(one))
#' rbind(one[, senses], sixteen[, senses])
assay <- function(world, bodies = world$ingredients$id, seed,
                  grade = c("brass", "silver", "gilded"), panelists = 1) {
  check_world(world)
  grade <- match.arg(grade)
  panelists <- check_panelists(panelists)
  g <- grade_factor(grade)
  bodies <- as_bodies(world, bodies)
  gl <- world$globals
  lat <- assay_latent(world, bodies, seed, g)
  parts <- lat$parts
  essence <- lat$essence
  dry <- lat$dry
  has_dry <- lat$has_dry
  z0 <- lat$z0
  noise <- lat$noise
  spec <- lat$spec
  ord <- lat$ord
  rows <- world$traits$rows
  z <- z0 + sweep(noise, 2, rows$sd * gl$noise_trait * g, "*")
  z[!has_dry, ] <- NA
  senses <- panel_means(
    z0[, ord, drop = FALSE], rows$sd[ord] * gl$noise_trait * g, noise[, ord, drop = FALSE],
    derive_seed(seed, "panelists"), panelists
  )
  senses[!has_dry, ] <- NA

  volumes <- body_volumes(parts, world)
  liquid_mass <- rowSums(parts$liquids)
  liquid_volume <- volumes$liquids
  solid_volume <- volumes$solids
  is_liquid <- volumes$liquid
  main <- ifelse(liquid_mass > 0, colnames(parts$liquids)[max.col(liquid_volume, ties.method = "first")], "none")
  weighed <- with_rng(derive_seed(seed, "liquid_share"), stats::rnorm(length(bodies), 0, gl$noise_liquid_share * g))
  share <- ifelse(liquid_mass > 0, stats::plogis(stats::qlogis(liquid_mass / (dry + liquid_mass)) + weighed), 0)
  density_noise <- with_rng(derive_seed(seed, "density"), stats::rnorm(length(bodies), 0, gl$noise_density * g))
  density <- ifelse(has_dry, dry / solid_volume * exp(density_noise), NA_real_)
  per <- ifelse(has_dry, dry, 1)
  colour <- reflected_colour(essence / per, parts$residue / per, world)
  colour <- colour + with_rng(derive_seed(seed, "colour"), matrix(stats::rnorm(length(colour), 0, gl$noise_colour * g), nrow(colour)))
  colour <- pmin(pmax(colour, 0), 1)
  colour[!has_dry, ] <- NA

  out <- data.frame(id = names(bodies))
  for (t in seq_len(nrow(spec))) {
    trait <- spec$trait[t]
    cols <- which(rows$trait == trait)
    zt <- z[, cols[1]]
    out[[trait]] <- switch(trait,
      texture = factor(ifelse(is_liquid, "liquid",
        rows$level[cols][max.col(z[, cols, drop = FALSE], ties.method = "first")]
      ), levels = spec$levels[[t]]),
      liquid = factor(main, levels = spec$levels[[t]]),
      liquid_share = share,
      density = density,
      colour_r = colour[, 1],
      colour_g = colour[, 2],
      colour_b = colour[, 3],
      switch(spec$type[t],
        continuous = spec$lo[t] + (spec$hi[t] - spec$lo[t]) * stats::plogis(zt),
        ordinal = senses[, match(cols[1], ord)],
        binary = zt > 0
      )
    )
  }
  out
}

#' The ratings of each panelist
#'
#' The smells and tastes of [assay()] are the means of the ratings of a
#' panel. `panel_ratings()` gives the ratings themselves: each panelist's
#' card for each body, with a rating 0 to 4 per smell and taste. With the
#' same world, bodies, seed, grade and panelists as an assay, the mean of
#' the ratings of a body over the panelists is what its assay sheet gives.
#'
#' @inheritParams assay
#' @returns A data frame with one row per body and panelist, the bodies in
#'   the order given within each panelist: `id`, `panelist` (1 to
#'   `panelists`), then one column per smell and taste, integers 0 to
#'   4 (`NA` for a body without dry matter).
#' @keywords internal
#' @export
#' @examples
#' w <- canonical_world()
#' seed <- derive_seed(strrep("0", 64), "panel")
#' cards <- panel_ratings(w, c("dried_syrup_petal", "glim_borax"), seed, panelists = 4)
#' cards[, 1:6]
#' # their means are what the assay gives with the same panel
#' sheet <- assay(w, c("dried_syrup_petal", "glim_borax"), seed, panelists = 4)
#' aggregate(cards["smell_smoky"], cards["id"], mean)
#' sheet[c("id", "smell_smoky")]
panel_ratings <- function(world, bodies = world$ingredients$id, seed,
                          grade = c("brass", "silver", "gilded"), panelists = 1) {
  check_world(world)
  grade <- match.arg(grade)
  panelists <- check_panelists(panelists)
  g <- grade_factor(grade)
  bodies <- as_bodies(world, bodies)
  lat <- assay_latent(world, bodies, seed, g)
  rows <- world$traits$rows
  ord <- lat$ord
  ratings <- panel_ratings_of(
    lat$z0[, ord, drop = FALSE], rows$sd[ord] * world$globals$noise_trait * g, lat$noise[, ord, drop = FALSE],
    derive_seed(seed, "panelists"), panelists
  )
  senses <- rows$trait[ord]
  cards <- lapply(seq_len(panelists), function(k) {
    r <- ratings[[k]]
    r[!lat$has_dry, ] <- NA
    colnames(r) <- senses
    cbind(data.frame(id = names(bodies), panelist = k), as.data.frame(r))
  })
  out <- do.call(rbind, cards)
  rownames(out) <- NULL
  out
}

#' Read the acidity of bodies
#'
#' The pH meter of the assay office. Like the assayers (see [assay()]), it
#' reads the dry matter of a body: 1 g of it, ground fine (`grind(3)`),
#' steeped in 100 ml of water and filtered (`decant("water", "filtrate")`),
#' so that only the essence dissolved in the water counts. In every world,
#' one of the essences that the ingredients carry is a weak acid and another
#' a strong alkali (`acid`, `pka` and `alkali` in `world$constants`; see
#' [essence_pool()]). The reading consumes no essence.
#'
#' The pH of the filtrate is the one for which the electric charges in the
#' water balance,
#' \deqn{[H^+] + C_b = \sum_j C_j K_j / (K_j + [H^+]) + K_w / [H^+],}{[H+] + Cb = sum_j Cj Kj / (Kj + [H+]) + Kw / [H+],}
#' with \eqn{C_j}{Cj} the moles per litre of acid j, \eqn{K_j}{Kj} its
#' dissociation constant, \eqn{C_b}{Cb} the moles per litre of alkali and
#' \eqn{K_w = 10^{-14}}{Kw = 1e-14}. With a single acid in excess over the
#' alkali, the pH is pKa + log10(alkali / (acid - alkali)). It then depends
#' only on the ratio of two essences: neither the filler that dilutes them
#' nor the share that is bound changes it. Where acid and alkali balance, the
#' pH jumps by several units. When there is more alkali than acid, it depends
#' on the concentration of the alkali in excess. Without acid or alkali, the
#' pH is 7.
#'
#' The noise is Gaussian on the pH scale: its standard deviation is
#' `noise_ph` at the brass grade, half of it at silver and a quarter at
#' gilded. The reading of a body without dry matter (a pure liquid) is `NA`.
#'
#' @inheritParams assay
#' @param bodies What to read: ingredient ids (by default every ingredient
#'   of the world; `"@<potion>"` for a bottled potion), a body (see
#'   [as_body()]) or an outcome of [brew()], or a list of them, named or not.
#' @returns A data frame: `id` and `ph`.
#' @keywords internal
#' @export
#' @examples
#' w <- canonical_world()
#' seed <- derive_seed(strrep("0", 64), "example")
#' head(acidity(w, seed = seed, grade = "gilded"))
#' # the pH of a brew is that of its dry matter, as for an ingredient
#' brewed <- brew(w, "dried_ochre_bulb:10|S:water:100|H90:20")
#' acidity(w, list(bulb = "dried_ochre_bulb", brewed = brewed), seed, grade = "gilded")
acidity <- function(world, bodies = world$ingredients$id, seed,
                    grade = c("brass", "silver", "gilded")) {
  check_world(world)
  grade <- match.arg(grade)
  bodies <- as_bodies(world, bodies)
  ph <- vapply(bodies, function(b) ph_of(water_extract(b, world), world), numeric(1), USE.NAMES = FALSE)
  noise <- with_rng(seed, stats::rnorm(length(bodies), 0, world$globals$noise_ph * grade_factor(grade)))
  data.frame(id = names(bodies), ph = ph + noise)
}

#' Weigh the loss of bodies on heating
#'
#' The balance of the assay office. Like the assayers (see [assay()]), it
#' reads the dry matter of a body: 1 g of it is heated in an open dish at a
#' temperature for an hour, then weighed again. What the dish loses is the
#' essence that evaporated. The further the dish is above the boiling point
#' of an essence (`boils` in `world$constants`, from [essence_pool()]), the
#' faster this essence evaporates. Only free essence evaporates, but the heat
#' frees bound essence during the hour, part of it at 80 degrees and nearly
#' all of it at 150. The filler and the residue stay in the dish. The
#' essences of the dry matter also change into one another while it is hot,
#' but slowly, since they have no liquid to meet in.
#'
#' The noise is Gaussian on the share lost: its standard deviation is
#' `noise_loss` at the brass grade, half of it at silver and a quarter at
#' gilded. The reading of a body without dry matter (a pure liquid) is `NA`.
#'
#' @inheritParams acidity
#' @param celsius The temperature of the dish, in degrees Celsius.
#' @param minutes How long the dish is heated.
#' @returns A data frame: `id` and `loss`, the share of the mass of the dry
#'   matter lost, between 0 and 1 before noise.
#' @keywords internal
#' @export
#' @examples
#' w <- canonical_world()
#' seed <- derive_seed(strrep("0", 64), "example")
#' # Vapor boils at 90 degrees in the canonical world, Phlogiston at 160
#' ids <- c("dried_ochre_bulb", "glim_borax")
#' loss_on_heating(w, ids, seed, 80, grade = "gilded")
#' loss_on_heating(w, ids, seed, 150, grade = "gilded")
loss_on_heating <- function(world, bodies = world$ingredients$id, seed, celsius, minutes = 60,
                            grade = c("brass", "silver", "gilded")) {
  check_world(world)
  grade <- match.arg(grade)
  celsius <- check_amount(celsius, "celsius", 0)
  minutes <- check_amount(minutes, "minutes", 0)
  bodies <- as_bodies(world, bodies)
  loss <- vapply(bodies, function(b) {
    dry <- sum(b$free) + sum(b$bound) + b$residue + b$filler
    if (dry <= 0) {
      return(NA_real_)
    }
    v <- new_vessel(world)
    v$free <- b$free / dry
    v$bound <- b$bound / dry
    v$residue <- b$residue / dry
    v$filler <- b$filler / dry
    v <- op_heat(v, world, celsius, minutes)
    1 - (sum(v$free) + sum(v$bound) + v$residue + v$filler)
  }, numeric(1), USE.NAMES = FALSE)
  sd <- world$globals$noise_loss
  if (is.null(sd)) {
    sd <- default_globals()$noise_loss
  }
  noise <- with_rng(seed, stats::rnorm(length(bodies), 0, sd * grade_factor(grade)))
  data.frame(id = names(bodies), loss = loss + noise)
}

#' The essence dissolved in the water extract of a body
#'
#' 1 g of the body's dry matter, ground fine (intensity 3), steeped in 100
#' ml of water and filtered.
#' @param body A body.
#' @param world A world.
#' @returns Grams of each essence in the filtrate (wheel order), or `NULL`
#'   for a body without dry matter.
#' @noRd
water_extract <- function(body, world) {
  dry <- sum(body$free) + sum(body$bound) + body$residue + body$filler
  if (dry <= 0) {
    return(NULL)
  }
  v <- new_vessel(world)
  v$free <- body$free / dry
  v$bound <- body$bound / dry
  v$residue <- body$residue / dry
  v$filler <- body$filler / dry
  v <- op_dissolve(op_grind(v, 3), "water", 100)
  op_decant(v, world, "water", "filtrate")$free
}

#' pH of a water extract, by its charge balance
#' @param dissolved Grams of each essence dissolved (wheel order), or
#'   `NULL` (no dry matter).
#' @param world A world.
#' @param litres The volume of water.
#' @returns The pH, or `NA` for `NULL`.
#' @noRd
ph_of <- function(dissolved, world, litres = 0.1) {
  if (is.null(dissolved)) {
    return(NA_real_)
  }
  k <- world$constants
  acids <- which(k$acid > 0)
  ca <- k$acid[acids] * dissolved[acids] / litres
  ka <- 10^-k$pka[acids]
  cb <- sum(k$alkali * dissolved) / litres
  balance <- function(lh) {
    h <- 10^lh
    h + cb - sum(ca * ka / (ka + h)) - 1e-14 / h
  }
  -stats::uniroot(balance, c(-16, 2), tol = 1e-10)$root
}

#' Read brews with the aetheroscope
#'
#' The aetheroscope reads the absorbance of a brew on 200 channels, evenly
#' spaced in wavelength from 1000 to 2500 nm. By the law of Beer and Lambert,
#' the absorbance is a sum: each free essence, and the residue, adds its
#' spectral signature times its concentration, in g per 100 ml. Every channel
#' has an independent Gaussian noise of standard deviation `sigma` (0.04 for
#' the brass grade of the instrument, 0.02 for silver, 0.01 for gilded). The
#' spectral signatures (`world$spectra`) differ from world to world, and only
#' those of the canonical world are public.
#'
#' @param world A world with spectral signatures.
#' @param free Concentrations of free essence, g per 100 ml: a vector (one
#'   reading) or a matrix with one row per reading, one column per essence
#'   in wheel order.
#' @param residue Concentration of residue, g per 100 ml, one per reading.
#' @param sigma Standard deviation of the noise.
#' @param seed A seed for the noise (see [with_rng()]); needed when `sigma > 0`.
#' @returns A matrix with one row per reading and columns `ch001` to `ch200`.
#' @keywords internal
#' @export
#' @examples
#' w <- canonical_world()
#' out <- brew(w, "ember_mica:19.2|pale_alum:4.8|G3|S:water:200|H80:20")
#' ml <- sum(out$vessel$liquids) # 200 g of water, 200 ml
#' conc <- 100 * out$vessel$free / ml
#' y <- aetheroscope(w, conc, 100 * out$vessel$residue / ml,
#'   sigma = 0.04, seed = derive_seed(strrep("0", 64), "reading")
#' )
#' plot(y[1, ], type = "l", xlab = "channel", ylab = "absorbance")
aetheroscope <- function(world, free, residue = 0, sigma = 0, seed = NULL) {
  check_world(world)
  phi <- world$spectra
  if (is.null(phi)) {
    stop(sprintf("World `%s` has no spectral signatures.", world$id), call. = FALSE)
  }
  n <- length(world$essences)
  if (is.null(dim(free))) {
    free <- matrix(free, nrow = 1)
  }
  if (ncol(free) != n || any(free < 0)) {
    stop(sprintf("`free` must hold %d non-negative concentrations per reading.", n), call. = FALSE)
  }
  residue <- rep_len(residue, nrow(free))
  y <- cbind(free, residue) %*% t(phi)
  if (sigma > 0) {
    if (is.null(seed)) {
      stop("A noisy reading needs a `seed`.", call. = FALSE)
    }
    y <- y + with_rng(seed, matrix(stats::rnorm(length(y), 0, sigma), nrow(y)))
  }
  colnames(y) <- sprintf("ch%03d", seq_len(ncol(y)))
  y
}

#' Observe bodies
#'
#' An observation reads a body in a vessel with three instruments. A body
#' that holds several layers is shaken just before the reading, so that the
#' instruments read the mixture and not one layer. The readings depend on the
#' concentrations of the mixture: grams per 100 ml of all its liquids
#' together, or per 100 g of a body without liquid. Less than 10 ml of
#' liquids count as 10 ml, as in the laws.
#'
#' - **Aetheroscope** (`ch001` to `ch200`, for a world with spectral
#'   signatures): see [aetheroscope()].
#' - **Appearance**: the colour (`colour_r`, `colour_g`, `colour_b`, from 0 to
#'   1), by the state of the body. A liquid body, whose liquids take more
#'   volume than its solids, has the colour of the light that goes through it.
#'   By the law of Beer and Lambert, it is `exp(-sum_j c_j A_j - c_r A_r)` for
#'   the concentrations c of free essence and residue, where the absorbance A
#'   of each pigment is such that a solution of 5 g per 100 ml has the colour
#'   of the pigment. A solid body has the colour of the light that it sends
#'   back: by the Kubelka-Munk law of diffuse reflectance, the remission R of
#'   each channel solves `(1 - R)^2 / (2 R) = sum_j a_j f_j + a_r f_r` for the
#'   contents a of essence and residue, in grams per gram of the body, where
#'   `f = (1 - p)^2 / (2 p)` for the channel p of each pigment. A powder of
#'   pure essence then shows its pigment's colour, and filler alone is white.
#'   The `viscosity`, in mPa s, is that of the liquids, the geometric mean of
#'   theirs weighted by volume, times `exp(k_visc * C)` for C grams of solids
#'   and essence per 100 ml: what the liquids carry thickens them. It is `NA`
#'   without liquid. For a world with a trait model, the smells of its panel
#'   (`smell_<descriptor>`, 0 to 4) follow the same law as in [assay()], but
#'   for the free essence only: the essence bound in the solids has no smell.
#'   With several panelists, they are the means of their ratings.
#' - **Trial**: the fifteen effects on test subjects (`effect_01` to
#'   `effect_15`), which have numbers and no names.
#'
#' Every reading is noisy, with a noise drawn from its own stream of the
#' seed. The world's `noise_*` constants are its standard deviations at the
#' brass grade, halved at silver and halved again at gilded. No reading names
#' a potion: a potion and a sludge that hold the same things give the same
#' readings, up to the noise.
#'
#' @inheritParams assay
#' @param bodies What to observe: outcomes of [brew()], bodies (see
#'   [as_body()]) or ingredient ids, or a list of them, named or not.
#' @returns A data frame: `id`, then the readings.
#' @keywords internal
#' @export
#' @examples
#' w <- canonical_world()
#' brews <- lapply(w$potions$reference[1:3], brew, world = w)
#' names(brews) <- w$potions$id[1:3]
#' obs <- examine(w, brews, derive_seed(strrep("0", 64), "observation"))
#' obs[, 1:14]
examine <- function(world, bodies, seed, grade = c("brass", "silver", "gilded"), panelists = 1) {
  check_world(world)
  grade <- match.arg(grade)
  panelists <- check_panelists(panelists)
  g <- grade_factor(grade)
  bodies <- as_bodies(world, bodies)
  gl <- world$globals
  n <- length(world$essences)
  m <- length(bodies)
  parts <- body_parts(bodies, n)
  conc <- body_concentrations(parts)
  out <- data.frame(id = names(bodies))

  colour <- colour_of(parts, world)
  colour <- colour + with_rng(derive_seed(seed, "colour"), matrix(stats::rnorm(3 * m, 0, gl$noise_colour * g), m))
  colour <- pmin(pmax(colour, 0), 1)
  out$colour_r <- colour[, 1]
  out$colour_g <- colour[, 2]
  out$colour_b <- colour[, 3]

  visc <- viscosity_of(parts, conc, world)
  out$viscosity <- visc * exp(with_rng(derive_seed(seed, "viscosity"), stats::rnorm(m, 0, gl$noise_viscosity * g)))

  model <- world$traits
  if (!is.null(model)) {
    rows <- which(startsWith(model$rows$trait, "smell_"))
    a <- conc$free / 100
    colnames(a) <- world$essences
    z0 <- trait_latent(model, rows, a, conc$residue / 100, numeric(m))
    noise <- with_rng(derive_seed(seed, "smell"), matrix(stats::rnorm(length(z0)), m))
    smells <- panel_means(
      z0, model$rows$sd[rows] * gl$noise_trait * g, noise, derive_seed(seed, "smell:panelists"), panelists
    )
    for (k in seq_along(rows)) {
      out[[model$rows$trait[rows[k]]]] <- smells[, k]
    }
  }

  effects <- effects_of(conc$free, conc$residue, world)
  effects <- effects + with_rng(derive_seed(seed, "trial"), matrix(stats::rnorm(length(effects), 0, gl$noise_effect * g), m))
  out <- cbind(out, as.data.frame(effects))

  if (!is.null(world$spectra)) {
    y <- aetheroscope(world, conc$free, conc$residue,
      sigma = gl$noise_spectrum * g, seed = derive_seed(seed, "aetheroscope")
    )
    out <- cbind(out, as.data.frame(y))
  }
  out
}

#' Concentrations of bodies
#'
#' Grams per 100 ml of the liquids, all layers together, at least 10 ml; or
#' per 100 g of a body without liquid.
#' @param parts The parts of bodies, as `body_parts()` gives them.
#' @returns A list: `free` (a matrix, one row per body), `residue` and
#'   `solids` (everything but the liquids), and `volume`, the volume of the
#'   liquids in ml.
#' @noRd
body_concentrations <- function(parts) {
  liq <- liquid_constants()
  volume <- drop(parts$liquids %*% (1 / liq$density))
  content <- rowSums(parts$free) + rowSums(parts$bound) + parts$residue + parts$filler
  per <- ifelse(volume > 0, pmax(volume, 10), content)
  per <- ifelse(per > 0, per, 1)
  list(
    free = 100 * parts$free / per, residue = 100 * parts$residue / per,
    solids = 100 * content / per, volume = volume
  )
}

#' The volumes of bodies and their state
#'
#' A body is liquid when its liquids take more volume than its solids:
#' its essence, residue and filler, each at its density.
#' @param parts The parts of bodies, as `body_parts()` gives them.
#' @param world A world.
#' @returns A list: `liquids`, the volume of each liquid (a matrix, one row
#'   per body), `solids`, the volume of the solids, and `liquid`, whether
#'   each body is liquid.
#' @noRd
body_volumes <- function(parts, world) {
  gl <- world$globals
  liq <- liquid_constants()
  liquids <- parts$liquids / rep(liq$density, each = nrow(parts$liquids))
  solids <- drop((parts$free + parts$bound) %*% (1 / world$constants$density)) +
    parts$residue / gl$density_residue + parts$filler / gl$density_filler
  list(liquids = liquids, solids = solids, liquid = rowSums(liquids) > solids)
}

#' Colour of bodies, without noise
#'
#' It depends on the state of each body (`body_volumes()`). A liquid body has
#' the colour of the light that goes through it (`transmitted_colour()`, from
#' its concentrations), a solid one that of the light it sends back
#' (`reflected_colour()`, from its contents per gram of the body).
#' @param parts The parts of bodies, as `body_parts()` gives them.
#' @param world A world.
#' @returns A matrix of red, green and blue, from 0 to 1, one row per body.
#' @noRd
colour_of <- function(parts, world) {
  liquid <- body_volumes(parts, world)$liquid
  conc <- body_concentrations(parts)
  mass <- rowSums(parts$free) + rowSums(parts$bound) + parts$residue + parts$filler + rowSums(parts$liquids)
  per <- ifelse(mass > 0, mass, 1)
  out <- reflected_colour((parts$free + parts$bound) / per, parts$residue / per, world)
  through <- transmitted_colour(conc$free, conc$residue, world)
  out[liquid, ] <- through[liquid, ]
  out
}

#' The light a liquid lets through
#'
#' Beer-Lambert's law in the visible: exp(-sum_j c_j A_j - c_r A_r), with
#' the absorbances of the pigments of the essences and of the residue
#' (`absorbance()`).
#' @param free Concentrations of free essence, in g per 100 ml, one row per
#'   body.
#' @param residue Concentrations of residue.
#' @param world A world.
#' @returns A matrix of red, green and blue, from 0 to 1, one row per body.
#' @noRd
transmitted_colour <- function(free, residue, world) {
  absorb <- t(vapply(c(world$constants$pigment, world$globals$residue_pigment), absorbance, numeric(3)))
  exp(-cbind(free, residue) %*% absorb)
}

#' The light a powder sends back
#'
#' The Kubelka-Munk law of diffuse reflectance for a thick layer: on each
#' channel, the remission R solves (1 - R)^2 / (2 R) = x, with
#' x = sum_j a_j f_j + a_r f_r the ratio of absorption to scattering
#' (`remission_absorption()`), so R = 1 / (1 + x + sqrt(x^2 + 2 x)).
#' @param content Essence contents, in g per g, one row per body.
#' @param residue Residue contents, in g per g.
#' @param world A world.
#' @returns A matrix of red, green and blue, from 0 to 1, one row per body.
#' @noRd
reflected_colour <- function(content, residue, world) {
  f <- t(vapply(c(world$constants$pigment, world$globals$residue_pigment), remission_absorption, numeric(3)))
  x <- cbind(content, residue) %*% f
  1 / (1 + x + sqrt(x^2 + 2 * x))
}

#' Effects of bodies, without noise
#' @inheritParams colour_of
#' @returns A matrix of the fifteen effects, one row per body.
#' @noRd
effects_of <- function(free, residue, world) {
  e <- world$effects
  out <- e$emax * tanh(free %*% t(e$map) + outer(residue, e$residue))
  colnames(out) <- sprintf("effect_%02d", seq_len(ncol(out)))
  out
}

#' Viscosity of bodies, without noise
#'
#' The viscosity of the liquids is the geometric mean of theirs, weighted by
#' volume. What they carry multiplies it by exp(k_visc C), for C grams of
#' solids and essence per 100 ml. `NA` for a body without liquid.
#' @param parts The parts of bodies.
#' @param conc Their concentrations, as `body_concentrations()` gives them.
#' @param world A world.
#' @returns Viscosities in mPa s, one per body.
#' @noRd
viscosity_of <- function(parts, conc, world) {
  liq <- liquid_constants()
  volumes <- parts$liquids / rep(liq$density, each = nrow(parts$liquids))
  total <- rowSums(volumes)
  log_eta <- drop((volumes / ifelse(total > 0, total, 1)) %*% log(liq$viscosity))
  ifelse(total > 0, exp(log_eta + world$globals$k_visc * conc$solids), NA_real_)
}
