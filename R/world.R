#' Worlds
#'
#' A world is a list. It holds n essences of the pool (at least five) in the
#' order of its wheel, their constants, its ingredients, its potions and the
#' map of its effects. A complete world also holds its trait model, which
#' sets how the traits of an [assay()] depend on the essences, and the
#' spectral signatures of its essences (see [aetheroscope()]).
#'
#' `canonical_world()` returns the canonical world, all of whose constants are
#' public. It has one ingredient of each type, and the id of the ingredient is
#' the name of its type. `make_world()` builds a world from its parts, by
#' default with the constants of the pool and the kinetics of the canonical
#' world. `write_world()` writes a world to a JSON file, and `read_world()`
#' reads it.
#'
#' @param essences Pool ids of the world's essences, in wheel order.
#' @param ingredients A data frame with columns `id`, `beta` (share of
#'   essence bound in the ingredient) and one column per essence of the world
#'   (grams of essence per gram of ingredient; the rest is inert filler), and
#'   optionally `kind`, the kind of the ingredient (see [ingredient_kinds()]),
#'   `catalyst`, and `water`, `oil`, `mercury` (grams of liquid per gram of
#'   a wet or liquid ingredient, 0 by default). An ingredient that is a
#'   catalyst opens the gate from one essence to the next: `catalyst` is the
#'   pool id of the first of the two (`NA` for most ingredients).
#' @param potions A data frame with columns `id`, `keys` (a list of pool ids,
#'   the key essences of each potion, beginning with the one that must weigh
#'   most), and optionally `target` (a list of the weights of the keys,
#'   decreasing by default), `hidden` (whether the Codex does not know the
#'   potion), `reference` (the signature of a reference recipe) and `class`
#'   (`"common"`, `"crafted"` or `"compound"`, the simplest sort of recipe
#'   that brews it; `NA` when it is not known).
#' @param constants Optional data frame of per-essence constants, one row per
#'   essence in wheel order, as returned in `world$constants`.
#' @param globals Optional named list overriding world-level constants.
#' @param effects Optional list that sets the fifteen effects of the trial:
#'   `map` (a 15 x n matrix, one row per effect and one column per essence),
#'   `residue` (one value per effect, for the residue) and `emax` (the size
#'   that no effect exceeds, without noise).
#' @param traits Optional trait model, which sets how the traits of an
#'   [assay()] depend on the essences: a list with the same elements as
#'   `canonical_world()$traits`. A world without one has no assay.
#' @param spectra Optional matrix of spectral signatures: 200 rows (the
#'   channels) and one column per essence, then `residue`.
#' @param panels Optional smell and taste panels of the world's assay
#'   office: a vector `c(smell = , taste = )` of `"A"`, `"B"` or `"C"` (see
#'   [sense_panels()]); panels A by default.
#' @param id An identifier for the world.
#' @param world A world.
#' @param path Path of a JSON file.
#'
#' @returns A world (class `aw_world`); `write_world()` returns `path`
#'   invisibly.
#' @keywords internal
#' @export
#' @examples
#' w <- canonical_world()
#' w
#'
#' # a small world of five essences
#' ess <- c("gelum", "umbra", "sal", "fulgur", "ferrum")
#' ingredients <- data.frame(id = paste0("pure_", ess), beta = 0.3)
#' for (e in ess) ingredients[[e]] <- ifelse(ingredients$id == paste0("pure_", e), 0.8, 0.02)
#' potions <- data.frame(id = "frost_salt")
#' potions$keys <- list(c("gelum", "sal"))
#' make_world(ess, ingredients, potions, id = "small")
canonical_world <- function() {
  read_world(system.file("extdata", "canonical.json", package = "aetherworks", mustWork = TRUE))
}

#' @rdname canonical_world
#' @export
make_world <- function(essences, ingredients, potions, constants = NULL,
                          globals = NULL, effects = NULL, traits = NULL,
                          spectra = NULL, panels = NULL,
                          id = "custom") {
  pool <- essence_pool()
  if (!is.character(essences) || anyDuplicated(essences) ||
    !all(essences %in% pool$essence)) {
    stop("`essences` must be distinct pool ids (see essence_pool()).", call. = FALSE)
  }
  n <- length(essences)
  if (n < 5) {
    stop("A world holds at least five essences: with three or four, the ",
      "neighbours and the consuming pairs of the wheel would overlap.",
      call. = FALSE
    )
  }
  if (is.null(constants)) {
    constants <- default_constants(essences)
  }
  for (col in setdiff(names(pool), names(constants))) {
    constants[[col]] <- pool[[col]][match(constants$essence, pool$essence)]
  }
  world_globals <- default_globals()
  world_globals[names(globals)] <- globals
  if (is.null(effects)) {
    effects <- default_effects(n)
  }
  colnames(effects$map) <- essences
  if (is.null(panels)) {
    panels <- c(smell = "A", taste = "A")
  }
  if (!is.null(traits) && is.null(traits$residue)) {
    traits$residue <- numeric(nrow(traits$rows))
  }
  world <- structure(list(
    id = id,
    essences = essences,
    constants = constants,
    globals = world_globals,
    ingredients = complete_ingredients(ingredients),
    potions = complete_potions(potions),
    effects = effects,
    traits = traits,
    spectra = spectra,
    panels = panels
  ), class = "aw_world")
  validate_world(world)
}

#' @rdname canonical_world
#' @export
write_world <- function(world, path) {
  check_world(world)
  constants <- world$constants
  constants$boils[is.infinite(constants$boils)] <- NA
  constants$decomposes[is.infinite(constants$decomposes)] <- NA
  globals <- world$globals
  globals$grades <- as.list(globals$grades)
  potions <- world$potions
  out <- list(
    id = world$id,
    essences = world$essences,
    constants = constants,
    globals = globals,
    ingredients = world$ingredients,
    potions = lapply(seq_len(nrow(potions)), function(i) {
      list(
        id = potions$id[i], keys = potions$keys[[i]],
        target = potions$target[[i]], hidden = potions$hidden[i],
        reference = potions$reference[i], class = potions$class[i]
      )
    }),
    effects = list(
      map = unname(world$effects$map), residue = world$effects$residue,
      emax = world$effects$emax
    ),
    traits = if (!is.null(world$traits)) {
      c(
        list(
          rows = world$traits$rows, loadings = unname(world$traits$loadings),
          residue = world$traits$residue, interactions = world$traits$interactions
        ),
        if (!is.null(world$traits$a_ref)) {
          list(a_ref = unname(world$traits$a_ref[world$essences]), a0 = world$traits$a0)
        }
      )
    },
    spectra = unname(world$spectra),
    panels = as.list(world$panels)
  )
  json <- jsonlite::toJSON(out,
    auto_unbox = TRUE, digits = NA, pretty = TRUE,
    na = "null", dataframe = "rows", matrix = "rowmajor"
  )
  writeLines(json, path, useBytes = TRUE)
  invisible(path)
}

#' @rdname canonical_world
#' @export
read_world <- function(path) {
  x <- jsonlite::fromJSON(path, simplifyVector = TRUE, simplifyDataFrame = TRUE)
  constants <- x$constants
  constants$boils[is.na(constants$boils)] <- Inf
  constants$decomposes[is.na(constants$decomposes)] <- Inf
  for (col in intersect(c("acid", "pka", "alkali"), names(constants))) {
    constants[[col]] <- as.numeric(constants[[col]])
  }
  potions <- data.frame(id = x$potions$id)
  potions$keys <- lapply(x$potions$keys, as.character)
  potions$target <- lapply(x$potions$target, as.numeric)
  potions$hidden <- as.logical(x$potions$hidden)
  potions$reference <- as.character(x$potions$reference)
  potions$class <- as.character(if (is.null(x$potions$class)) rep(NA, nrow(potions)) else x$potions$class)
  globals <- x$globals
  globals$grades <- unlist(globals$grades)
  map <- matrix(as.numeric(x$effects$map), nrow = nrow(x$effects$map))
  empty <- function(v) if (length(v) == 0) NULL else v
  traits <- empty(x$traits)
  if (!is.null(traits)) {
    traits$loadings <- matrix(as.numeric(traits$loadings), nrow = nrow(traits$loadings))
    colnames(traits$loadings) <- x$essences
    if (!is.null(traits$residue)) {
      traits$residue <- as.numeric(traits$residue)
    }
    if (length(traits$interactions) == 0) {
      traits$interactions <- data.frame(row = integer(), first = character(), second = character(), coef = numeric())
    }
    if (!is.null(traits$a_ref)) {
      traits$a_ref <- stats::setNames(as.numeric(traits$a_ref), x$essences)
    }
  }
  spectra <- empty(x$spectra)
  if (!is.null(spectra)) {
    spectra <- matrix(as.numeric(spectra), nrow = nrow(spectra))
    colnames(spectra) <- c(x$essences, "residue")
  }
  make_world(
    essences = x$essences, ingredients = x$ingredients, potions = potions,
    constants = constants, globals = globals,
    effects = list(map = map, residue = as.numeric(x$effects$residue), emax = x$effects$emax),
    traits = traits, spectra = spectra,
    panels = if (is.null(x$panels)) NULL else unlist(x$panels),
    id = x$id
  )
}

#' @export
print.aw_world <- function(x, ...) {
  cat(sprintf(
    "<canonical_world> %s: %d essences, %d ingredients, %d potions\n",
    x$id, length(x$essences), nrow(x$ingredients), nrow(x$potions)
  ))
  cat("  wheel:", paste(x$essences, collapse = " -> "), "->", x$essences[1], "\n")
  invisible(x)
}

#' Default per-essence constants: the pool's, with the canonical kinetics
#' @param essences Pool ids in wheel order.
#' @returns A data frame, one row per essence.
#' @noRd
default_constants <- function(essences) {
  pool <- essence_pool()
  pool <- pool[match(essences, pool$essence), ]
  rownames(pool) <- NULL
  data.frame(
    essence = essences,
    g0 = 350, e_gen = 4000, h0 = 3600, e_cons = 2000, gate = 1,
    pool[c(
      "boils", "decomposes", "heat", "density", "aff_water", "aff_oil", "aff_mercury", "flammable", "pigment",
      "acid", "pka", "alkali"
    )]
  )
}

#' Default world-level constants (starting values)
#'
#' The kinetics:
#'
#' - `alpha`: the exponent of the pressure (in atmospheres) in the rate of
#'   generation;
#' - `gamma`: the rate of the galvanic current, per volt;
#' - `kb0` and `e_bind`: the rate and the activation energy (in kelvin) of the
#'   release of bound essence;
#' - `k_evap` (per minute) and `evap_width` (degrees Celsius): the
#'   evaporation of essences and liquids near their boiling points, on a
#'   logistic curve; `k_still` replaces `k_evap` in a still;
#' - `k_dec` (per minute) and `dec_width` (degrees Celsius): the decomposition
#'   of essences above their decomposition points, on the same kind of curve;
#' - `k_bath` (per minute): how fast the bath brings a brew back to its set
#'   temperature when conjunction warms or cools it;
#' - `k_cat` (grams per 100 ml): the concentration of a catalyst that half
#'   opens its gate;
#' - `rating` (atmospheres): the pressure above which a sealed vessel bursts;
#' - `rho`: the share of the mass lost by two uniting essences that becomes
#'   residue;
#' - `quench_slow`: what multiplies the rate of conjunction in a quenched
#'   brew, until a later heat;
#' - `dry_slow`: what multiplies the rates of generation, decomposition and
#'   conjunction in a vessel without liquid, where the essences hardly meet.
#'
#' The outcome of a brew:
#'
#' - `k_r` and `k_t`: the weights of the residue and of the unquenched
#'   consuming pairs in the toxicity;
#' - `w` and `grades`: the matching of potions (see `match_potions()` and
#'   `grade_of()`);
#' - `coction_minutes` and `coction_temp`: a brew is a potion only after this
#'   many minutes of heat, at this temperature or more, since its last
#'   addition;
#' - `min_yield`: and only if it holds this dose, in grams;
#' - `keep_days` and `keep_celsius`: a potion keeps, and is bottled, when its
#'   reference brew still yields it, at any grade, after this many days of rest
#'   at this temperature, that of the manufactories' cold store.
#'
#' The instruments:
#'
#' - `density_filler` and `density_residue` (g/ml): the densities that, with
#'   those of the essences, give the volume of the solids;
#' - `k_visc` (per g per 100 ml): how much the solids and the essence that a
#'   liquid carries thicken it;
#' - `residue_pigment`: the colour of the pigment of the residue;
#' - `noise_*`: the noise of each instrument at the brass grade, halved at
#'   silver and halved again at gilded. `noise_trait` multiplies the noise of
#'   the trait model. The others are standard deviations: `noise_density` and
#'   `noise_viscosity` on the log scale, `noise_liquid_share` on the logit
#'   scale of the share (the liquid and the dry matter are both weighed with a
#'   relative error), `noise_spectrum` in absorbance, `noise_colour` on the 0
#'   to 1 scale of each channel, `noise_effect` on the scale of the effects,
#'   `noise_ph` in pH units and `noise_loss` on the share of the mass lost on
#'   heating.
#' @returns A named list.
#' @noRd
default_globals <- function() {
  list(
    alpha = 0.7, gamma = 0.02, kb0 = 75, e_bind = 3000,
    k_evap = 0.05, k_still = 0.15, evap_width = 8, k_dec = 0.1, dec_width = 6, k_bath = 0.2,
    k_cat = 1,
    rating = 4, rho = 0.3, quench_slow = 0.01, dry_slow = 0.01,
    k_r = 1, k_t = 0.1,
    w = 0.4, grades = c(crude = 0.6, refined = 0.75, pure = 0.9),
    coction_temp = 80, coction_minutes = 20, min_yield = 4, keep_days = 90, keep_celsius = 4,
    density_filler = 1.5, density_residue = 2,
    noise_trait = 1, noise_density = 0.03, noise_liquid_share = 0.05,
    noise_spectrum = 0.04, noise_colour = 0.02, noise_viscosity = 0.1, noise_effect = 0.5, noise_ph = 0.2,
    noise_loss = 0.01,
    k_visc = 0.02,
    residue_pigment = "#6E5A46"
  )
}

#' Default effect map: effect k raised by essence k modulo n
#' @param n Number of essences.
#' @returns A list with `map`, `residue` and `emax`.
#' @noRd
default_effects <- function(n) {
  map <- matrix(0, nrow = 15, ncol = n)
  map[cbind(1:15, wheel_index(1:15, n))] <- 0.3
  residue <- c(rep(0, 12), 0.3, 0, 0.2)
  list(map = map, residue = residue, emax = 10)
}

#' Fill the optional columns of an ingredient table
#' @param ingredients A data frame of ingredients.
#' @returns The data frame, with character columns `kind` and `catalyst`
#'   (`NA` when absent) and numeric columns `water`, `oil` and `mercury` (0
#'   when absent).
#' @noRd
complete_ingredients <- function(ingredients) {
  for (col in c("kind", "catalyst")) {
    if (is.null(ingredients[[col]])) {
      ingredients[[col]] <- NA_character_
    }
    ingredients[[col]] <- as.character(ingredients[[col]])
  }
  for (col in c("water", "oil", "mercury")) {
    if (is.null(ingredients[[col]])) {
      ingredients[[col]] <- 0
    }
    ingredients[[col]] <- as.numeric(ingredients[[col]])
  }
  ingredients
}

#' Fill the optional columns of a potion table
#' @param potions A data frame with `id` and `keys`.
#' @returns The completed data frame.
#' @noRd
complete_potions <- function(potions) {
  if (is.null(potions$target)) {
    potions$target <- lapply(potions$keys, default_target)
  }
  potions$target <- lapply(potions$target, function(t) t / sum(t))
  if (is.null(potions$hidden)) {
    potions$hidden <- rep(FALSE, nrow(potions))
  }
  if (is.null(potions$reference)) {
    potions$reference <- rep(NA_character_, nrow(potions))
  }
  if (is.null(potions$class)) {
    potions$class <- rep(NA_character_, nrow(potions))
  }
  potions
}

#' Default weights of a key set of two to four essences
#' @param keys Pool ids.
#' @returns A composition of the key essences.
#' @noRd
default_target <- function(keys) {
  t <- switch(as.character(length(keys)),
    "2" = c(0.45, 0.35),
    "3" = c(0.40, 0.35, 0.25),
    "4" = c(0.325, 0.275, 0.225, 0.175),
    stop("A potion has two to four key essences.", call. = FALSE)
  )
  t / sum(t)
}

#' Check that an object is a world
#' @param world The object to check.
#' @returns `world`, invisibly; an error otherwise.
#' @noRd
check_world <- function(world) {
  if (!inherits(world, "aw_world")) {
    stop("`world` must be a world (see canonical_world()).", call. = FALSE)
  }
  invisible(world)
}

#' Check the consistency of a world's parts
#' @param world A world.
#' @returns `world`; an error when a part is inconsistent.
#' @noRd
validate_world <- function(world) {
  ess <- world$essences
  n <- length(ess)
  if (!identical(world$constants$essence, ess)) {
    stop("The constants must have one row per essence, in wheel order.", call. = FALSE)
  }
  ing <- world$ingredients
  if (!all(c("id", "beta", ess) %in% names(ing))) {
    stop("Ingredients need columns `id`, `beta` and one per essence.", call. = FALSE)
  }
  if (anyDuplicated(ing$id) || !all(grepl("^[a-z][a-z0-9_]*$", ing$id))) {
    stop("Ingredient ids must be distinct and made of a-z, 0-9 and _.", call. = FALSE)
  }
  if (!all(is.na(ing$catalyst) | ing$catalyst %in% ess)) {
    stop("An ingredient's `catalyst` must be an essence of the world, or NA.", call. = FALSE)
  }
  if (any(world$constants$gate <= 0 | world$constants$gate > 1)) {
    stop("Gates must be in (0, 1].", call. = FALSE)
  }
  content <- as.matrix(ing[c(ess, "water", "oil", "mercury")])
  if (any(content < 0) || any(rowSums(content) > 1 + 1e-12) ||
    any(ing$beta < 0 | ing$beta > 1)) {
    stop("Essence and liquid contents must be non-negative with a sum of at most 1, ",
      "and `beta` in [0, 1].",
      call. = FALSE
    )
  }
  aff <- affinity_matrix(world)
  if (any(!is.finite(aff)) || any(aff <= 0 | aff > 1)) {
    stop("Affinities must be in (0, 1].", call. = FALSE)
  }
  k <- world$constants
  if (any(!is.finite(k$acid) | k$acid < 0) || any(!is.finite(k$alkali) | k$alkali < 0) ||
    any(k$acid > 0 & !is.finite(k$pka))) {
    stop("Acid and alkali amounts must be non-negative, with a finite `pka` for every acid.", call. = FALSE)
  }
  pot <- world$potions
  if (anyDuplicated(pot$id)) {
    stop("Potion ids must be distinct.", call. = FALSE)
  }
  for (i in seq_len(nrow(pot))) {
    keys <- pot$keys[[i]]
    if (!length(keys) %in% 2:4 || !all(keys %in% ess) || anyDuplicated(keys)) {
      stop(sprintf("Potion `%s` needs two to four distinct essences of the world.", pot$id[i]),
        call. = FALSE
      )
    }
    if (length(pot$target[[i]]) != length(keys) || any(pot$target[[i]] <= 0)) {
      stop(sprintf("Potion `%s` needs a positive target per key essence.", pot$id[i]),
        call. = FALSE
      )
    }
  }
  if (any(grepl("@", pot$reference, fixed = TRUE))) {
    stop("Reference recipes are made of ingredients, not of bottled potions.", call. = FALSE)
  }
  key_sets <- vapply(pot$keys, function(k) paste(sort(k), collapse = "+"), character(1))
  if (anyDuplicated(key_sets)) {
    stop("A key set has at most one potion.", call. = FALSE)
  }
  if (!all(dim(world$effects$map) == c(15, n)) || length(world$effects$residue) != 15) {
    stop("The effect map must be 15 x n, with 15 residue effects.", call. = FALSE)
  }
  validate_traits(world)
  if (!is.null(world$spectra) && !identical(dim(world$spectra), c(200L, n + 1L))) {
    stop("Spectral signatures must be a 200 x (n + 1) matrix.", call. = FALSE)
  }
  world
}

#' Check a world's trait model
#'
#' The model is a list: `rows`, `loadings` (a matrix, one row per latent
#' value, one column per essence), `residue` (the weight of the residue, one
#' per latent value; 0 by default) and `interactions` (a data frame: `row`,
#' `first`, `second`, `coef`). `rows` is a data frame with one row per latent
#' value, one per trait of kind `"map"` of the world's [assay_traits()] and
#' five for the texture of a solid: `trait`, `level` (the texture level, `NA`
#' otherwise), `mu`, `beta` (weight of the bound share) and `sd` (noise). A
#' model centred on a typical body also has `a_ref` (the typical content of
#' each essence, in grams per gram of dry matter, named by essence) and `a0`
#' (the threshold of Fechner's law, a content in the same unit), and `rows`
#' then has a logical column `fechner`, `TRUE` for the rows that follow
#' Fechner's law (see `trait_latent()`).
#' @param world A world.
#' @returns `world`; an error when the model does not fit the trait list.
#' @noRd
validate_traits <- function(world) {
  p <- world$panels
  if (!is.character(p) || !setequal(names(p), c("smell", "taste")) || length(p) != 2 ||
    !all(p %in% c("A", "B", "C"))) {
    stop("`panels` must be `c(smell = , taste = )`, each \"A\", \"B\" or \"C\".", call. = FALSE)
  }
  model <- world$traits
  if (is.null(model)) {
    return(world)
  }
  rows <- model$rows
  expected <- trait_model_rows(world_traits(world))
  key <- function(d) paste(d$trait, d$level)
  ok <- is.data.frame(rows) && all(c("trait", "level", "mu", "beta", "sd") %in% names(rows)) &&
    setequal(key(rows), key(expected)) && nrow(rows) == nrow(expected) &&
    identical(dim(model$loadings), c(nrow(rows), length(world$essences))) &&
    length(model$residue) == nrow(rows) &&
    all(model$interactions$row %in% seq_len(nrow(rows))) &&
    all(c(model$interactions$first, model$interactions$second) %in% world$essences)
  if (ok && !is.null(model$a_ref)) {
    ok <- is.numeric(model$a_ref) && setequal(names(model$a_ref), world$essences) &&
      length(model$a_ref) == length(world$essences) && all(is.finite(model$a_ref) & model$a_ref > 0) &&
      is.numeric(model$a0) && length(model$a0) == 1 && is.finite(model$a0) && model$a0 > 0 &&
      is.logical(rows$fechner) && !anyNA(rows$fechner)
  }
  if (!ok) {
    stop("The trait model needs one latent row per trait of the trait map of the world's panels ",
      "(one per solid level of the texture), loadings per essence and for the residue, ",
      "and interactions between essences of the world; a model with `a_ref` needs a positive ",
      "typical content per essence, a positive `a0` and a logical `fechner` column in its rows.",
      call. = FALSE
    )
  }
  world
}
