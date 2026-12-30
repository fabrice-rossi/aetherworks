seed <- function(x) derive_seed(strrep("0", 64), x)

test_that("the tables of kinds, districts and traits are complete", {
  o <- ingredient_kinds()
  expect_identical(nrow(o), 8L)
  expect_named(o, c("kind", "liquids"))
  expect_true(all(unlist(o$liquids) %in% liquids()$liquid))
  expect_identical(lengths(o$liquids), c(2L, 2L, 2L, 1L, 1L, 2L, 1L, 0L))
  d <- districts()
  expect_identical(nrow(d), 8L)
  expect_identical(anyDuplicated(d$district), 0L)
  expect_identical(length(unlist(d$cities)), 8L)
  expect_identical(anyDuplicated(unlist(d$cities)), 0L)
  expect_identical(lengths(d$cities)[d$district %in% c("salt_coast", "fens")], c(2L, 0L))
  tr <- assay_traits()
  expect_identical(nrow(tr), 43L)
  expect_identical(anyDuplicated(tr$trait), 0L)
  expect_identical(as.vector(table(tr$type)[c("binary", "categorical", "continuous", "ordinal")]), c(9L, 2L, 20L, 12L))
  expect_identical(as.vector(table(tr$kind)[c("law", "map", "state")]), c(4L, 36L, 3L))
  follows <- stats::setNames(tr$follows, tr$trait)
  expect_identical(unname(follows[c("colour_r", "density", "sol_oil", "flammability", "aroma_persistence")]),
    c("pigment", "density", "affinity", "flammable", "boils"))
  expect_identical(sum(!is.na(tr$follows)), 9L)
  expect_false(any(c("raised_by", "lowered_by") %in% names(tr)))
  cont <- tr$type == "continuous"
  expect_true(all(tr$lo[cont] < tr$hi[cont]))
  p <- sense_panels()
  expect_identical(as.vector(table(p$panel, p$sense)), rep(c(8L, 4L), each = 3))
  expect_identical(names(p), c("panel", "sense", "descriptor", "residue"))
  expect_identical(sum(p$residue), 3L)
  b <- assay_traits(smell = "B", taste = "C")
  expect_identical(nrow(b), 43L)
  expect_true(all(c("smell_musty", "taste_tingling") %in% b$trait))
  expect_false("smell_earthy" %in% b$trait)
  expect_error(assay_traits(smell = "D"), "must be a panel")
})

test_that("the canonical world is complete", {
  w <- canonical_world()
  expect_true(all(w$ingredients$kind %in% ingredient_kinds()$kind))
  expect_true(all(table(w$ingredients$kind) %in% 3:6))
  expect_true(all(grepl("^[a-z]+(_[a-z]+)+$", w$ingredients$id)))
  expect_identical(dim(w$spectra), c(200L, 7L))
  s <- assay(w, seed = seed("canonical"))
  expect_identical(s$id, w$ingredients$id)
  expect_identical(assay(w, w$ingredients$id[2], seed("canonical"))$id, w$ingredients$id[2])
})

test_that("an assay reads every trait, reproducibly", {
  w <- workshop_world()
  s <- assay(w, seed = seed("a"))
  tr <- assay_traits(w$panels[["smell"]], w$panels[["taste"]])
  expect_identical(names(s), c("id", tr$trait))
  carrier <- unname(rowSums(w$ingredients[match(s$id, w$ingredients$id), c("water", "oil", "mercury")]))
  expect_identical(s$liquid != "none", carrier > 0)
  expect_true(all(carrier[s$texture == "liquid"] > 0))
  expect_true(any(carrier > 0 & s$texture != "liquid"))
  expect_true(all(s$liquid_share[carrier == 0] == 0))
  expect_true(all(s$liquid_share[carrier > 0] > 0))
  expect_identical(nrow(s), 212L)
  expect_identical(assay(w, seed = seed("a")), s)
  expect_false(identical(assay(w, seed = seed("b"))$density, s$density))
  cont <- tr$trait[tr$type == "continuous"]
  for (t in cont) {
    expect_true(all(s[[t]] >= tr$lo[tr$trait == t] & s[[t]] <= tr$hi[tr$trait == t]))
  }
  ord <- tr$trait[tr$type == "ordinal"]
  expect_true(all(unlist(s[ord]) %in% 0:4))
  expect_true(all(vapply(s[tr$trait[tr$type == "binary"]], is.logical, TRUE)))
  expect_s3_class(s$texture, "factor")
  ferrum <- w$ingredients$ferrum
  expect_gt(stats::cor(ferrum, s$density), 0.4)
  l <- w$traits$loadings[w$traits$rows$trait == "magnetic", ]
  j <- which.max(abs(l))
  main <- w$ingredients[[names(l)[j]]]
  high <- if (l[j] > 0) s$magnetic else !s$magnetic
  expect_gt(mean(main[high]), 2 * mean(main[!high]))
  two <- assay(w, c("saltstone", "rivet_ore"), seed("a"))
  expect_identical(two$id, c("saltstone", "rivet_ore"))
  expect_error(assay(w, "unobtainium", seed("a")), "No ingredient `unobtainium`")
})

test_that("the aetheroscope adds up signatures by Beer-Lambert", {
  w <- workshop_world()
  conc <- c(1, 0, 0, 2, 0, 0.5)
  y <- aetheroscope(w, conc, residue = 0.3)
  expect_identical(dim(y), c(1L, 200L))
  expect_identical(colnames(y)[c(1, 200)], c("ch001", "ch200"))
  expect_equal(drop(y), drop(w$spectra %*% c(conc, 0.3)), ignore_attr = TRUE)
  two <- aetheroscope(w, rbind(conc, 2 * conc), residue = c(0.3, 0.6))
  expect_equal(two[2, ], 2 * two[1, ])
  noisy <- aetheroscope(w, conc, 0.3, sigma = 0.04, seed = seed("r"))
  expect_identical(noisy, aetheroscope(w, conc, 0.3, sigma = 0.04, seed = seed("r")))
  expect_equal(stats::sd(noisy - y), 0.04, tolerance = 0.25)
  expect_error(aetheroscope(w, conc, sigma = 0.04), "needs a `seed`")
  expect_error(aetheroscope(w, c(1, 2)), "must hold 6")
})

test_that("worlds without instruments say so, and bad parts are refused", {
  w <- workshop_world()
  bare <- w
  bare$traits <- NULL
  bare$spectra <- NULL
  expect_error(assay(bare, seed = seed("a")), "no trait model")
  expect_error(aetheroscope(bare, rep(1, 6)), "no spectral signatures")
  make <- function(...) {
    args <- list(
      essences = w$essences, ingredients = w$ingredients, potions = w$potions,
      constants = w$constants, effects = w$effects,
      traits = w$traits, spectra = w$spectra, panels = w$panels
    )
    args[names(list(...))] <- list(...)
    do.call(make_world, args)
  }
  expect_s3_class(make(), "aw_world")
  expect_error(make(spectra = w$spectra[1:100, ]), "200 x")
  tm <- w$traits
  tm$loadings <- tm$loadings[, 1:5]
  expect_error(make(traits = tm), "trait model")
  expect_error(make(panels = c(smell = "B", taste = "A")), "trait model")
  expect_error(make(panels = c(smell = "Z", taste = "A")), "`panels` must be")
  expect_error(make(panels = c(taste = "A")), "`panels` must be")
  path <- tempfile(fileext = ".json")
  write_world(w, path)
  expect_equal(read_world(path), w)
  fe <- w$traits
  fe$a_ref <- stats::setNames(rep(0.05, length(w$essences)), w$essences)
  fe$a0 <- 1e-4
  fe$rows$fechner <- TRUE
  wf <- make(traits = fe)
  write_world(wf, path)
  back <- read_world(path)
  expect_equal(back, wf)
  seed <- derive_seed(strrep("0", 64), "fechner")
  expect_identical(assay(back, seed = seed), assay(wf, seed = seed))
  bad <- fe
  bad$a_ref <- unname(bad$a_ref)
  expect_error(make(traits = bad), "typical content")
  bad <- fe
  bad$rows$fechner <- NULL
  expect_error(make(traits = bad), "typical content")
})

test_that("bodies are made of ingredients, bottles and brews", {
  w <- workshop_world()
  salt <- as_body(w, "saltstone", 10)
  expect_s3_class(salt, "aw_body")
  expect_equal(sum(salt$free) + sum(salt$bound) + salt$residue + salt$filler + sum(salt$liquids), 10)
  expect_output(print(salt), "<aw_body> 10 g")
  bottle <- as_body(w, "@phoenix_oil", 5)
  expect_equal(sum(unlist(bottle)), 5)
  out <- brew(w, "saltstone:10|S:water:100|H90:20")
  b <- as_body(w, out)
  expect_identical(b$free, out$vessel$free)
  expect_identical(b$liquids, out$vessel$liquids)
  expect_error(as_body(w, brew(w, "mist_dust:20|S:water:100|P3|H180:20")), "exploded")
  expect_error(as_body(w, "saltstone", -1), "positive")
  expect_error(as_body(w, 3), "must be an ingredient id")
})

test_that("the assay reads the dry matter and the state", {
  w <- workshop_world()
  salt <- as_body(w, "saltstone", 10)
  soaked <- salt
  soaked$liquids[["water"]] <- 30
  oily <- salt
  oily$liquids[["oil"]] <- 2
  dry <- assay(w, list(salt = salt), seed("s"))
  wet <- assay(w, list(salt = soaked), seed("s"))
  state <- c("id", "texture", "liquid", "liquid_share")
  expect_identical(dry[setdiff(names(dry), state)], wet[setdiff(names(wet), state)])
  expect_identical(as.character(wet$texture), "liquid")
  expect_identical(as.character(wet$liquid), "water")
  expect_equal(wet$liquid_share, 0.75, tolerance = 0.05)
  amalgam <- salt
  amalgam$liquids[["mercury"]] <- 990
  shares <- vapply(letters, function(s) assay(w, list(amalgam), seed(s))$liquid_share, 0)
  expect_true(all(shares < 1))
  expect_lt(max(abs(log((1 - shares) / 0.01))), 0.25)
  expect_identical(as.character(dry$liquid), "none")
  expect_identical(dry$liquid_share, 0)
  expect_false(as.character(dry$texture) == "liquid")
  damp <- assay(w, list(salt = oily), seed("s"))
  expect_identical(as.character(damp$liquid), "oil")
  expect_false(as.character(damp$texture) == "liquid")
  expect_identical(
    assay(w, "saltstone", seed("s"))[-1],
    assay(w, list(as_body(w, "saltstone")), seed("s"))[-1]
  )
  water <- as_body(w, brew(w, "S:water:50"))
  pure <- assay(w, list(water = water), seed("s"))
  expect_identical(as.character(pure$texture), "liquid")
  expect_true(is.na(pure$density) && is.na(pure$hardness) && is.na(pure$magnetic))
  sludge <- assay(w, list(brew(w, "saltstone:10|cinder_ore:10|G3|S:water:50|P1|H250:60")), seed("s"))
  expect_identical(names(sludge), names(dry))
})

test_that("the density of the dry matter is a law, read with noise by grade", {
  w <- workshop_world()
  ids <- w$ingredients$id
  truth <- vapply(ids, function(i) {
    b <- as_body(w, i)
    volume <- sum((b$free + b$bound) / w$constants$density) + b$filler / 1.5
    (sum(b$free + b$bound) + b$filler) / volume
  }, 0)
  spread <- function(grade) {
    stats::sd(log(assay(w, ids, seed("d"), grade = grade)$density / truth))
  }
  expect_equal(spread("brass"), 0.03, tolerance = 0.2)
  expect_equal(spread("silver"), 0.015, tolerance = 0.2)
  expect_equal(spread("gilded"), 0.0075, tolerance = 0.2)
  expect_error(assay(w, ids, seed("d"), grade = "golden"))
})

test_that("colour follows the state: let through by a liquid, sent back by a solid", {
  w <- workshop_world()
  quiet <- w
  quiet$globals[grep("^noise_", names(quiet$globals))] <- 0
  n <- length(w$essences)
  pigment <- pmin(pmax(t(grDevices::col2rgb(w$constants$pigment) / 255), 0.05), 0.98)
  dimnames(pigment) <- NULL
  one <- function(j, grams) replace(numeric(n), j, grams)
  no_liquid <- c(water = 0, oil = 0, mercury = 0)
  rgb <- function(d) unname(as.matrix(d[c("colour_r", "colour_g", "colour_b")]))
  powders <- lapply(seq_len(n), function(j) new_body(one(j, 1), numeric(n), 0, 0, no_liquid))
  powders <- c(powders, list(new_body(numeric(n), numeric(n), 0, 1, no_liquid)))
  seen <- rgb(examine(quiet, powders, seed("colour")))
  expect_equal(seen[seq_len(n), ], pigment, tolerance = 1e-12)
  expect_equal(seen[n + 1, ], c(1, 1, 1))
  bound <- lapply(seq_len(n), function(j) new_body(numeric(n), one(j, 1), 0, 0, no_liquid))
  expect_equal(rgb(examine(quiet, bound, seed("colour"))), seen[seq_len(n), ])
  expect_equal(rgb(assay(quiet, powders, seed("colour"))), seen)
  water <- c(water = 100, oil = 0, mercury = 0)
  solutions <- lapply(seq_len(n), function(j) new_body(one(j, 5), numeric(n), 0, 0, water))
  expect_equal(rgb(examine(quiet, solutions, seed("colour"))), pigment, tolerance = 1e-12)
  ferrum <- match("ferrum", w$essences)
  grow <- c(0.05, 0.2, 0.5)
  dry <- lapply(grow, function(a) new_body(one(ferrum, a), numeric(n), 0, 1 - a, no_liquid))
  wet <- lapply(grow, function(a) new_body(one(ferrum, 10 * a), numeric(n), 0, 0, water))
  for (d in list(rgb(examine(quiet, dry, seed("colour"))), rgb(examine(quiet, wet, seed("colour"))))) {
    expect_true(all(diff(d) < 0))
  }
  soaked <- new_body(one(ferrum, 0.5), numeric(n), 0, 0.5, water)
  expect_equal(
    rgb(examine(quiet, soaked, seed("colour"))),
    exp(-matrix(c(0.5, 0), 1) %*% t(vapply(c(w$constants$pigment[ferrum], w$globals$residue_pigment), absorbance, numeric(3)))),
    ignore_attr = TRUE
  )
  grey <- rep(list(new_body(one(ferrum, 0.2), numeric(n), 0, 0.8, no_liquid)), 400)
  truth <- rgb(assay(quiet, grey, seed("c")))
  spread <- function(grade) stats::sd(rgb(assay(w, grey, seed("c"), grade = grade)) - truth)
  expect_equal(spread("brass"), w$globals$noise_colour, tolerance = 0.1)
  expect_equal(spread("silver"), w$globals$noise_colour / 2, tolerance = 0.1)
})

test_that("an observation reads the spectrum, the appearance and the trial", {
  w <- workshop_world()
  brews <- lapply(w$potions$reference[1:4], brew, world = w)
  names(brews) <- w$potions$id[1:4]
  obs <- examine(w, brews, seed("o"))
  expect_identical(obs$id, w$potions$id[1:4])
  smells <- paste0("smell_", sense_panels()$descriptor[sense_panels()$panel == "A" & sense_panels()$sense == "smell"])
  expect_identical(
    names(obs),
    c("id", "colour_r", "colour_g", "colour_b", "viscosity", smells, sprintf("effect_%02d", 1:15), sprintf("ch%03d", 1:200))
  )
  expect_identical(examine(w, brews, seed("o")), obs)
  expect_false(identical(examine(w, brews, seed("p"))$colour_r, obs$colour_r))
  expect_true(all(unlist(obs[smells]) %in% 0:4))
  quiet <- w
  quiet$globals[grep("^noise_", names(quiet$globals))] <- 0
  calm <- examine(quiet, brews, seed("o"))
  for (i in 1:4) {
    expect_identical(grDevices::rgb(calm$colour_r[i], calm$colour_g[i], calm$colour_b[i]), brews[[i]]$colour)
    expect_equal(unlist(calm[i, sprintf("effect_%02d", 1:15)]), brews[[i]]$effects, ignore_attr = TRUE)
  }
  gilded <- examine(w, brews, seed("o"), grade = "gilded")
  expect_equal(
    stats::sd(unlist(gilded[sprintf("effect_%02d", 1:15)] - calm[sprintf("effect_%02d", 1:15)])),
    0.125,
    tolerance = 0.3
  )
})

test_that("viscosity is that of the liquids, thickened by what they carry", {
  w <- workshop_world()
  w$globals$noise_viscosity <- 0
  water <- examine(w, list(brew(w, "S:water:100")), seed("v"))$viscosity
  oil <- examine(w, list(brew(w, "S:oil:100")), seed("v"))$viscosity
  half <- examine(w, list(brew(w, "S:water:100|S:oil:100")), seed("v"))$viscosity
  expect_equal(c(water, oil, half), c(1, 80, sqrt(80)))
  thick <- examine(w, list(brew(w, "saltstone:20|S:water:100")), seed("v"))$viscosity
  expect_equal(thick, exp(0.02 * 20))
  expect_true(is.na(examine(w, list(as_body(w, "saltstone", 5)), seed("v"))$viscosity))
})

test_that("observing a world without signatures or trait model skips them", {
  n5 <- test_worlds()$n5
  obs <- examine(n5, "pure_gelum", seed("n"))
  expect_identical(names(obs), c("id", "colour_r", "colour_g", "colour_b", "viscosity", sprintf("effect_%02d", 1:15)))
  expect_true(is.na(obs$viscosity))
})

test_that("the pH solves the charge balance of the dissolved acid and alkali", {
  w <- workshop_world()
  ferrum <- match("ferrum", w$essences)
  sal <- match("sal", w$essences)
  d <- numeric(length(w$essences))
  expect_equal(ph_of(d, w), 7, tolerance = 1e-8)
  d[sal] <- 0.5
  expect_equal(ph_of(d, w), 14 + log10(0.05), tolerance = 1e-6)
  d[ferrum] <- 0.1
  expect_equal(ph_of(d, w), 4.75 + log10(0.05 / 0.08), tolerance = 1e-3)
  expect_equal(ph_of(d / 10, w), ph_of(d, w), tolerance = 1e-3)
  expect_gt(ph_of(c(0, 0, 0, 0, 0.5, 0.0385 / 1.05), w) - ph_of(c(0, 0, 0, 0, 0.5, 0.0385 * 1.05), w), 2)
  expect_true(is.na(ph_of(NULL, w)))
})

test_that("acidity reads the water extract of the dry matter, with noise by grade", {
  w <- workshop_world()
  ferrum <- match("ferrum", w$essences)
  root <- as_body(w, "grey_bloom_root", 10)
  x <- water_extract(root, w)
  dry <- sum(root$free) + sum(root$bound) + root$residue + root$filler
  freed <- root$free + (1 - exp(-2.1)) * root$bound
  expect_equal(x, freed / dry * w$constants$aff_water)
  expect_equal(x[ferrum], 0.1 * freed[ferrum] / dry)
  s <- test_seed("ph")
  wet <- root
  wet$liquids[["water"]] <- 30
  expect_identical(acidity(w, list(root), s, "gilded")$ph, acidity(w, list(wet), s, "gilded")$ph)
  expect_equal(acidity(w, list(as_body(w, "grey_bloom_root", 1)), s, "gilded")$ph, acidity(w, list(root), s, "gilded")$ph)
  ph0 <- ph_of(x, w)
  many <- rep(list(root), 400)
  brass <- acidity(w, many, s, "brass")$ph - ph0
  gilded <- acidity(w, many, s, "gilded")$ph - ph0
  expect_equal(brass / w$globals$noise_ph, gilded / (w$globals$noise_ph / 4))
  expect_equal(sd(brass), w$globals$noise_ph, tolerance = 0.1)
  pure <- new_body(numeric(6), numeric(6), 0, 0, c(water = 10, oil = 0, mercury = 0))
  expect_true(is.na(acidity(w, list(pure), s)$ph))
  expect_identical(acidity(w, seed = s)$id, w$ingredients$id)
})

test_that("acid and alkali constants are checked", {
  w <- workshop_world()
  k <- w$constants
  k$acid[1] <- -1
  expect_error(make_world(w$essences, w$ingredients, w$potions, constants = k), "Acid and alkali")
  k <- w$constants
  k$acid[1] <- 0.1
  expect_error(make_world(w$essences, w$ingredients, w$potions, constants = k), "pka")
})

test_that("the expected effects follow the pool table", {
  fx <- expected_effects()
  pool <- essence_pool()
  expect_identical(fx$essence, pool$essence)
  expect_true(all(vapply(fx[-1], function(x) max(abs(x)), numeric(1)) == 1))
  at <- function(e, col) fx[[col]][fx$essence == e]
  expect_identical(at("ferrum", "density"), max(fx$density))
  expect_false("ph" %in% names(fx))
  expect_setequal(fx$essence[fx$flammability > 0], c("phlogiston", "fulgur"))
  expect_identical(at("gelum", "loss_80"), 1)
  expect_gt(at("vapor", "loss_80"), 0.3)
  expect_lt(at("vapor", "loss_80"), 0.8)
  expect_gt(at("vapor", "loss_150"), 0.99)
  expect_gt(at("phlogiston", "loss_150"), 0.3)
  expect_identical(at("sal", "loss_150"), 0)
  expect_named(expected_effects(120), c(names(fx)[1:10], "loss_120"))
  expect_error(expected_effects(NA), "must be finite")
  raw <- expected_effects(scaled = FALSE)
  expect_equal(raw$density, 1 / 1.5 - 1 / pool$density)
  expect_equal(raw$sol_oil, pool$aff_oil - 0.5)
})

test_that("the loss on heating weighs what evaporates", {
  w <- workshop_world()
  seed <- derive_seed(strrep("0", 64), "loss")
  ids <- c("grey_bloom_root", "rivet_ore")
  cold <- loss_on_heating(w, ids, seed, 40, grade = "gilded")
  hot <- loss_on_heating(w, ids, seed, 150, grade = "gilded")
  expect_named(hot, c("id", "loss"))
  expect_gt(hot$loss[1], 0.05)
  expect_lt(abs(cold$loss[2]), 0.02)
  expect_gt(hot$loss[1], cold$loss[1])
  expect_identical(loss_on_heating(w, ids, seed, 150, grade = "gilded"), hot)
  brass <- loss_on_heating(w, ids, seed, 150)
  silver <- loss_on_heating(w, ids, seed, 150, grade = "silver")
  expect_equal(brass$loss - hot$loss, 3 * (silver$loss - hot$loss), tolerance = 1e-8)
  expect_error(loss_on_heating(w, ids, seed, NA), "single number")
})

test_that("a trait model with a reference content follows Fechner's law", {
  w <- workshop_world()
  model <- w$traits
  m <- ncol(model$loadings)
  model$a_ref <- stats::setNames(rep(0.05, m), colnames(model$loadings))
  model$a0 <- 1e-4
  model$rows$fechner <- seq_len(nrow(model$rows)) %% 2 == 1
  model$interactions <- model$interactions[0, ]
  rows <- seq_len(nrow(model$rows))
  a <- matrix(0.05, 3, m, dimnames = list(NULL, colnames(model$loadings)))
  a[2, 1] <- 0.4
  a[3, 1] <- 0.8
  z <- aetherworks:::trait_latent(model, rows, a, rep(0, 3), rep(0, 3))
  expect_equal(z[1, ], model$rows$mu, tolerance = 1e-12)
  fe <- which(model$rows$fechner & model$loadings[, 1] != 0)
  li <- which(!model$rows$fechner & model$loadings[, 1] != 0)
  expect_equal(z[3, fe] - z[2, fe], log((1 + 0.8 / 1e-4) / (1 + 0.4 / 1e-4)) * model$loadings[fe, 1] / 8,
    tolerance = 1e-10)
  expect_equal(z[3, li] - z[2, li], 0.4 * model$loadings[li, 1], tolerance = 1e-10)
})

test_that("a panel gives the mean of its panelists' ratings", {
  w <- workshop_world()
  seed <- derive_seed(strrep("0", 64), "panel")
  ids <- c("bloomroot", "saltstone", "ember_scale")
  one <- assay(w, ids, seed)
  expect_identical(assay(w, ids, seed, panelists = 1), one)
  senses <- grep("^(smell|taste)_", names(one))
  expect_true(all(vapply(one[senses], is.integer, logical(1))))
  sixteen <- assay(w, ids, seed, panelists = 16)
  expect_identical(sixteen[-senses], one[-senses])
  x <- as.matrix(sixteen[senses])
  expect_true(all(x >= 0 & x <= 4))
  expect_equal(x * 16, round(x * 16))
  spread <- function(panelists) {
    sheets <- lapply(1:30, function(i) {
      as.matrix(assay(w, "bloomroot", derive_seed(seed, paste("sheet", i)), panelists = panelists)[senses])
    })
    mean(apply(do.call(rbind, sheets), 2, stats::sd))
  }
  expect_lt(spread(16), 0.5 * spread(1))
  expect_error(assay(w, ids, seed, panelists = 0), "whole number")
  expect_error(assay(w, ids, seed, panelists = 2.5), "whole number")
  cards <- panel_ratings(w, ids, seed, panelists = 16)
  expect_identical(names(cards), c("id", "panelist", names(one)[senses]))
  expect_identical(cards$id, rep(ids, 16))
  expect_identical(cards$panelist, rep(1:16, each = 3))
  expect_true(all(vapply(cards[-(1:2)], is.integer, logical(1))))
  means <- aggregate(cards[-(1:2)], cards["id"], mean)
  expect_equal(as.matrix(means[match(ids, means$id), -1]), x, ignore_attr = TRUE, tolerance = 1e-12)
  expect_equal(as.matrix(cards[cards$panelist == 1, -(1:2)]), as.matrix(one[senses]), ignore_attr = TRUE)
  expect_error(panel_ratings(w, ids, seed, panelists = 0), "whole number")
  brews <- lapply(w$potions$reference[1:2], brew, world = w)
  obs <- examine(w, brews, seed)
  expect_identical(examine(w, brews, seed, panelists = 1), obs)
  smell <- grep("^smell_", names(obs))
  obs4 <- examine(w, brews, seed, panelists = 4)
  expect_identical(obs4[-smell], obs[-smell])
  expect_equal(as.matrix(obs4[smell]) * 4, round(as.matrix(obs4[smell]) * 4))
})
