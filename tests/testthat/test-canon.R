tonic <- "ember_mica:19.2|pale_alum:4.8|G3|S:water:200|H80:20"

test_that("the tables of the canonical world say what the world holds", {
  w <- canonical_world()
  k <- canon_essences()
  expect_identical(k$essence, w$essences)
  expect_identical(k$essence[k$elusive], canon_data("week2_publication")$elusive)
  expect_identical(!is.na(k$catalyst), k$gate < 1)
  expect_identical(k$boils, w$constants$boils)

  stuff <- canon_ingredients()
  expect_identical(stuff$id, w$ingredients$id)
  expect_equal(rowSums(stuff[c(w$essences, "filler")]), rep(1, nrow(stuff)), ignore_attr = TRUE)

  pot <- canon_potions()
  expect_setequal(pot$potion, w$potions$id)
  expect_identical(is.na(pot$name), pot$hidden)
  codex <- canon_data("week4")$codex
  known <- pot[match(codex$name, pot$name), ]
  expect_identical(as.list(known[names(codex)]), as.list(codex), ignore_attr = TRUE)
  for (i in seq_len(nrow(pot))) {
    out <- canon_brew(pot$recipe[i])
    expect_identical(out$potion, pot$potion[i])
    expect_identical(out$name, pot$name[i])
  }

  curves <- canon_signatures()
  expect_named(curves, c("nm", w$essences, "residue"))
  expect_equal(range(curves$nm), c(1000, 2500))
})

test_that("brewing in the canonical world is the engine's", {
  w <- canonical_world()
  out <- canon_brew(tonic)
  engine <- brew(w, tonic)
  expect_identical(unclass(out)[names(engine)], unclass(engine))
  expect_output(print(out), "sal_ferrum, Brass Skin Tonic (refined)", fixed = TRUE)
  expect_output(print(canon_brew("ember_mica:19.2")), "<aw_outcome> sludge")
  expect_identical(canon_shelf_life(tonic), shelf_life(w, tonic))
})

test_that("the steps of a brew add up to what was put in", {
  steps <- canon_steps("ember_mica:19.2|pale_alum:4.8|G3|S:water:200|H80:20|D:dist:120:10")
  expect_identical(steps$step, c(
    "add ember mica 19.2 g", "add pale alum 4.8 g", "grind 3", "water 200 ml",
    "heat 80 \u00b0C, 20 min", "distil 120 \u00b0C, 10 min, keep distillate"
  ))
  grams <- rowSums(steps[setdiff(names(steps), c("step", "celsius"))])
  expect_equal(grams, c(19.2, 24, 24, 224, 224, 224), tolerance = 1e-9, ignore_attr = TRUE)
  last <- canon_contents(canon_brew(tonic))
  before <- canon_steps(tonic)
  expect_equal(before[nrow(before), names(last)[-1]], last[-1], ignore_attr = TRUE)
  expect_error(canon_steps(recipe()), "no step")
})

test_that("canon_contents() gives the five parts of a body", {
  held <- canon_contents(c("ember_mica", "pale_alum"), grams = c(19.2, 4.8))
  expect_identical(held$id, c("ember_mica", "pale_alum"))
  expect_equal(rowSums(held[-1]), c(19.2, 4.8), ignore_attr = TRUE)
  stuff <- canon_ingredients()
  mica <- stuff[stuff$id == "ember_mica", ]
  expect_equal(held$sal[1], 19.2 * mica$sal * (1 - mica$bound))
  both <- canon_contents(list(mix = canon_brew(tonic), "pale_alum"))
  expect_identical(both$id, c("mix", "body_2"))
  expect_identical(nrow(canon_contents()), nrow(stuff))
  expect_error(canon_contents(c("ember_mica", "pale_alum"), grams = 1:3), "one for each")
})

test_that("a reading is fresh at each call, and set.seed() gives it again", {
  two <- c("ember_mica", "pale_alum")
  readers <- list(
    canon_assay, canon_acidity, canon_loss_on_heating, canon_examine, canon_aetheroscope
  )
  withr::local_preserve_seed()
  for (read in readers) {
    set.seed(1)
    first <- read(two)
    second <- read(two)
    set.seed(1)
    expect_identical(read(two), first)
    expect_false(identical(second, first))
    before <- .Random.seed
    expect_identical(read(two, noise = FALSE), read(two, noise = FALSE))
    expect_identical(.Random.seed, before)
  }
  expect_error(canon_acidity(two, noise = NA), "TRUE or FALSE")
})

test_that("the instruments have the columns of the records, and follow the laws", {
  cabinet <- canon_data("week1")
  bottles <- canon_data("week4")$bottles
  sheet <- canon_assay()
  expect_identical(nrow(sheet), nrow(canon_ingredients()))
  expect_true(all(setdiff(names(cabinet), c("id", "name", "district", "ph", "loss_80", "loss_150")) %in% names(sheet)))
  expect_named(canon_acidity("pale_alum"), c("id", "ph"))
  expect_named(canon_loss_on_heating("pale_alum"), c("id", "loss_80", "loss_150"))
  expect_identical(names(canon_examine("pale_alum")), names(bottles))
  curve <- canon_aetheroscope(canon_brew(tonic), noise = FALSE)
  expect_identical(names(curve)[-1], sprintf("ch%03d", 1:200))
  held <- canon_contents(canon_brew(tonic))
  signatures <- canon_signatures()[-1]
  conc <- unlist(held[names(signatures)]) / held$water * 100
  expect_equal(unlist(curve[-1]), drop(as.matrix(signatures) %*% conc), ignore_attr = TRUE)
  ph <- canon_acidity(c("pale_alum", "brassy_glow_ash"), noise = FALSE)$ph
  expect_gt(ph[1], 9)
  expect_lt(ph[2], 5)
})
