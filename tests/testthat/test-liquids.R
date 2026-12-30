two_layer_vessel <- function(w) {
  v <- new_vessel(w)
  v$free[match(c("phlogiston", "sal"), w$essences)] <- 10
  op_dissolve(op_dissolve(v, "water", 50), "oil", 50)
}

test_that("the liquids are three, and pouring one adds a layer", {
  liq <- liquids()
  expect_identical(liq$liquid, c("water", "oil", "mercury"))
  expect_identical(liq$density, c(1, 0.9, 13.5))
  expect_identical(liq$conducts, c(TRUE, FALSE, TRUE))
  expect_identical(liq$burns, c(FALSE, TRUE, FALSE))
  w <- workshop_world()
  v <- brew(w, "saltstone:5|S:water:50|S:oil:50|S:water:20|S:mercury:10")$vessel
  expect_equal(v$liquids, c(water = 70, oil = 45, mercury = 135))
  expect_equal(vessel_volumes(v), c(water = 70, oil = 50, mercury = 10))
})

test_that("layers share the free essence by volume times affinity", {
  w <- workshop_world()
  aff <- affinity_matrix(w)
  phl <- match("phlogiston", w$essences)
  sal <- match("sal", w$essences)
  p <- layer_shares(c(water = 50, oil = 50, mercury = 0), aff)
  expect_equal(unname(p[phl, "oil"]), 0.75)
  expect_equal(unname(p[sal, "water"]), 0.9)
  expect_equal(rowSums(p), rep(1, 6))
  expect_true(all(layer_shares(c(water = 0, oil = 0, mercury = 0), aff) == 0))
  one <- layer_shares(c(water = 0, oil = 80, mercury = 0), aff)
  expect_true(all(one[, "oil"] == 1))
})

test_that("decanting separates a layer with its share of the free essence", {
  w <- workshop_world()
  phl <- match("phlogiston", w$essences)
  sal <- match("sal", w$essences)
  v <- two_layer_vessel(w)
  v$bound[sal] <- 2
  v$residue <- 1
  v$filler <- 3
  v$catalyst[sal] <- 3
  v$sealed <- TRUE
  layer <- op_decant(v, w, "oil", "layer")
  rest <- op_decant(v, w, "oil", "rest")
  expect_equal(layer$free[c(phl, sal)], c(7.5, 1))
  expect_equal(rest$free[c(phl, sal)], c(2.5, 9))
  expect_equal(layer$liquids, c(water = 0, oil = 45, mercury = 0))
  expect_equal(rest$liquids, c(water = 50, oil = 0, mercury = 0))
  expect_identical(c(sum(layer$bound), layer$residue, layer$filler, sum(layer$catalyst)), c(0, 0, 0, 0))
  expect_identical(c(rest$bound[sal], rest$residue, rest$filler, rest$catalyst[sal]), c(2, 1, 3, 3))
  expect_equal(vessel_mass(layer), vessel_mass(v))
  expect_equal(vessel_mass(rest), vessel_mass(v))
  expect_false(layer$sealed || rest$sealed)
  none <- op_decant(v, w, "mercury", "layer")
  expect_identical(vessel_content(none) + sum(none$liquids), 0)
  expect_equal(vessel_mass(none), vessel_mass(v))
  same <- op_decant(v, w, "mercury", "rest")
  expect_identical(same$free, v$free)
  expect_identical(same$liquids, v$liquids)
  only <- op_decant(rest, w, "water", "layer")
  expect_identical(only$free, rest$free)
  expect_identical(vessel_content(only), sum(rest$free))
})

test_that("a filter lets through only the essence dissolved in the layer", {
  w <- workshop_world()
  phl <- match("phlogiston", w$essences)
  sal <- match("sal", w$essences)
  v <- two_layer_vessel(w)
  v$bound[sal] <- 2
  v$residue <- 1
  v$filler <- 3
  filtrate <- op_decant(v, w, "oil", "filtrate")
  expect_equal(filtrate$free[c(phl, sal)], c(7.5 * 0.9, 1 * 0.1))
  expect_true(all(filtrate$free <= op_decant(v, w, "oil", "layer")$free))
  expect_equal(filtrate$liquids, c(water = 0, oil = 45, mercury = 0))
  expect_identical(c(sum(filtrate$bound), filtrate$residue, filtrate$filler), c(0, 0, 0))
  expect_equal(vessel_mass(filtrate), vessel_mass(v))
  expect_false(filtrate$sealed)
  out <- brew(w,
    recipe() |> add("saltstone", 4) |> grind(3) |> dissolve("water", 50) |> decant("water", "filtrate"), metrics = FALSE)$vessel
  layer <- brew(w,
    recipe() |> add("saltstone", 4) |> grind(3) |> dissolve("water", 50) |> decant("water", "layer"), metrics = FALSE)$vessel
  expect_equal(out$free, layer$free * w$constants$aff_water)
})

test_that("decanting is written and parsed in signatures", {
  r <- recipe() |> add("saltstone", 4) |> dissolve("water", 50) |>
    dissolve("oil", 50) |> decant("oil", "rest")
  expect_identical(recipe_signature(r), "saltstone:4|S:water:50|S:oil:50|L:oil:rest")
  expect_identical(parse_signature(recipe_signature(r)), r)
  f <- recipe() |> add("saltstone", 4) |> dissolve("water", 50) |> decant("water", "filtrate")
  expect_identical(recipe_signature(f), "saltstone:4|S:water:50|L:water:filtrate")
  expect_identical(parse_signature(recipe_signature(f)), f)
  expect_identical(decant(recipe(), "water")$steps[[1]]$keep, "layer")
  expect_error(decant(recipe(), "vinegar"))
  expect_error(decant(recipe(), "water", "all"))
})

test_that("two essences kept in different layers barely unite", {
  w <- workshop_world()
  n <- length(w$essences)
  w$constants$g0 <- 0
  w$constants$decomposes <- Inf
  w$constants$heat <- 0
  j <- 2
  pair <- wheel_index(c(j - 1, j + 1), n)
  union_in <- function(aff_first, aff_second) {
    w$constants$aff_water[pair] <- c(aff_first[1], aff_second[1])
    w$constants$aff_oil[pair] <- c(aff_first[2], aff_second[2])
    v <- new_vessel(w)
    v$free[pair] <- 5
    v <- op_dissolve(op_dissolve(v, "water", 50), "oil", 50)
    v$sealed <- TRUE
    v$temp <- 20
    integrate_vessel(v, w, 1)$residue
  }
  apart <- union_in(c(0.9, 0.05), c(0.05, 0.9))
  together <- union_in(c(0.9, 0.05), c(0.9, 0.05))
  expect_gt(apart, 0)
  expect_lt(apart, together / 5)
})

test_that("current changes only the essence in the conducting layers", {
  w <- workshop_world()
  n <- length(w$essences)
  w$constants$gate[] <- 1
  w$constants$h0 <- 0
  j <- 2
  turned <- function(aff) {
    w$constants$aff_water[j] <- aff[1]
    w$constants$aff_oil[j] <- aff[2]
    v <- new_vessel(w)
    v$free[j] <- 10
    v <- op_dissolve(op_dissolve(v, "water", 50), "oil", 50)
    op_galvanize(v, w, 6, 10)$free[wheel_index(j - 1, n)]
  }
  in_water <- turned(c(0.9, 0.05))
  in_oil <- turned(c(0.05, 0.9))
  expect_gt(in_water, 0.1)
  expect_lt(in_oil, in_water / 10)
})

test_that("flammable essence burns only in the oil layer", {
  w <- workshop_world()
  phl <- match("phlogiston", w$essences)
  v <- new_vessel(w)
  v$free[phl] <- 40
  v <- op_dissolve(op_dissolve(v, "water", 100), "oil", 100)
  v$temp <- 200
  burnt <- check_ignition(v, w)
  expect_identical(burnt$events, "ignition")
  expect_equal(burnt$free[phl], 10)
  expect_equal(burnt$residue, 30)
  dry <- op_decant(v, w, "oil", "rest")
  expect_identical(check_ignition(dry, w)$events, character())
})

test_that("each liquid boils over and evaporates at its own boiling point", {
  w <- workshop_world()
  phl <- match("phlogiston", w$essences)
  v <- two_layer_vessel(w)
  v$temp <- 120
  over <- boil_over(v, w)
  expect_identical(over$events, "boil_over")
  expect_equal(over$liquids, c(water = 35, oil = 45, mercury = 0))
  expect_equal(over$free[phl], 10 - 0.3 * 2.5 * 0.3)
  expect_equal(vessel_mass(over), vessel_mass(v))
  out <- brew(w, "saltstone:5|S:water:50|S:oil:50|H150:90")$vessel
  expect_identical(out$liquids[["water"]], 0)
  expect_gt(out$liquids[["oil"]], 44.9)
  expect_equal(out$removed$liquids[["water"]], 50)
  runaway <- brew(w, "steam_spring:30|G3|S:water:50|S:oil:50|H100:20")$vessel
  expect_lte(runaway$temp, 100)
})

test_that("a liquid ingredient brings its liquid to its layer", {
  n5 <- test_worlds()$n5
  ing <- n5$ingredients
  sap <- ing[1, ]
  sap$id <- "sap"
  ing <- rbind(ing, sap)
  ing$water <- c(rep(0, nrow(ing) - 1), 0.5)
  ing[nrow(ing), n5$essences] <- 0.5 * ing[nrow(ing), n5$essences]
  w <- make_world(n5$essences, ing, n5$potions, id = "sap")
  v <- brew(w, "sap:10")$vessel
  expect_equal(v$liquids, c(water = 5, oil = 0, mercury = 0))
  expect_equal(vessel_content(v) + sum(v$liquids), 10)
  expect_equal(v$filler, 10 * (1 - sum(ing[nrow(ing), n5$essences]) - 0.5))
  expect_equal(brew(w, "sap:10|S:water:20")$vessel$liquids[["water"]], 25)
  ing$water[nrow(ing)] <- 0.9
  expect_error(make_world(n5$essences, ing, n5$potions), "sum of at most 1")
  expect_true(all(n5$ingredients[c("water", "oil", "mercury")] == 0))
  workshop <- workshop_world()$ingredients
  expect_true(all(colSums(workshop[c("water", "oil", "mercury")] > 0) > 0))
})

test_that("bottled potions are the reference brews of the potions that keep", {
  w <- workshop_world()
  body <- bottled_potion(w, "phoenix_oil")
  expect_equal(sum(body$free) + sum(body$bound) + body$residue + body$filler + sum(body$liquids), 1)
  ref <- brew(w, w$potions$reference[w$potions$id == "phoenix_oil"])$vessel
  out <- brew(w, "saltstone:4|@phoenix_oil:10")$vessel
  salt <- brew(w, "saltstone:4")$vessel
  total <- vessel_content(ref) + sum(ref$liquids)
  expect_equal(out$free, salt$free + 10 * ref$free / total)
  expect_equal(out$liquids, salt$liquids + 10 * ref$liquids / total)
  expect_equal(vessel_mass(out), 14)
  expect_identical(out$fired, 0)
  r <- recipe() |> add("saltstone", 4) |> add("@phoenix_oil", 10)
  expect_identical(recipe_signature(r), "@phoenix_oil:10|saltstone:4")
  expect_identical(parse_signature(recipe_signature(r)), r)
  expect_error(brew(w, "@vigour:5"), "does not keep")
  expect_error(brew(w, "@elixir:5"), "No bottled potion `elixir`")
  hidden <- w
  hidden$potions$hidden[hidden$potions$id == "phoenix_oil"] <- TRUE
  expect_error(brew(hidden, "@phoenix_oil:5"), "No bottled potion `phoenix_oil`")
  expect_error(add(recipe(), "@Vigour", 1), "potion id")
  pot <- w$potions
  pot$reference[1] <- "@phoenix_oil:10|H80:20"
  expect_error(
    make_world(w$essences, w$ingredients, pot, constants = w$constants),
    "not of bottled potions"
  )
})

test_that("affinities must be in (0, 1]", {
  w <- workshop_world()
  k <- w$constants
  k$aff_oil[2] <- 0
  expect_error(
    make_world(w$essences, w$ingredients, w$potions, constants = k),
    "Affinities must be in"
  )
})
