test_that("current flows through water and mercury, not through oil", {
  for (w in test_worlds()) {
    n <- length(w$essences)
    w$constants$gate[] <- 1
    j <- 2
    for (liquid in c("water", "mercury", "oil")) {
      v <- single_essence_vessel(w, j)
      v$liquids <- no_liquids()
      v$liquids[[liquid]] <- 100 * liquid_constants()$density[[liquid]]
      v0 <- v
      galvanized <- op_galvanize(v, w, 6, 10)
      rested <- integrate_vessel(v0, w, 10, generation = FALSE)
      turned <- galvanized$free[wheel_index(j - 1, n)] - rested$free[wheel_index(j - 1, n)]
      if (liquid == "oil") {
        expect_lt(abs(turned), 1e-9)
      } else {
        expect_gt(turned, 0.1)
      }
    }
  }
})

test_that("heat hardly crosses a nearly closed gate, and its catalyst opens it", {
  w <- workshop_world()
  n <- length(w$essences)
  aether <- match("aether", w$essences)
  expect_lt(w$constants$gate[aether], 0.1)
  star_dust <- match("star_dust", w$ingredients$id)
  expect_identical(w$ingredients$catalyst[star_dust], "aether")
  closed <- single_essence_vessel(w, aether)
  opened <- closed
  opened$catalyst[aether] <- 2
  forward <- function(v) op_heat(v, w, 150, 10)$free[aether + 1]
  expect_gt(forward(opened), 10 * forward(closed))
  quint <- single_essence_vessel(w, aether + 1)
  quint_cat <- quint
  quint_cat$catalyst[aether] <- 2
  back <- function(v) op_galvanize(v, w, 6, 10)$free[aether]
  expect_gt(back(quint_cat), 10 * back(quint))
  w$constants$gate[] <- 1
  expect_equal(forward(opened), forward(closed))
})

test_that("adding a catalyst records it, and preparations pour their catalysts", {
  w <- workshop_world()
  aether <- match("aether", w$essences)
  out <- brew(w, "star_dust:3|S:water:100|+[star_dust:2|S:water:50]")
  expect_equal(out$vessel$catalyst[aether], 5)
  expect_equal(sum(out$vessel$catalyst), 5)
  expect_identical(brew(w, "star_dust:3|S:water:100|D:dist:150:20")$vessel$catalyst, numeric(length(w$essences)))
})

test_that("an essence decomposes into residue above its decomposition point", {
  for (w in test_worlds()) {
    w$constants$heat <- 0
    for (j in which(is.finite(w$constants$decomposes))) {
      below <- single_essence_vessel(w, j)
      below$temp <- w$constants$decomposes[j] - 40
      above <- below
      above$temp <- w$constants$decomposes[j] + 20
      cool <- integrate_vessel(below, w, 10, generation = FALSE)
      hot <- integrate_vessel(above, w, 10, generation = FALSE)
      expect_lt(cool$residue, 0.05)
      expect_gt(hot$residue, 2)
    }
  }
})

test_that("a union that gives off heat warms the brew, and can run away", {
  w <- workshop_world()
  sig <- "steam_spring:30|G3|S:water:%d|P2|H100:20"
  crowded <- brew(w, sprintf(sig, 50))
  diluted <- brew(w, sprintf(sig, 200))
  expect_true("runaway" %in% crowded$events)
  expect_false("runaway" %in% diluted$events)
  neutral <- w
  neutral$constants$heat <- 0
  w$constants$heat <- -w$constants$heat
  cooled <- brew(w, sprintf(sig, 50))
  expect_lt(cooled$vessel$temp, brew(neutral, sprintf(sig, 50))$vessel$temp - 1)
  expect_false("runaway" %in% cooled$events)
  open <- brew(workshop_world(), "steam_spring:30|G3|S:water:50|H100:20")
  expect_lte(open$vessel$temp, 100)
})

test_that("a distillation takes time", {
  w <- workshop_world()
  base <- "glimglow:10|saltstone:10|G3|S:water:100|D:dist:150:"
  collected <- vapply(c(5, 10, 40), function(m) {
    sum(vessel_volumes(brew(w, paste0(base, m))$vessel))
  }, numeric(1))
  expect_true(all(diff(collected) > 0))
  expect_lt(collected[1], 60)
  expect_gt(collected[3], 99)
})

test_that("a vacuum still lowers boiling points and spares what decomposes", {
  expect_equal(boiling_point(100, 0.1), 33.4, tolerance = 1e-3)
  expect_identical(boiling_point(c(90, Inf), 1), c(90, Inf))
  expect_identical(boiling_point(Inf, 0.1), Inf)
  w <- workshop_world()
  vapor <- match("vapor", w$essences)
  base <- "glimglow:10|saltstone:10|G3|S:water:100|D:dist:50:20"
  expect_lt(sum(vessel_volumes(brew(w, base)$vessel)), 1)
  vacuum <- brew(w, paste0(base, ":0.1"))$vessel
  expect_gt(sum(vessel_volumes(vacuum)), 90)
  expect_gt(vacuum$free[vapor], 1)
  q <- match("quintessence", w$essences)
  hot <- brew(w, "bloomroot:20|G3|S:water:100|D:res:160:20")$vessel
  cold <- brew(w, "bloomroot:20|G3|S:water:100|D:res:60:20:0.1")$vessel
  expect_lt(sum(vessel_volumes(cold)), 10)
  expect_gt(cold$free[q], 4 * hot$free[q])
  expect_error(recipe() |> distill("residue", 100, 20, atm = 2), "at most 1")
})

test_that("a distillation counts towards the coction", {
  w <- workshop_world()
  sig <- "rivet_ore:15.6|saltstone:8.4|G3|S:water:400|"
  expect_identical(brew(w, paste0(sig, "D:res:90:20:0.9"))$vessel$fired, 20)
  expect_identical(brew(w, paste0(sig, "D:res:50:20:0.1"))$vessel$fired, 0)
})

test_that("a brew below the minimum yield is sludge", {
  w <- workshop_world()
  expect_identical(brew(w, "rivet_ore:15.6|saltstone:8.4|G3|S:water:200|H80:20")$potion, "brass_skin")
  expect_identical(brew(w, "rivet_ore:3|saltstone:2|G3|S:water:200|H80:20")$potion, "sludge")
  w$globals$min_yield <- 0
  expect_identical(brew(w, "rivet_ore:3|saltstone:2|G3|S:water:200|H80:20")$potion, "brass_skin")
})

test_that("worlds check their catalysts and gates", {
  w <- workshop_world()
  ing <- w$ingredients
  ing$catalyst[1] <- "umbra"
  expect_error(
    make_world(w$essences, ing, w$potions, constants = w$constants),
    "catalyst"
  )
  k <- w$constants
  k$gate[1] <- 0
  expect_error(
    make_world(w$essences, w$ingredients, w$potions, constants = k),
    "Gates"
  )
  plain <- make_world(w$essences, w$ingredients[names(w$ingredients) != "catalyst"], w$potions)
  expect_true(all(is.na(plain$ingredients$catalyst)))
})

test_that("quenching slows conjunction, so that a quenched potion keeps", {
  w <- workshop_world()
  ichor <- w$potions$reference[w$potions$id == "galvanic_ichor"]
  unquenched <- sub("\\|Q$", "", ichor)
  aged <- brew(w, paste0(ichor, "|R20"))
  expect_identical(aged$potion, "galvanic_ichor")
  score <- function(out) score_potions(w, out$vessel$free)[, "galvanic_ichor"]
  expect_lt(score(aged), score(brew(w, ichor)))
  expect_gt(
    brew(w, paste0(unquenched, "|R20"))$vessel$residue,
    aged$vessel$residue + 1
  )
  v <- single_essence_vessel(w, 1)
  v$free[3] <- 10
  v$temp <- 80
  quenched <- v
  quenched$quenched <- TRUE
  united <- function(x) integrate_vessel(x, w, 5, generation = FALSE)$free[2]
  expect_lt(united(quenched), 0.05 * united(v))
})

test_that("dry matter reacts dry_slow times as fast, and so does a brew boiled dry", {
  w <- workshop_world()
  w$constants$heat <- 0
  v <- new_vessel(w)
  v$free[] <- c(3, 2, 1, 4, 2, 1)
  v$sealed <- TRUE
  v$temp <- 150
  w1 <- w
  w1$globals$dry_slow <- 1
  slow <- integrate_vessel(v, w, 100)
  fast <- integrate_vessel(v, w1, 100 * w$globals$dry_slow)
  expect_gt(sum(abs(slow$free - v$free)), 0.1)
  expect_equal(slow$free, fast$free, tolerance = 1e-6)
  expect_equal(slow$residue, fast$residue, tolerance = 1e-6)
  wet <- integrate_vessel(op_dissolve(v, "water", 100), w, 1)
  expect_gt(wet$residue, 20 * integrate_vessel(v, w, 1)$residue)
  v$sealed <- FALSE
  damp <- op_dissolve(v, "water", 5)
  once <- integrate_vessel(damp, w, 60, still = TRUE)
  dried <- integrate_vessel(damp, w, 30, still = TRUE)
  expect_identical(dried$liquids[["water"]], 0)
  twice <- integrate_vessel(dried, w, 30, still = TRUE)
  expect_equal(once$free, twice$free, tolerance = 1e-3)
  expect_equal(once$residue, twice$residue, tolerance = 1e-3)
  turned <- function(x) sum(abs(x$free - dried$free))
  expect_lt(turned(twice), 0.05 * turned(integrate_vessel(dried, w1, 30, still = TRUE)))
})

test_that("a long rest stays stable whatever the rates", {
  w <- workshop_world()
  three <- w$potions$reference[w$potions$id == "three_principles"]
  for (q in c(1, 0.01, 0.001)) {
    w$globals$quench_slow <- q
    out <- brew(w, paste0(three, "|R60"))
    expect_true(all(is.finite(out$vessel$free)))
    expect_true(all(out$vessel$free >= -1e-9))
  }
})

test_that("Aether, an elusive essence, forms in the athanor and not in the cellar", {
  w <- workshop_world()
  j <- match("aether", w$essences)
  r <- recipe() |> add("glimglow", 100)
  fresh <- brew(w, r, metrics = FALSE)$vessel
  aged <- brew(w, rest(r, 365), metrics = FALSE)$vessel
  made <- (aged$free + aged$bound - fresh$free - fresh$bound)[j]
  expect_lt(100 * made / sum(fresh$free + fresh$bound), 0.05)
  heated <- brew(w, "mist_dust:8|G3|S:water:100|P1|H160:30", metrics = FALSE)$vessel
  expect_gt(heated$free[j], 0.4 * sum(heated$free))
})
