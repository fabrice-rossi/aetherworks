test_that("mass is conserved after every operation, on random recipes", {
  check_path <- function(r, w) {
    path <- vessel_path(r, w)
    for (i in seq_along(r$steps)) {
      before <- vessel_mass(path[[i]])
      after <- vessel_mass(path[[i + 1]])
      step <- r$steps[[i]]
      added <- if (path[[i]]$exploded) {
        0
      } else if (step$op == "add") {
        step$grams
      } else if (step$op == "dissolve") {
        step$ml * liquid_constants()$density[[step$liquid]]
      } else if (step$op == "blend") {
        check_path(step$preparation, w)
      } else {
        0
      }
      expect_lt(abs(after - before - added), 1e-9 * max(before + added, 1))
    }
    vessel_mass(path[[length(path)]])
  }
  for (w in test_worlds()) {
    recipes <- with_rng(test_seed(paste0("conservation:", w$id)), {
      replicate(40, random_recipe(w), simplify = FALSE)
    })
    expect_true(any(vapply(recipes, function(r) {
      any(vapply(r$steps, `[[`, "", "op") == "blend")
    }, logical(1))))
    for (r in recipes) {
      check_path(r, w)
    }
  }
})

test_that("an absent essence only appears through its predecessor under heat", {
  for (w in test_worlds()) {
    n <- length(w$essences)
    w$constants$gate <- 1
    w$constants$h0 <- 0
    w$constants$decomposes <- Inf
    for (j in seq_len(n)) {
      v <- single_essence_vessel(w, j)
      v$temp <- 150
      v <- integrate_vessel(v, w, 2)
      ahead <- v$free[wheel_index(j + seq_len(n - 1), n)]
      expect_gt(ahead[1], 0)
      expect_true(all(diff(ahead[1:3]) < 0))
      expect_true(all(diff(ahead) <= 0))
    }
  }
})

test_that("the two neighbours of an essence unite into it, for any n", {
  for (w in test_worlds()) {
    n <- length(w$essences)
    w$constants$decomposes <- Inf
    w$constants$heat <- 0
    for (j in seq_len(n)) {
      v <- single_essence_vessel(w, wheel_index(j - 1, n))
      v$free[wheel_index(j + 1, n)] <- 10
      v$temp <- 120
      after <- integrate_vessel(v, w, 10, generation = FALSE)
      lost <- v$free - after$free
      expect_gt(after$free[j], 0)
      expect_equal(lost[wheel_index(j - 1, n)], lost[wheel_index(j + 1, n)])
      joined <- lost[wheel_index(j - 1, n)] + lost[wheel_index(j + 1, n)]
      expect_equal(after$free[j], (1 - w$globals$rho) * joined)
      expect_equal(after$residue, w$globals$rho * joined)
      expect_identical(sum(after$free > 0), 3L)
    }
  }
})

test_that("heat turns the wheel forward and current turns it backward, for any n", {
  for (w in test_worlds()) {
    n <- length(w$essences)
    for (j in seq_len(n)) {
      heated <- op_heat(single_essence_vessel(w, j), w, 150, 10)
      expect_gt(heated$free[wheel_index(j + 1, n)], 10 * heated$free[wheel_index(j - 1, n)])
      cold <- single_essence_vessel(w, j)
      galvanized <- op_galvanize(cold, w, 6, 10)
      expect_gt(
        galvanized$free[wheel_index(j - 1, n)],
        10 * galvanized$free[wheel_index(j + 1, n)]
      )
    }
  }
})

test_that("a brew is reproducible bit for bit", {
  w <- workshop_world()
  sig <- "ember_scale:12|star_dust:6|G2|S:oil:100|P1.5|H140:25|D:res:120:20|V6:10|Q|R20"
  expect_identical(brew(w, sig), brew(w, sig))
})

test_that("each hand-made potion has a reference recipe that brews it", {
  w <- workshop_world()
  for (i in seq_len(nrow(w$potions))) {
    out <- brew(w, w$potions$reference[i])
    expect_identical(out$potion, w$potions$id[i])
    expect_gte(max(score_potions(w, out$vessel$free)), w$globals$grades[["crude"]] + 0.05)
    expect_false(is.na(out$grade))
  }
})

test_that("a perilous potion must end quenched", {
  w <- workshop_world()
  reference <- w$potions$reference[w$potions$id == "rustbane"]
  expect_identical(brew(w, reference)$potion, "rustbane")
  unquenched <- sub("\\|Q$", "", reference)
  expect_identical(brew(w, unquenched)$potion, "sludge")
  expect_false(brew(w, paste0(reference, "|H95:1"))$potion == "rustbane")
})

test_that("a potion needs a coction after its last addition", {
  w <- workshop_world()
  mix <- "rivet_ore:10|saltstone:6|G3|S:water:200"
  fired <- brew(w, paste0(mix, "|H80:20"))
  expect_identical(fired$potion, "brass_skin")
  expect_true(fired$fired)
  for (tail in c("|H80:19", "|H79:20", "")) {
    out <- brew(w, paste0(mix, tail))
    expect_identical(out$potion, "sludge")
    expect_false(out$fired)
    expect_gte(max(score_potions(w, out$vessel$free)), w$globals$grades[["crude"]])
  }
  expect_identical(brew(w, paste0(mix, "|H80:10|H50:30|H120:10"))$potion, "brass_skin")
  expect_identical(brew(w, paste0(mix, "|H80:20|saltstone:0.1"))$potion, "sludge")
  expect_output(print(brew(w, mix)), "no coction")
})

test_that("a preparation brews apart and pours into the vessel", {
  w <- workshop_world()
  main <- "saltstone:10|G3|S:water:100|H90:20"
  preparation <- "cinder_ore:8|G3|S:oil:150|H90:30"
  out <- brew(w, paste0(main, "|+[", preparation, "]"))
  a <- brew(w, main)$vessel
  b <- brew(w, preparation)$vessel
  v <- out$vessel
  expect_identical(v$free, a$free + b$free)
  expect_identical(v$residue, a$residue + b$residue)
  expect_identical(v$liquids, a$liquids + b$liquids)
  expect_true(all(v$liquids[c("water", "oil")] > 0))
  weight <- c(
    vessel_content(a) + sum(vessel_volumes(a)),
    vessel_content(b) + sum(vessel_volumes(b))
  )
  expect_equal(v$temp, sum(weight * c(a$temp, b$temp)) / sum(weight))
  expect_identical(v$fired, 20)
  expect_true(out$fired)
  expect_identical(
    brew(w, "saltstone:10|S:water:100|+[cinder_ore:8|H90:30]")$vessel$fired, 0
  )
  expect_false(brew(w, paste0(main, "|Q|+[", preparation, "]"))$vessel$quenched)
  expect_true(brew(w, paste0(main, "|Q|+[", preparation, "|Q]"))$vessel$quenched)
  expect_true(brew(w, paste0("+[", main, "|Q]"))$vessel$quenched)
  expect_false(brew(w, paste0(main, "|P1|+[", preparation, "]"))$vessel$sealed)
  nested <- brew(w, paste0(main, "|+[", preparation, "|+[", main, "]]"))$vessel
  expect_equal(nested$free, 2 * a$free + b$free)
})

test_that("a preparation that explodes is lost, and the brew goes on", {
  w <- workshop_world()
  boom <- "mist_dust:20|S:water:100|P3|H180:20"
  out <- brew(w, paste0("saltstone:10|S:water:100|+[", boom, "]"))
  expect_identical(out$events, "explosion")
  expect_false(out$vessel$exploded)
  expect_identical(out$vessel$liquids[["water"]], 100)
  expect_equal(vessel_mass(out$vessel), 230)
  expect_equal(sum(out$vessel$removed$essence) + out$vessel$removed$filler, 20)
  expect_equal(out$vessel$removed$liquids[["water"]], 100)
})

test_that("a sealed vessel above its rating explodes and the brew is lost", {
  w <- workshop_world()
  out <- brew(w, "mist_dust:20|S:water:100|P3|H180:20")
  expect_identical(out$potion, "explosion")
  expect_identical(out$events, "explosion")
  expect_true(is.na(out$grade))
})

test_that("flammable essence ignites in hot oil and burns to residue", {
  w <- workshop_world()
  out <- brew(w, "ember_scale:40|G3|S:oil:100|H200:5", trace = TRUE)
  expect_true("ignition" %in% out$events)
  expect_lt(out$vessel$free[1], 1)
  expect_gt(out$vessel$residue, 10)
  expect_false("ignition" %in% brew(w, "ember_scale:40|G3|S:water:100|H95:5")$events)
})

test_that("an open vessel boils over and loses liquid above its boiling point", {
  w <- workshop_world()
  out <- brew(w, "mist_dust:10|S:water:100|H120:10")
  expect_true("boil_over" %in% out$events)
  expect_lt(out$vessel$liquids[["water"]], 70)
  sealed <- brew(w, "mist_dust:10|S:water:100|P1|H120:10")
  expect_false("boil_over" %in% sealed$events)
  expect_identical(sealed$vessel$liquids[["water"]], 100)
})

test_that("distillation separates volatile from fixed essences", {
  w <- workshop_world()
  base <- "glimglow:10|saltstone:10|G3|S:water:100"
  distillate <- brew(w, paste0(base, "|D:dist:150:45"))$vessel
  residue <- brew(w, paste0(base, "|D:res:150:45"))$vessel
  sal <- match("sal", w$essences)
  vapor <- match("vapor", w$essences)
  expect_identical(distillate$free[sal], 0)
  expect_gt(distillate$free[vapor], 0.9 * residue$removed$essence[vapor])
  expect_gt(residue$free[sal], 0)
  expect_lt(residue$free[vapor], 0.05 * residue$removed$essence[vapor])
  expect_equal(distillate$free[vapor], residue$removed$essence[vapor])
  expect_identical(distillate$temp, 18)
  expect_identical(sum(residue$liquids), 0)
})

test_that("quenching rebinds part of the fixed essences only", {
  w <- workshop_world()
  before <- brew(w, "chalkspar:10|glimglow:10|G3|S:water:100")$vessel
  after <- brew(w, "chalkspar:10|glimglow:10|G3|S:water:100|Q")$vessel
  fixed <- is.infinite(w$constants$boils)
  expect_equal(after$free[fixed], 0.7 * before$free[fixed])
  expect_identical(after$free[!fixed], before$free[!fixed])
  expect_identical(after$temp, 15)
})

test_that("outcomes carry every metric and print", {
  w <- workshop_world()
  out <- brew(w, w$potions$reference[1], trace = TRUE)
  expect_s3_class(out, "aw_outcome")
  expect_named(out$effects, sprintf("effect_%02d", 1:15))
  expect_true(all(abs(out$effects) <= w$effects$emax))
  expect_match(out$colour, "^#[0-9A-F]{6}$")
  expect_gt(out$potency, 0)
  expect_gt(out$stability, 0)
  expect_identical(nrow(out$trace), length(parse_signature(w$potions$reference[1])$steps))
  expect_output(print(out), w$potions$id[1])
  expect_false(any(c("score", "scores", "purity", "balance") %in% names(out)))
  expect_no_match(paste(capture.output(print(out)), collapse = " "), "score|purity|balance")
  empty <- brew(w, recipe())
  expect_identical(empty$potion, "sludge")
})

test_that("brewing checks its ingredients, and a world without potions brews sludge", {
  w <- workshop_world()
  expect_error(brew(w, "unknown_root:5"), "No ingredient `unknown_root`")
  expect_error(brew(list(), "glimglow:5"), "must be a world")
  none <- test_worlds()$n5
  none <- make_world(none$essences, none$ingredients,
    data.frame(id = character(), keys = I(list())),
    id = "no_potions"
  )
  out <- brew(none, "pure_gelum:10|S:water:50|H95:5")
  expect_identical(out$potion, "sludge")
  expect_identical(dim(score_potions(none, out$vessel$free)), c(1L, 0L))
})

test_that("score_potions() scores compositions as brew() does", {
  w <- workshop_world()
  out <- brew(w, w$potions$reference[1])
  direct <- score_potions(w, out$vessel$free)
  expect_identical(dim(direct), c(1L, nrow(w$potions)))
  expect_identical(colnames(direct), w$potions$id)
  expect_identical(names(which.max(direct[1, ])), out$potion)
  expect_identical(grade_of(max(direct), w), out$grade)
  several <- score_potions(w, rbind(out$vessel$free, 2 * out$vessel$free, numeric(6)))
  expect_equal(several[1, ], several[2, ])
  expect_true(all(several[3, ] == 0))
  expect_error(score_potions(w, c(1, 2)), "6 non-negative amounts")
  expect_error(score_potions(w, c(1, 2, 3, 4, 5, -6)), "non-negative")
})

test_that("a brew without metrics finds the same potion, faster", {
  w <- workshop_world()
  for (ref in w$potions$reference) {
    full <- brew(w, ref)
    lean <- brew(w, ref, metrics = FALSE)
    expect_identical(lean$potion, full$potion)
    expect_identical(lean$grade, full$grade)
    expect_identical(lean$potency, full$potency)
    expect_true(is.na(lean$toxicity) && is.na(lean$colour) && is.null(lean$effects))
  }
})
