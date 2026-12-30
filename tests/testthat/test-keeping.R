test_that("a rest has a temperature, written after its days unless 18", {
  r <- recipe() |> add("saltstone", 5) |> rest(30) |> rest(90, 4)
  expect_identical(recipe_signature(r), "saltstone:5|R30|R90:4")
  expect_identical(parse_signature("saltstone:5|R30|R90:4"), r)
  expect_identical(r$steps[[2]]$celsius, 18)
  expect_identical(rest(recipe(), 5, 3.6)$steps[[1]]$celsius, 4)
  expect_error(rest(recipe(), 5, 41), "0 to 40")
  expect_error(rest(recipe(), 5, -1), "0 to 40")
  expect_identical(rest_celsius(list(op = "rest", days = 5)), 18)
})

test_that("a brew changes more slowly in the cold", {
  w <- workshop_world()
  ref <- w$potions$reference[w$potions$id == "clarity"]
  fresh <- brew(w, ref)$vessel
  warm <- brew(w, paste0(ref, "|R60"))$vessel
  cold <- brew(w, paste0(ref, "|R60:4"))$vessel
  expect_lt(sum(abs(cold$free - fresh$free)), sum(abs(warm$free - fresh$free)))
  expect_equal(vessel_mass(cold), vessel_mass(fresh), tolerance = 1e-9)
})

test_that("shelf_life() gives how long a brew keeps its grade and its potion", {
  w <- workshop_world()
  ref <- function(id) w$potions$reference[w$potions$id == id]
  s <- shelf_life(w, ref("clarity"), days = c(30, 90, 180))
  expect_s3_class(s, "aw_shelf_life")
  expect_identical(s$potion, "clarity")
  expect_identical(s$celsius, 4)
  expect_identical(s$checks$days, c(30, 90, 180))
  expect_identical(s$keeps, 90)
  expect_lte(s$best_before, s$keeps)
  expect_output(print(s), "best before 90 days")
  expect_lt(shelf_life(w, ref("clarity"), celsius = 18, days = c(30, 90, 180))$keeps, s$keeps)
  expect_identical(shelf_life(w, ref("vigour"), days = 7)$keeps, 0)
  sludge <- shelf_life(w, "saltstone:5", days = 7)
  expect_identical(c(sludge$best_before, sludge$keeps), c(0, 0))
  expect_output(print(sludge), "keeps nothing")
  expect_identical(shelf_life(w, parse_signature(ref("clarity")), days = 30)$keeps, 30)
  expect_error(shelf_life(w, ref("clarity"), days = 0), "positive")
  expect_error(shelf_life(w, ref("clarity"), celsius = 50), "0 to 40")
})

test_that("a potion keeps when it is still the same potion, at any grade, after 90 days cold", {
  w <- workshop_world()
  expect_identical(w$globals$keep_days, 90L)
  expect_identical(w$globals$keep_celsius, 4L)
  expect_identical(bottled_potion(w, "galvanic_ichor")$residue >= 0, TRUE)
  expect_error(brew(w, "@rustbane:5"), "does not keep")
  bottled <- vapply(w$potions$id[!w$potions$hidden], function(p) {
    tryCatch({
      bottled_potion(w, p)
      TRUE
    }, error = function(e) FALSE)
  }, TRUE)
  expect_identical(
    names(bottled)[bottled],
    c("levitation", "furnace_heart", "clarity", "phoenix_oil", "galvanic_ichor", "three_principles")
  )
})
