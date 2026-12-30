test_that("a random draw is the same on every platform", {
  x <- with_rng(test_seed("platform:draw"), {
    list(runif = runif(3), rnorm = rnorm(3), rgamma = rgamma(3, 2), sample = sample(1000, 5))
  })
  expect_equal(x$runif, c(
    0.257633725879714, 0.0234669698402286, 0.307418502401561
  ), tolerance = 1e-8)
  expect_equal(x$rnorm, c(
    0.80281506866453, -0.0106372802652757, 0.0205889445756681
  ), tolerance = 1e-8)
  expect_equal(x$rgamma, c(
    3.50204029721902, 2.44788062461239, 2.72619850831137
  ), tolerance = 1e-8)
  expect_identical(x$sample, c(285L, 823L, 243L, 819L, 663L))
})

test_that("a brew and its reading are the same on every platform", {
  w <- workshop_world()
  r <- recipe() |>
    add("ember_scale", 14.4) |>
    add("quickbloom", 9.6) |>
    grind(3) |>
    dissolve("water", 200) |>
    heat(80, 20) |>
    pressurize(1.5) |>
    heat(120, 10) |>
    galvanize(6, 10) |>
    quench() |>
    rest(10, 18)
  out <- brew(w, r)
  expect_equal(unname(out$vessel$free), c(
    0.639784576567474, 0.136874497239463, 0.056567124230844, 3.55183982394864, 1.89718092180951,
    2.24256890042248
  ), tolerance = 1e-8)
  expect_equal(unname(out$vessel$bound), c(
    0.0577302172464877, 0.00809045799891395, 0, 0.0911890604962335, 0.486235241707309,
    0.582856394460438
  ), tolerance = 1e-8)
  expect_equal(out$vessel$residue, 7.94515905822653, tolerance = 1e-8)

  reading <- examine(w, list(as_body(w, out)), test_seed("platform:reading"))
  shown <- c(
    "colour_r", "viscosity", "smell_smoky", "smell_sweet", "effect_01", "effect_15",
    "ch001", "ch100", "ch200"
  )
  expect_equal(unname(unlist(reading[shown])), c(
    0.252922023162114, 1.03222919610002, 0, 2, 6.12199391533007, 7.9351039901725, 0.0945023214602548,
    0.134670366175917, 0.192449412253222
  ), tolerance = 1e-8)
})
