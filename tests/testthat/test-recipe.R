test_that("recipes round their values and merge runs of additions", {
  r <- recipe() |>
    add("star_dust", 2.04) |>
    add("glimglow", 3) |>
    add("star_dust", 1) |>
    heat(95.4, 4.6) |>
    add("glimglow", 1)
  expect_identical(
    recipe_signature(r),
    "glimglow:3|star_dust:3|H95:5|glimglow:1"
  )
  expect_identical(recipe_signature(seal(recipe())), "P1")
  expect_identical(
    recipe_signature(add(add(recipe(), "salt_x", 1), "salt1", 1)),
    "salt1:1|salt_x:1"
  )
  expect_output(print(r), "glimglow:3")
})

test_that("recipes reject meaningless steps", {
  expect_error(add(recipe(), "Star Dust", 1), "ingredient id")
  expect_error(add(recipe(), "star_dust", 0.01), "positive")
  expect_error(grind(recipe(), 4), "1, 2 or 3")
  expect_error(dissolve(recipe(), "vinegar", 10))
  expect_error(heat(recipe(), 900, 10), "0 to 400")
  expect_error(recipe_signature(list()), "must be a recipe")
})

test_that("parse_signature() inverts recipe_signature() on random recipes", {
  for (w in test_worlds()) {
    recipes <- with_rng(test_seed(paste0("signatures:", w$id)), {
      replicate(50, random_recipe(w), simplify = FALSE)
    })
    for (r in recipes) {
      expect_identical(parse_signature(recipe_signature(r)), r)
    }
  }
  expect_identical(parse_signature(""), recipe())
  expect_error(parse_signature("star_dust:1|X3"), "token `X3`")
})

test_that("preparations are written in brackets and parsed back", {
  preparation <- recipe() |> add("glimglow", 4) |> heat(90, 20)
  r <- recipe() |> add("saltstone", 2) |> blend(preparation) |> quench()
  sig <- "saltstone:2|+[glimglow:4|H90:20]|Q"
  expect_identical(recipe_signature(r), sig)
  expect_identical(parse_signature(sig), r)
  expect_identical(blend(recipe(), "glimglow:4|H90:20"), recipe() |> blend(preparation))
  nested <- "a:1|+[b:1|+[c:1|H90:20]|Q]|+[d:2]"
  expect_identical(recipe_signature(parse_signature(nested)), nested)
  expect_error(blend(recipe(), recipe()), "at least one step")
  expect_error(parse_signature("a:1|+[b:1"), "brackets")
  expect_error(parse_signature("a:1]|+[b:1"), "brackets")
  expect_error(parse_signature("a:1|+[]"), "at least one step")
})
