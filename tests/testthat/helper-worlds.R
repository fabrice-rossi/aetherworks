make_test_world <- function(essences, id) {
  n <- length(essences)
  pure <- diag(0.8, n) + 0.02 * (1 - diag(n))
  mixed <- rbind(
    c(0.3, 0.3, rep(0.05, n - 2)),
    c(rep(0.05, n - 2), 0.3, 0.3),
    rep(0.9 / n, n)
  )
  content <- rbind(pure, mixed)
  colnames(content) <- essences
  ingredients <- data.frame(
    id = c(paste0("pure_", essences), "mix_a", "mix_b", "mix_even"),
    beta = c(rep(0.3, n), 0.5, 0.5, 0.2),
    content
  )
  potions <- data.frame(id = c("first_pair", "far_pair"))
  potions$keys <- list(essences[1:2], essences[c(1, 3)])
  make_world(essences, ingredients, potions, id = id)
}

workshop_world <- function() {
  read_world(test_path("fixtures", "workshop.json"))
}

test_worlds <- function() {
  list(
    canonical = canonical_world(),
    workshop = workshop_world(),
    n5 = make_test_world(c("gelum", "umbra", "sal", "fulgur", "ferrum"), "n5"),
    n7 = make_test_world(
      c("mercurius", "phlogiston", "venenum", "aether", "limus", "quintessence", "gelum"), "n7"
    ),
    n8 = make_test_world(
      c("fulgur", "vapor", "umbra", "sal", "aether", "ferrum", "phlogiston", "limus"), "n8"
    )
  )
}

random_recipe <- function(world, depth = 1) {
  ids <- world$ingredients$id
  r <- recipe()
  for (id in sample(ids, sample(1:3, 1))) {
    r <- add(r, id, round(stats::runif(1, 0.1, 30), 1))
  }
  ops <- c("grind", "dissolve", "heat", "pressurize", "distill", "galvanize", "quench", "rest", "add", "decant")
  if (depth > 0) {
    ops <- c(ops, "blend")
  }
  ops <- sample(
    ops,
    sample(2:7, 1),
    replace = TRUE
  )
  for (op in ops) {
    r <- switch(op,
      grind = grind(r, sample(1:3, 1)),
      dissolve = dissolve(r, sample(c("water", "oil", "mercury"), 1), sample(10:300, 1)),
      heat = heat(r, sample(20:260, 1), sample(1:40, 1)),
      pressurize = pressurize(r, round(stats::runif(1, 1, 2.5), 1)),
      distill = distill(r, sample(c("distillate", "residue"), 1), sample(60:260, 1)),
      galvanize = galvanize(r, round(stats::runif(1, 1, 12), 1), sample(1:30, 1)),
      quench = quench(r),
      rest = rest(r, sample(1:60, 1), sample(c(4, 18, 30), 1)),
      add = add(r, sample(ids, 1), round(stats::runif(1, 0.1, 10), 1)),
      decant = decant(r, sample(c("water", "oil", "mercury"), 1), sample(c("layer", "rest", "filtrate"), 1)),
      blend = blend(r, random_recipe(world, depth - 1))
    )
  }
  r
}

vessel_path <- function(recipe, world) {
  vessel <- new_vessel(world)
  path <- list(vessel)
  for (step in recipe$steps) {
    vessel <- apply_step(vessel, step, world)
    path <- c(path, list(vessel))
  }
  path
}

single_essence_vessel <- function(world, j, grams = 10, sealed = TRUE) {
  vessel <- new_vessel(world)
  vessel$free[j] <- grams
  vessel$liquids[["water"]] <- 100
  vessel$sealed <- sealed
  vessel
}
