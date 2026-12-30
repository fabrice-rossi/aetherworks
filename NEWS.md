# aetherworks (development version)

First version of the package.

## The canonical world

* The functions whose names start with `canon_` act on the canonical world, on
  your computer: they take no world and no seed. `canon_essences()`,
  `canon_ingredients()`, `canon_potions()` and `canon_signatures()` give what
  it is made of: six essences, the light that they absorb, 24 ingredients, one
  of each type, and fifteen potions with a recipe for each. Its Codex does not
  know four of these potions.
* `canon_brew()` brews a recipe, `canon_steps()` gives what the vessel holds
  after each step, `canon_plot()` draws the brew through time, and
  `canon_shelf_life()` tells how many days it keeps. `canon_contents()` gives
  the five parts of any body.
* `canon_assay()`, `canon_acidity()`, `canon_loss_on_heating()`,
  `canon_examine()` and `canon_aetheroscope()` read its ingredients and its
  brews. Every reading is noisy and differs from one call to the next.
  `set.seed()` gives the same one again, and `noise = FALSE` gives the reading
  without its noise.
* `canon_data()` gives its records of each week, with their truth: the cabinet
  (`"week1"`), the heating series (`"week2"`), the purchase (`"week3"`), the
  potions sent by the Guild's members, with the Codex (`"week4"`), and the
  inspections of the customs, with the prices of the Exchange (`"week5"`). It
  also gives the Guild's publications after week 1 (`"week1_publication"`) and
  after week 2 (`"week2_publication"`).

## Your own world, on the course server

* `aw_connect()` stores the server's address and the student's token,
  `aw_data()` reads the records of the student's own world, `aw_submit()`
  scores an answer and `aw_purse()` gives the attempts left, the scores and
  the deadlines. `aw_reading()` asks for readings of the aetheroscope, for the
  records that allow a few of them. These functions need the httr2 package.

## What holds in every world

* The pool of twelve essences (`essence_pool()`), the three liquids
  (`liquids()`), the kinds of ingredient (`ingredient_kinds()`) and the
  districts (`districts()`).
* The 43 traits of an assay (`assay_traits()`), the panels of smells and
  tastes (`sense_panels()`), and how much each essence raises or lowers the
  readings that follow a law (`expected_effects()`).
* Recipes: `recipe()` and its operations, `add()`, `grind()`, `dissolve()`,
  `heat()`, `pressurize()`, `seal()`, `distill()`, `galvanize()`,
  `quench()`, `decant()`, `blend()` and `rest()`. The signature of a recipe
  writes it on one line (`recipe_signature()`, `parse_signature()`).
* `guild_scores()` applies the Guild's publication after week 1 to any record
  with the readings of the cabinet.
* `source_id()` identifies the version of the package that is installed.

## The engine

* One set of functions, the engine, computes every world: `?engine` lists
  them, and they take a world first. `brew()` brews a recipe by the laws of a
  world: generation, conjunction, decomposition and evaporation in the layers
  of the three liquids, with the accidents of the vessel (explosion, runaway,
  boil-over, ignition). The kinetics are integrated in compiled code, and
  nothing in them is random: a brew gives the same result on every run.
  `brew_path()` follows a brew through time, `plot_brew()` draws it, and
  `shelf_life()` tells how many days it keeps.
* The instruments `assay()`, `panel_ratings()`, `acidity()`,
  `loss_on_heating()`, `aetheroscope()` and `examine()` read any body
  (`as_body()`) and take their noise from a seed (`derive_seed()`,
  `with_rng()`).
* `make_world()`, `write_world()` and `read_world()` make a world and keep it
  in a file. `to_json()` and `from_json()` encode records and answers as JSON
  that keeps the types of vectors, the levels of factors and the row and
  column names of matrices and data frames.
