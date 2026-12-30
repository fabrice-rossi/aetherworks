#' Aetherworks
#'
#' Aetherworks is a simulated alchemy world, made for a course on unsupervised
#' learning. The package has four families of functions.
#'
#' - **Your own world**, on the course server: the functions in `aw_`. Connect
#'   with [aw_connect()], read the records of a week with [aw_data()], hand in
#'   an answer with [aw_submit()], ask for a reading of the aetheroscope with
#'   [aw_reading()] when an exercise gives you some, and see your attempts and
#'   the deadlines with [aw_purse()].
#' - **The canonical world**, on your computer: the functions in `canon_`. It is
#'   the world to practise on, where everything is open. [canon_data()] gives its
#'   records with their truth, [canon_ingredients()] and [canon_potions()] what
#'   it is made of, [canon_brew()] brews in it and [canon_assay()] reads its
#'   bodies.
#' - **Recipes**: [recipe()] and its operations, such as [add()] and [heat()].
#' - **What holds in every world**: [essence_pool()], [liquids()],
#'   [ingredient_kinds()], [districts()], [assay_traits()], [sense_panels()] and
#'   [expected_effects()]; and [guild_scores()], which applies the Guild's
#'   publication after week 1 to any record.
#'
#' One set of functions, the [engine], computes the laws and the instruments
#' of every world. [source_id()] identifies the version of the package that is
#' installed: give it when you report a problem.
#'
#' @keywords internal
#' @importFrom rlang .data
#' @importFrom Rcpp sourceCpp
#' @useDynLib aetherworks, .registration = TRUE
"_PACKAGE"
