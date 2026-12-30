#' The pool of essences
#'
#' The twelve essences that the Guild counts, with the constants from which
#' every world is made:
#'
#' - the boiling point: `Inf` for an essence that never boils;
#' - the decomposition point: above it, the essence breaks down into caput
#'   mortuum; `Inf` for an essence that never does;
#' - the heat of conjunction: how many degrees 100 ml of brew gain when one
#'   gram of the essence is made by the union of its two neighbours. It is
#'   negative when the union cools the brew;
#' - the density of the essence as a solid. That of filler is 1.5 g/ml, and
#'   that of caput mortuum 2;
#' - the affinity for each liquid (see [liquids()]), whether the essence is
#'   flammable, its pigment, and its acidity (see [canon_acidity()]).
#'
#' No world holds the twelve essences. Each world holds at least five of
#' them, in an order that differs from world to world: with fewer, the laws of
#' conjunction would contradict each other. The pigments, the densities and
#' the flammable essences are the same in every world. The boiling points, the
#' decomposition points, the heats of conjunction and the affinities differ a
#' little from world to world. The canonical world holds the first six
#' essences, in the order of the table, with exactly these constants.
#'
#' @returns A data frame with one row per pool essence: `essence` (pool id),
#'   `boils` and `decomposes` (degrees Celsius), `heat`, `density` (g/ml),
#'   `aff_water`, `aff_oil`, `aff_mercury`, `flammable`, `pigment`
#'   (hexadecimal colour), `acid` (moles of a weak acid per gram of the
#'   essence dissolved in water), `pka` (its dissociation constant, `NA` for
#'   an essence that is no acid) and `alkali` (moles of a strong alkali per
#'   gram dissolved). These last three columns are those of the canonical
#'   world, where Ferrum is the acid and Sal the alkali. In every world, one
#'   of the essences that the ingredients carry is an acid and another an
#'   alkali, and the others are neither. They differ from world to world.
#' @export
#' @examples
#' essence_pool()
essence_pool <- function() {
  data.frame(
    essence = c(
      "phlogiston", "vapor", "aether", "quintessence", "sal", "ferrum",
      "mercurius", "umbra", "fulgur", "gelum", "limus", "venenum"
    ),
    boils = c(160, 90, 110, 240, Inf, Inf, 210, 280, 120, 70, Inf, 190),
    decomposes = c(280, 200, 170, 150, Inf, Inf, 250, 300, 180, 110, Inf, 150),
    heat = c(8, 2, -4, 0, -2, 6, 3, -3, 10, -8, 0, 4),
    density = c(1.4, 0.5, 0.3, 1.3, 1.8, 7.8, 1.7, 1.6, 1.5, 1.2, 1.6, 1.4),
    aff_water = c(0.3, 0.8, 0.4, 0.7, 0.9, 0.1, 0.2, 0.3, 0.6, 0.7, 0.6, 0.5),
    aff_oil = c(0.9, 0.3, 0.6, 0.5, 0.1, 0.2, 0.4, 0.7, 0.2, 0.3, 0.4, 0.6),
    aff_mercury = c(0.2, 0.1, 0.7, 0.3, 0.3, 0.95, 0.9, 0.4, 0.6, 0.2, 0.1, 0.4),
    flammable = c(TRUE, rep(FALSE, 7), TRUE, rep(FALSE, 3)),
    pigment = c(
      "#D9541E", "#9AA0A6", "#5B5BD6", "#3F9142", "#C9C2A7", "#7A5230",
      "#B8BEC6", "#2B2440", "#E8C619", "#A9D8EE", "#6B6A2E", "#9CC93A"
    ),
    acid = c(0, 0, 0, 0, 0, 0.13, 0, 0, 0, 0, 0, 0),
    pka = c(NA, NA, NA, NA, NA, 4.75, NA, NA, NA, NA, NA, NA),
    alkali = c(0, 0, 0, 0, 0.01, 0, 0, 0, 0, 0, 0, 0)
  )
}

#' The three liquids
#'
#' Water, oil and mercury, the same in every world. They never mix: poured
#' together, they settle in layers, one for each liquid, with mercury at the
#' bottom, water in the middle and oil on top. The free essence of a vessel is
#' shared out between its layers, and an essence goes mostly to the liquids
#' for which it has a strong affinity: its share in a layer is proportional
#' to the volume of the layer times its affinity for the liquid. Current
#' flows only through the liquids that conduct it, and flammable essence
#' burns only in a liquid that lets it burn. The liquids hold no essence of
#' their own.
#'
#' @returns A data frame with one row per liquid: `liquid`, `density`
#'   (g/ml), `melts` and `boils` (degrees Celsius at 1 atm), `conducts`
#'   (whether current flows through it), `burns` (whether flammable essence
#'   burns in it) and `viscosity` (mPa s).
#' @export
#' @examples
#' liquids()
liquids <- function() {
  liq <- liquid_constants()
  data.frame(liquid = names(liq$density), lapply(liq, unname))
}

#' Constants of the liquids, as a list of named vectors
#'
#' The engine reads the liquids from here, which is much faster than
#' building the data frame of [liquids()].
#' @returns A list of `density`, `melts`, `boils`, `conducts`, `burns` and
#'   `viscosity`, each a vector named `water`, `oil`, `mercury`.
#' @noRd
liquid_constants <- function() {
  list(
    density = c(water = 1, oil = 0.9, mercury = 13.5),
    melts = c(water = 0, oil = -10, mercury = -39),
    boils = c(water = 100, oil = 300, mercury = 357),
    conducts = c(water = TRUE, oil = FALSE, mercury = TRUE),
    burns = c(water = FALSE, oil = TRUE, mercury = FALSE),
    viscosity = c(water = 1, oil = 80, mercury = 1.5)
  )
}

#' The smell and taste panels
#'
#' There are three panels of smells and three panels of tastes, and the assay
#' office of a world uses one of each. A smell panel has eight smells and a
#' taste panel four tastes, each named by a word, its descriptor, which
#' differs from one panel to another. A panelist compares a body with a
#' reference phial for each smell and each taste, and rates from 0 to 4 how
#' strongly the body has it.
#'
#' Each smell and each taste depends on some of the essences, which differ
#' from world to world: a descriptor describes the phial, and does not tell
#' which essences raise the rating. The residue (caput mortuum) raises one
#' smell of each panel, in every world. The columns of a record are named
#' `smell_<descriptor>` and `taste_<descriptor>`. The canonical world uses
#' the smell panel A and the taste panel C.
#'
#' @returns A data frame with one row per smell or taste: `panel` (`"A"`,
#'   `"B"` or `"C"`), `sense` (`"smell"` or `"taste"`), `descriptor` and
#'   `residue` (whether the residue raises it).
#' @export
#' @examples
#' p <- sense_panels()
#' p[p$panel == "A", c("sense", "descriptor")]
sense_panels <- function() {
  spec <- utils::read.csv(text = "
panel,sense,descriptor,residue
A,smell,smoky,FALSE
A,smell,metallic,FALSE
A,smell,briny,FALSE
A,smell,acrid,FALSE
A,smell,earthy,TRUE
A,smell,floral,FALSE
A,smell,ozone,FALSE
A,smell,sweet,FALSE
B,smell,burnt,FALSE
B,smell,ferrous,FALSE
B,smell,marine,FALSE
B,smell,sharp,FALSE
B,smell,musty,TRUE
B,smell,herbal,FALSE
B,smell,electric,FALSE
B,smell,honeyed,FALSE
C,smell,sulphurous,FALSE
C,smell,rusty,FALSE
C,smell,saline,FALSE
C,smell,mouldy,TRUE
C,smell,green,FALSE
C,smell,ethereal,FALSE
C,smell,crackling,FALSE
C,smell,resinous,FALSE
A,taste,bitter,FALSE
A,taste,salty,FALSE
A,taste,sweet,FALSE
A,taste,numbing,FALSE
B,taste,sour,FALSE
B,taste,savoury,FALSE
B,taste,mellow,FALSE
B,taste,cooling,FALSE
C,taste,astringent,FALSE
C,taste,mineral,FALSE
C,taste,syrupy,FALSE
C,taste,tingling,FALSE
", strip.white = TRUE, na.strings = "", colClasses = c(rep("character", 3), "logical"))
  spec
}

#' Distance between essences on a wheel of n essences
#'
#' Counted the shorter way round: 1 for neighbours, 2 for a consuming pair.
#' @param i,j Positions on the wheel (1 to n), recycled.
#' @param n Number of essences of the wheel.
#' @returns An integer vector.
#' @noRd
wheel_distance <- function(i, j, n) {
  d <- abs(i - j) %% n
  as.integer(pmin(d, n - d))
}

#' The consuming pairs of a wheel
#'
#' Essence j - 2 consumes essence j (modulo n): the two unite into essence
#' j - 1, between them (conjunction).
#' @param n Number of essences of the wheel.
#' @returns A two-column integer matrix: `consumer` and `consumed`, one row
#'   per consuming pair.
#' @noRd
consuming_pairs <- function(n) {
  j <- seq_len(n)
  cbind(consumer = wheel_index(j - 2L, n), consumed = j)
}

#' Positions modulo n, in 1..n
#' @param j Integer positions, possibly outside 1..n.
#' @param n Number of essences of the wheel.
#' @returns An integer vector in 1..n.
#' @noRd
wheel_index <- function(j, n) {
  as.integer((j - 1L) %% n + 1L)
}

#' Is a set of essences perilous on a wheel?
#' @param keys Positions on the wheel.
#' @param n Number of essences of the wheel.
#' @returns `TRUE` when two of the positions are a consuming pair.
#' @noRd
is_perilous <- function(keys, n) {
  k <- length(keys)
  for (i in seq_len(k - 1L)) {
    for (j in (i + 1L):k) {
      d <- abs(keys[i] - keys[j]) %% n
      if (min(d, n - d) == 2L) {
        return(TRUE)
      }
    }
  }
  FALSE
}
