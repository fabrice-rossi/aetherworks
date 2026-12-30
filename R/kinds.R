#' The kinds of ingredient
#'
#' The kind of an ingredient is the broad sort of matter it is, such as a
#' mineral or a plant. There are eight kinds. Not every kind grows in every
#' world. Each kind that does comes in a few types, each with a name of its
#' own in the trade, and each type grows in every district (see
#' [districts()]).
#'
#' Most kinds have both solid and liquid ingredients. The table gives the
#' liquids that the liquid ingredients of a kind contain: water in the brines
#' and mercury in the quicksilver ores for the minerals, water in the saps and
#' oil in the seed oils for the plants, and so on. It does not say which
#' essences the ingredients of a kind hold: this has to be found with the
#' instruments.
#'
#' @returns A data frame with one row per kind: `kind` (its id) and
#'   `liquids` (a list column of the liquids of its liquid ingredients,
#'   among `water`, `oil` and `mercury`; empty for a kind whose ingredients
#'   are all solid).
#' @seealso [districts()] for the districts ingredients come from.
#' @export
#' @examples
#' ingredient_kinds()
#' # the kinds whose ingredients may be oils
#' k <- ingredient_kinds()
#' k$kind[vapply(k$liquids, function(l) "oil" %in% l, TRUE)]
ingredient_kinds <- function() {
  k <- data.frame(kind = c(
    "mineral", "botanical", "animal", "metallic", "aetheric", "abyssal", "fungal", "meteoric"
  ))
  k$liquids <- list(
    c("water", "mercury"), c("water", "oil"), c("water", "oil"), "mercury",
    "water", c("water", "oil"), "water", character()
  )
  k
}

#' The districts
#'
#' Every world is divided into the same eight districts. Most have one city
#' that matters in trade, the Salt Coast has two and the Fens none. The label
#' of an ingredient gives the district where it was harvested or mined. The
#' name of a district often hints at one or two essences of its ground.
#'
#' Alchemists have long held that a place leaves its mark on what grows
#' there. The Guild calls this the regional effect, but it has not established
#' that it exists: its comparisons of the districts gave no clear difference.
#'
#' @returns A data frame with one row per district: `district` (its id) and
#'   `cities` (a list column of the ids of its cities, possibly empty).
#' @seealso [ingredient_kinds()] for the kinds of ingredient.
#' @export
#' @examples
#' districts()
#' # the districts with a city
#' d <- districts()
#' d$district[lengths(d$cities) > 0]
districts <- function() {
  d <- data.frame(district = c(
    "ashen_moors", "salt_coast", "fens", "greenwood", "gloaming_deep", "storm_heights", "high_peaks", "iron_hills"
  ))
  d$cities <- list(
    "cindermoor", c("saltmarch", "brassport"), character(), "quillstead", "gloamhaven", "vaporreach",
    "aethelby", "ironwell"
  )
  d
}
