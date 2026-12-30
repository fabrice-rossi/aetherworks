#' The traits of an assay sheet
#'
#' An assay sheet reports 43 traits of a body: three of its state and 40 of
#' its dry matter. A trait is continuous, ordinal (a rating from 0 to 4),
#' binary or categorical. The list is the same in every world except for the
#' smells and tastes, which are those of the world's panels (see
#' [sense_panels()]).
#'
#' Some traits follow a property of the essences that [essence_pool()] gives,
#' and they do so in every world. The column `follows` names this property,
#' and [expected_effects()] tells which essences raise or lower these traits.
#'
#' - The **colour** follows the pigments: each essence tints the powder with
#'   its pigment.
#' - The **density** follows the densities: a dense essence makes the body
#'   denser.
#' - The **solubility** in a liquid follows the affinities for this liquid: a
#'   strong affinity raises it, a weak one lowers it.
#' - The **flammability** is raised by the flammable essences only.
#' - The **aroma persistence** follows the boiling points: the essences that
#'   boil raise it, most of all those that boil at a low temperature.
#'
#' The other traits also depend on the essences, but in a way that each world
#' has of its own. Each smell and each taste depends on some of the essences,
#' by the law of Fechner: above a threshold, multiplying the content of these
#' essences by the same factor always adds the same number of points. Free and
#' bound essence count alike.
#'
#' The column `kind` sorts the traits in three groups:
#'
#' - `"state"`: from the composition, by law. The texture is `"liquid"`
#'   exactly when the volume of the body's liquids exceeds the volume of its
#'   solids. `liquid` names the liquid of largest volume (or `"none"`), and
#'   `liquid_share` gives the grams of liquids per gram of body. The texture
#'   of a solid is one of the five other levels, and depends on its essences.
#' - `"law"`: from the composition, by law, for the colour and the density of
#'   the dry matter. The colour is that of the light that the dry matter, a
#'   powder, sends back: it depends on the pigments of its essences and of its
#'   residue (see [assay()]). The density is the mass divided by the volume,
#'   from the density of each essence, of the filler and of the residue.
#' - `"map"`: every other trait of the dry matter. A continuous one stays
#'   between `lo` and `hi`, a smell or a taste is a rating from 0 to 4, and a
#'   flag is `TRUE` or `FALSE`.
#'
#' @param smell,taste The world's smell and taste panels, `"A"`, `"B"` or
#'   `"C"`.
#' @returns A data frame with one row per trait: `trait` (column name on the
#'   assay sheet), `group`, `type` (`"continuous"`, `"ordinal"`, `"binary"`
#'   or `"categorical"`), `kind` (`"state"`, `"law"` or `"map"`), `lo` and
#'   `hi` (range of a continuous trait), `levels` (a list column: the levels
#'   of a categorical trait) and `follows` (the property of the pool table
#'   that the trait follows by a public law: `"pigment"`, `"density"`,
#'   `"affinity"`, `"flammable"` or `"boils"`; `NA` for the other traits).
#' @export
#' @examples
#' tr <- assay_traits()
#' table(tr$type, tr$kind)
#' tr[tr$trait == "density", ]
#' assay_traits(smell = "C")$trait[grepl("^smell", assay_traits(smell = "C")$trait)]
assay_traits <- function(smell = "A", taste = "A") {
  panels <- sense_panels()
  check_panel <- function(p, sense) {
    if (!is.character(p) || length(p) != 1 || !p %in% panels$panel) {
      stop(sprintf("`%s` must be a panel: \"A\", \"B\" or \"C\".", sense), call. = FALSE)
    }
  }
  check_panel(smell, "smell")
  check_panel(taste, "taste")
  spec <- utils::read.csv(text = "
trait,group,type,kind,lo,hi,follows
texture,state,categorical,state,,,
liquid,state,categorical,state,,,
liquid_share,state,continuous,state,0,1,
colour_r,colour,continuous,law,0,1,pigment
colour_g,colour,continuous,law,0,1,pigment
colour_b,colour,continuous,law,0,1,pigment
density,physical,continuous,law,0.3,9,density
hardness,physical,continuous,map,1,10,
conductivity,physical,continuous,map,0,100,
melting_point,physical,continuous,map,30,1600,
viscosity_molten,physical,continuous,map,1,100,
porosity,physical,continuous,map,0,1,
lustre,physical,continuous,map,0,1,
sol_water,solubility,continuous,map,0,1,affinity
sol_oil,solubility,continuous,map,0,1,affinity
sol_mercury,solubility,continuous,map,0,1,affinity
SMELL
TASTE
magnetic,flags,binary,map,,,
luminescent,flags,binary,map,,,
hygroscopic,flags,binary,map,,,
effervescent,flags,binary,map,,,
warm_to_touch,flags,binary,map,,,
cold_to_touch,flags,binary,map,,,
corrosive,flags,binary,map,,,
sings_when_struck,flags,binary,map,,,
flammability,handling,continuous,map,0,1,flammable
tarnish_rate,handling,continuous,map,0,10,
shelf_life_days,handling,continuous,map,5,1000,
grind_resistance,handling,continuous,map,0,1,
weight_per_unit,misc,continuous,map,1,500,
aroma_persistence,misc,continuous,map,0,48,boils
stains,misc,binary,map,,,
", strip.white = TRUE, na.strings = "", colClasses = c(rep("character", 4), "numeric", "numeric", "character"))
  senses <- function(sense, panel) {
    p <- panels[panels$sense == sense & panels$panel == panel, ]
    data.frame(
      trait = paste0(sense, "_", p$descriptor), group = sense, type = "ordinal", kind = "map",
      lo = NA_real_, hi = NA_real_, follows = NA_character_
    )
  }
  at <- function(row) which(spec$trait == row)
  spec <- rbind(
    spec[seq_len(at("SMELL") - 1), ], senses("smell", smell), senses("taste", taste),
    spec[(at("TASTE") + 1):nrow(spec), ]
  )
  rownames(spec) <- NULL
  spec$levels <- lapply(spec$trait, function(t) {
    switch(t,
      texture = c(texture_solids(), "liquid"),
      liquid = c("none", names(liquid_constants()$density)),
      character()
    )
  })
  spec[c("trait", "group", "type", "kind", "lo", "hi", "follows", "levels")]
}

#' The expected effect of each essence on the readings that follow a law
#'
#' Some readings follow a property of the essences by a law that is the same
#' in every world (see [assay_traits()], column `follows`). This table tells,
#' for each of the twelve essences, whether a gram of it raises or lowers each
#' of these readings, and roughly by how much. It is computed from
#' [essence_pool()] and the laws alone. It therefore holds in every world,
#' except that the boiling points and the affinities of a world differ a
#' little from those of the pool.
#'
#' These readings can give a name to a factor of the assay: a factor whose
#' loadings on them look like a row of this table likely stands for the
#' essence of this row.
#'
#' - `colour_r`, `colour_g`, `colour_b`: minus the Kubelka-Munk absorption
#'   of the essence's pigment in each channel, `(1 - p)^2 / (2 p)` for the
#'   channel p of the pigment (see [assay()]). A gram darkens most the
#'   channels its pigment absorbs.
#' - `density`: 1 / 1.5 - 1 / density, the volume that the dry matter loses
#'   when a gram of the essence replaces a gram of filler (1.5 g/ml). A dense
#'   essence raises the density.
#' - `sol_water`, `sol_oil`, `sol_mercury`: the essence's affinity for the
#'   liquid, minus 0.5.
#' - `flammability`: 1 for a flammable essence, 0 otherwise.
#' - `aroma_persistence`: (300 - boils) / (300 - 70) for an essence that
#'   boils below 300 degrees, 0 otherwise. The lower an essence boils, the
#'   longer a body smells of it.
#' - `loss_<celsius>`: the share of a gram of the free essence that
#'   evaporates from an open dish in an hour at that temperature (see
#'   [canon_loss_on_heating()]).
#'
#' By default each column is then divided by its largest absolute value, so
#' that the largest effect on each reading is 1: compare essences within a
#' column, not across columns. The table leaves out the other traits, the
#' smells and the tastes, since the way they depend on the essences differs
#' from world to world. It also leaves out the pH, since the acid and the
#' alkali differ from world to world (see [essence_pool()]).
#'
#' @param celsius The temperatures of the losses on heating.
#' @param scaled Whether to divide each column by its largest absolute
#'   value; `FALSE` keeps the units above.
#' @returns A data frame with one row per essence of the pool, in the order
#'   of [essence_pool()]: `essence`, then one column per reading.
#' @export
#' @examples
#' fx <- expected_effects()
#' fx[, c("essence", "colour_r", "flammability", "density", "loss_80")]
#' # which essences an oily, flammable factor could stand for
#' fx$essence[fx$flammability > 0 & fx$sol_oil > 0]
expected_effects <- function(celsius = c(80, 150), scaled = TRUE) {
  if (!is.numeric(celsius) || length(celsius) < 1 || any(!is.finite(celsius))) {
    stop("`celsius` must be finite numbers.", call. = FALSE)
  }
  pool <- essence_pool()
  gl <- default_globals()
  absorb <- t(vapply(pool$pigment, remission_absorption, numeric(3), USE.NAMES = FALSE))
  boils <- pool$boils
  volatile <- is.finite(boils) & boils < 300
  fx <- data.frame(
    colour_r = -absorb[, 1], colour_g = -absorb[, 2], colour_b = -absorb[, 3],
    density = 1 / gl$density_filler - 1 / pool$density,
    sol_water = pool$aff_water - 0.5, sol_oil = pool$aff_oil - 0.5, sol_mercury = pool$aff_mercury - 0.5,
    flammability = as.numeric(pool$flammable),
    aroma_persistence = ifelse(volatile, (300 - boils) / (300 - min(boils)), 0)
  )
  for (cel in celsius) {
    rate <- ifelse(is.finite(boils), gl$k_evap / (1 + exp((boils - cel) / gl$evap_width)), 0)
    fx[[paste0("loss_", format(cel))]] <- 1 - exp(-60 * rate)
  }
  if (scaled) {
    fx[] <- lapply(fx, function(x) if (max(abs(x)) > 0) x / max(abs(x)) else x)
  }
  cbind(essence = pool$essence, fx)
}

#' The textures of a solid body
#' @returns The levels of the texture a solid body can show.
#' @noRd
texture_solids <- function() {
  c("powder", "crystal", "fibrous", "waxy", "metallic")
}

#' The traits of a world
#' @param world A world.
#' @returns [assay_traits()] for the world's panels.
#' @noRd
world_traits <- function(world) {
  assay_traits(world$panels[["smell"]], world$panels[["taste"]])
}

#' The latent rows of a trait model for a list of traits
#'
#' One row per trait read from the trait map, five for the texture (one per
#' solid level).
#' @param spec Traits, as [assay_traits()] gives them.
#' @returns A data frame of `trait` and `level` (`NA` but for the texture).
#' @noRd
trait_model_rows <- function(spec) {
  map <- spec$kind == "map" | spec$trait == "texture"
  do.call(rbind, lapply(which(map), function(t) {
    lev <- if (spec$trait[t] == "texture") texture_solids() else NA_character_
    data.frame(trait = spec$trait[t], level = lev)
  }))
}
