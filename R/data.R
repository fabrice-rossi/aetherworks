#' The records of the canonical world
#'
#' Each week of the course examines records of a student's world: the cabinet
#' of dried ingredients (week 1), the heating series (week 2), the purchase
#' (week 3), the potions sent by the members of the Guild (week 4) and the
#' inspections of the customs (week 5). `canon_data()` gives the same records
#' for the canonical world, with their truth, for practice: try a method
#' here, where the answer is known, before you use it on your own world.
#' [aw_data()] gives the records of your own world, with the same columns and
#' types, and without their truth.
#'
#' All these records come with the package and need no connection. They show
#' how the records of a week are made, not what yours hold: the canonical
#' world has its own essences, its own ingredients and its own numbers.
#'
#' The `id` of a record designates one of its rows and no other. The ids of
#' one record have no meaning in another.
#'
#' - `"week1"`: the cabinet, the dried ingredients that your great-aunt
#'   gathered in every district, one row per ingredient. Its columns: `id`;
#'   the label, that is `name`, the name that the trade gives to its type,
#'   and `district`, where it was harvested (see [districts()]); the traits
#'   of the dry matter of [assay_traits()] for the canonical world's panels,
#'   without the three of the state; `ph`, read by [canon_acidity()]; `loss_80`
#'   and `loss_150`, the losses on heating at 80 and 150 degrees of
#'   [canon_loss_on_heating()]. Its truth: `a`, the essence content of each
#'   ingredient (grams per gram of dry matter, one column per essence the
#'   ingredients carry), `beta`, the share of its essence that is bound,
#'   `family`, the family it belongs to among the ingredients of its type
#'   (a number, which no label gives), and `loadings`, how strongly each
#'   essence that the ingredients carry raises or lowers each trait in the
#'   canonical world.
#' - `"week1_publication"`: the Guild's publication after week 1, a list.
#'   `essences`: the essences the ingredients carry, in alphabetical order.
#'   `acid` and `alkali`: which of them are the world's acid and alkali.
#'   `readings`: for each reading of the cabinet that varies, its mean and
#'   standard deviation over the Guild's archive (`mean`, `sd`), its
#'   `uniqueness` and its loadings on the factors of the Guild's analysis, one
#'   per essence and one, `binding`, for the share of the essence that is
#'   bound. `coefficients`: the coefficients of the Guild's factor scores,
#'   which [guild_scores()] applies to any record with the same readings.
#'   `scores`: the Guild's scores of the cabinet. Its truth is the cabinet's.
#' - `"week2"`: your great-aunt's heating experiments, a list of three data
#'   frames. `series`: one row per reading (`series`, the number of the brew;
#'   `recipe`, the signature of the steps before heating; `minute`, the time
#'   since the start of the heating; `celsius`; then `ch001` to `ch200`, the
#'   channels of the aetheroscope, see [canon_aetheroscope()]). `residue`: one
#'   reading of pure residue, the caput mortuum that a long heating leaves
#'   (`ch001` to `ch200`, one row): it absorbs light in the same way in the
#'   brews of the series. `ingredients`: the sheet of each ingredient that the
#'   recipes use, read like the cabinet (`id`, `name`, `district`, then the
#'   readings of `"week1"`), to which [guild_scores()] applies. The `id` is
#'   the one that the recipes use, and that of a catalyst, an ingredient that
#'   opens a nearly closed gate, starts with `catalyst_`. Its truth: `free`
#'   and `residue`, the concentrations of each reading (g per 100 ml), `phase`
#'   and `radius`, its place around the wheel (an angle in radians, 0 at the
#'   first essence of `wheel`, and a distance from the centre between 0 and
#'   1), `wheel`, the essences in wheel order, `elusive`, the essences that no
#'   ingredient carries, `residue_reading`, the concentration of the residue
#'   reading (g per 100 ml), and `stock`: `a` and `beta`, the essence content
#'   of the dry matter and the bound share of each ingredient of the sheets,
#'   and `rich`, for each essence carried, the ingredients richest in it, with
#'   which the series of a single ingredient are made.
#' - `"week2_publication"`: the Guild's publication after week 2, a list.
#'   `wheel`: the essences of the world in the order of its wheel. Heat
#'   changes each essence into the next one, and the last into the first.
#'   `elusive`: those that no ingredient carries. `angles`: the Guild's
#'   estimate of the place of each reading of `"week2"` around the wheel, one
#'   row per reading in the same order, with `series`, `minute` and `angle`,
#'   in radians, 0 at the first essence of `wheel` and growing in its order.
#'   Its truth: `wheel`, `elusive`, `phase` and `radius`, those of the heating
#'   experiments.
#' - `"week3"`: the purchase, three collections of ingredients, each of one
#'   type and harvested in several districts, a list of two data frames.
#'   `ingredients`: one row per ingredient (`collection`, the name of its
#'   type; `set`, `"collection"` for the 300 ingredients of a collection
#'   and `"new"` for the 20 that came later; `id`; `district`; then the
#'   readings of `"week1"` without the smells and the tastes). `panel`: one
#'   row per ingredient and panelist (`id`, `panelist`, then the rating 0
#'   to 4 of each smell and taste). The
#'   smells and tastes of an ingredient's sheet are the means of its
#'   ratings: once they are joined to its other readings, the sheet has the
#'   columns of `"week1"` and [guild_scores()] applies to it. Its truth:
#'   `ingredients`, the label of each ingredient (`id`, `collection`,
#'   `set`, `district`) with `family`, the family it belongs to in its
#'   collection (a number, which no label gives); `a`, its essence
#'   content; and `beta`, the share of its essence that is bound.
#' - `"week4"`: the potions that the members of the Guild sent, 3,000
#'   numbered bottles, with the Codex of the Guild, a list of two data
#'   frames. `bottles`: one row per bottle in no order, with `id`, the
#'   number of the bottle, then the readings of [canon_examine()] without
#'   the aetheroscope: `colour_r`, `colour_g`, `colour_b`, `viscosity`, the
#'   smells (`smell_<descriptor>`, the means of four panelists) and the
#'   effects (`effect_01` to `effect_15`). A brew that was not liquid was
#'   dissolved in 100 ml of water first. At least 150 bottles hold each
#'   potion, and the others hold sludge. `codex`: the potions that the Guild
#'   knows, one row each. Two authors describe each potion. The old masters
#'   give its `name` and its key essences, `key_1`, `key_2` and `key_3`,
#'   beginning with the one that must weigh most (the third is `NA` for a
#'   potion of two); the Guild copies them without vouching for them. The
#'   Guild gives what it has tried: `effect`; `nature`, `"stable"` or
#'   `"perilous"`; and `class`, `"common"`, `"crafted"` or `"compound"`. Its
#'   truth: `brews`, one row per bottle, with its `id`, `potion`, the potion
#'   that the bottle held when it was brewed, or `"sludge"`, `borderline`,
#'   whether the brew was so close to the limit between potion and sludge
#'   that no reading could settle it, and `days`, the days it spent on the
#'   road; and `potions`, one row per potion sent, with `potion`, `hidden`,
#'   whether the Codex does not know it, and `bottles`, the number of its
#'   bottles.
#' - `"week5"`: the customs, a list of two data frames. `customs` holds 1,500
#'   inspected consignments, one row each: `id`; the declaration, that is
#'   `good` (a type of ingredient from a district), `name` (that of its type),
#'   `district`, `city`, `week` (1 to 104) and `price`, in crowns per 100 g;
#'   then the readings of the cabinet of week 1, on a sample of the crate.
#'   `ledgers` holds the prices that the Exchange posted for these goods, one
#'   row per good, city and week, in crowns per 100 g. Its truth: `crates`,
#'   one row per consignment, with its `id`, `kind`, `"genuine"` or the kind
#'   of its fraud (`"cut"`, `"swapped"` or `"mispriced"`), `operation`, what
#'   was done (`"filler"` or `"ash"` added, a `"blend"` with a look-alike or
#'   the `"whole"` crate replaced, a price too `"low"` or too `"high"`),
#'   `size`, the share added or replaced, or the factor of the price, and
#'   `look_alike`, the good that replaces a part or the whole of a swapped
#'   crate; and `goods`, one row per good of the record, with `good`, the
#'   `name` of its type, `type` (the id of this type), its `kind`, its
#'   `district` and `look_alike`, the cheaper good that could replace it (`NA`
#'   without one).
#'
#' @param name The record: `"week1"`, `"week1_publication"`, `"week2"`,
#'   `"week2_publication"`, `"week3"`, `"week4"` or `"week5"`. The homework and
#'   its epilogue have no canonical version.
#' @param truth Whether to return the truth with the data.
#' @returns The data (a data frame for `"week1"`, a list for the other
#'   records), or, with `truth = TRUE`, a list with `data` and `truth`.
#' @seealso [canon_ingredients()] and [canon_potions()] for the canonical world
#'   itself, [aw_data()] for your own world.
#' @export
#' @examples
#' cabinet <- canon_data("week1")
#' dim(cabinet)
#' practice <- canon_data("week1", truth = TRUE)
#' colnames(practice$truth$a)
#' # the heating series, with the sheets of their ingredients
#' heating <- canon_data("week2")
#' sapply(heating, dim)
#' # the wheel of the canonical world
#' canon_data("week2_publication")$wheel
#' # the purchase, with the ratings of the panel in a table of their own
#' purchase <- canon_data("week3")
#' table(purchase$ingredients$collection, purchase$ingredients$set)
#' # the potions of the members, bottle by bottle, and those that the Guild knows
#' dim(canon_data("week4")$bottles)
#' canon_data("week4")$codex
#' # the customs, with the prices posted on the Exchange
#' sapply(canon_data("week5"), dim)
canon_data <- function(name, truth = FALSE) {
  name <- check_name(name, "name")
  path <- system.file("extdata", "canonical", paste0(name, ".rds"), package = "aetherworks")
  if (!nzchar(path)) {
    stop(sprintf("No record `%s` in the canonical world.", name), call. = FALSE)
  }
  rec <- readRDS(path)
  if (truth) rec else rec$data
}

#' The records of your own world
#'
#' Reads a record of your own world on the course server. Connect first with
#' [aw_connect()]. The record of a week can be read once its week has opened,
#' and the Guild's publication on a week (`"week1_publication"`,
#' `"week2_publication"`) after the deadline of that week. The record is the
#' same at every call.
#'
#' The records of the weeks have the columns and the types of the canonical
#' ones, which [canon_data()] describes. Their truth is for you to find. The
#' briefs of the homework and of its epilogue describe the records of these two.
#'
#' @param name The record: `"week1"` to `"week5"`, `"week1_publication"`,
#'   `"week2_publication"`, `"homework"` or `"epilogue"`.
#' @returns The data: a data frame for `"week1"`, a list for the other records.
#' @seealso [aw_connect()], [aw_submit()], [aw_purse()]; [canon_data()] for the
#'   records of the canonical world.
#' @export
#' @examples
#' # the records come from the course server: connect first (see aw_connect())
#' \dontrun{
#' cabinet <- aw_data("week1")
#' }
#' # without a connection, it says how to connect
#' old <- options(aetherworks.url = NULL, aetherworks.token = NULL)
#' if (!nzchar(Sys.getenv("AETHERWORKS_TOKEN"))) try(aw_data("week1"))
#' options(old)
aw_data <- function(name) {
  name <- check_name(name, "name")
  from_json(server_request(paste0("dataset/", name), query = list(format = "json"), parse = FALSE))
}
