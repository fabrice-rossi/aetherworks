#' The engine
#'
#' The engine is the set of functions that compute the laws, the operations
#' and the instruments, for every world of the course. These functions take a
#' world first, then what they act on, then the seed of the noise. You have
#' the numbers of the canonical world only, and the functions whose names start
#' with `canon_` call the engine on it for you. You need this page only to read
#' how a reading is computed, or to try the laws on a world that you make
#' yourself.
#'
#' - **Worlds**: [canonical_world()], [make_world()], [read_world()] and
#'   [write_world()].
#' - **Brews**: [brew()], [brew_path()], [plot_brew()] and [shelf_life()].
#' - **Instruments**: [as_body()], [assay()], [panel_ratings()], [acidity()],
#'   [loss_on_heating()], [aetheroscope()] and [examine()]. Their pages give the
#'   model of each reading in full.
#' - **Seeds**: [derive_seed()] and [with_rng()].
#' - **Records and answers as text**: [to_json()] and [from_json()].
#'
#' The pages of these functions are not in the index of the package.
#'
#' @name engine
#' @seealso [canon_brew()] and [canon_assay()], which brew in the canonical
#'   world and read its bodies.
#' @examples
#' w <- canonical_world()
#' brew(w, "ember_mica:19.2|pale_alum:4.8|G3|S:water:200|H80:20")
#' # the same reading at every call: the noise comes from the seed
#' acidity(w, "ember_mica", seed = derive_seed(strrep("0", 64), "example"))
NULL
