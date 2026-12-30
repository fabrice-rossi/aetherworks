#' The Guild's essence scores of a record
#'
#' After week 1, the Guild's publication (`aw_data("week1_publication")`, or
#' `canon_data("week1_publication")` for the canonical world) gives the
#' result of its own factor analysis of a large archive of the world's
#' ingredients, read like the cabinet. It gives the mean and the standard
#' deviation of each reading over the archive, and the coefficients of the
#' Guild's factor scores: one factor per essence that the ingredients carry,
#' and one, `binding`, for the share of the essence that is bound.
#' `guild_scores()` applies them to any record that has the same readings:
#' each reading is standardised with the archive's mean and standard
#' deviation, then the standardised readings are combined with the
#' coefficients.
#'
#' A factor follows the log of the content of its essence, up to a centre and
#' a scale. The scores therefore tell which ingredients hold more of an
#' essence than others, not how many grams they hold.
#'
#' The coefficients come from sheets rated by one panelist. In a record whose
#' smells and tastes are the mean ratings of several panelists, these readings
#' have less noise: the coefficients still apply, but they are not the best
#' ones for it.
#'
#' @param data A record with every reading of the publication (one row per
#'   ingredient); its `id` column, if any, is kept.
#' @param publication The Guild's publication after week 1: a list with
#'   `readings` (a data frame of `reading`, `mean` and `sd`) and
#'   `coefficients` (a data frame of `reading`, then one column per factor).
#' @returns A data frame: `id` when `data` has one, then one column of
#'   scores per factor of the publication.
#' @export
#' @examples
#' publication <- canon_data("week1_publication")
#' publication$essences
#' scores <- guild_scores(canon_data("week1"), publication)
#' head(scores)
#' # each score is correlated with the log content of its essence
#' truth <- canon_data("week1", truth = TRUE)$truth
#' diag(cor(scores[publication$essences], log(truth$a[, publication$essences])))
guild_scores <- function(data, publication) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame of readings.", call. = FALSE)
  }
  r <- publication$readings
  w <- publication$coefficients
  if (!is.data.frame(r) || !all(c("reading", "mean", "sd") %in% names(r)) || !is.data.frame(w) ||
    !identical(w$reading, r$reading)) {
    stop("`publication` must be the Guild's publication after week 1.", call. = FALSE)
  }
  missing <- setdiff(r$reading, names(data))
  if (length(missing)) {
    stop(sprintf("`data` lacks readings of the publication: %s.", paste(missing, collapse = ", ")), call. = FALSE)
  }
  x <- vapply(r$reading, function(v) as.numeric(data[[v]]), numeric(nrow(data)))
  x <- matrix(x, nrow(data))
  z <- sweep(sweep(x, 2, r$mean), 2, r$sd, "/")
  scores <- z %*% as.matrix(w[setdiff(names(w), "reading")])
  out <- as.data.frame(scores)
  names(out) <- setdiff(names(w), "reading")
  if ("id" %in% names(data)) out <- cbind(id = data$id, out)
  rownames(out) <- NULL
  out
}
