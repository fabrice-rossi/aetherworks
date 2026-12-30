#' Which version of the package is installed
#'
#' Two copies of the package may carry the same version number and still
#' differ. Each published copy also carries an identifier of the sources it was
#' made from. Give it when you report a problem: it says exactly which code
#' you are running.
#'
#' @returns A string of 40 hexadecimal characters; or `NA` for a copy that was
#'   not published, such as one installed from modified sources.
#' @export
#' @examples
#' source_id()
#' # what to copy in a report
#' cat("aetherworks", format(packageVersion("aetherworks")), source_id(), "\n")
source_id <- function() {
  id <- readLines(system.file("SOURCE", package = "aetherworks", mustWork = TRUE), n = 1, warn = FALSE)
  if (grepl("^[0-9a-f]{40}$", id)) id else NA_character_
}
