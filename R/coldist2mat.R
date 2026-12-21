#' Convert coldist to distance matrix
#'
#' Converts a [coldist()] output into a distance matrix where samples
#' are rows and columns.
#'
#' @param coldistres (required) the output from a [coldist()] call.
#'
#' @return A list containing one or two matrices, for dS and dL, depending
#' if the original object had dS and dL columns
#'
#' @examples
#' data(flowers)
#' vis.flowers <- vismodel(flowers, achromatic = "l")
#' cd.flowers <- coldist(vis.flowers, achromatic = TRUE)
#' coldist2mat(cd.flowers)[["dS"]]
#' coldist2mat(cd.flowers)[["dL"]]
#' @author Rafael Maia \email{rm72@@zips.uakron.edu}
#'
#' @export
#'
#' @keywords internal
#'
#' @references Maia, R., White, T. E., (2018) Comparing colors using visual models.
#'  Behavioral Ecology, ary017 \doi{10.1093/beheco/ary017}

coldist2mat <- function(coldistres) {
  uniquepatches <- unique(c(coldistres[[1]], coldistres[[2]]))
  rows <- match(coldistres[[1]], uniquepatches)
  cols <- match(coldistres[[2]], uniquepatches)

  as_matrix <- function(column) {
    out <- matrix(NA_real_,
      nrow = length(uniquepatches), ncol = length(uniquepatches),
      dimnames = list(uniquepatches, uniquepatches)
    )
    out[cbind(rows, cols)] <- coldistres[[column]]
    out[cbind(cols, rows)] <- coldistres[[column]]
    diag(out) <- 0
    out
  }

  res <- list(dS = as_matrix("dS"))

  if ("dL" %in% colnames(coldistres)) {
    res$dL <- as_matrix("dL")
    res$dL[is.na(res$dL)] <- 0
  }

  res
}
