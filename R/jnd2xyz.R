#' Convert JND distances into perceptually-corrected Cartesian coordinates
#'
#' Converts a [coldist()] output into Cartesian coordinates that are
#' perceptually-corrected (i.e. noise-weighted Euclidean distances).
#' Chromatic coordinates for di-, tri-, and tetrachromatic models are calculated
#' with [stats::cmdscale()]. If the distances are not Euclidean, this gives the
#' best-fitting lower-dimensional approximation rather than an exact embedding.
#'
#' @param coldistres (required) the output from a [coldist()] call.
#' @param center logical indicating if the data should be centered on its centroid
#' (defaults to `TRUE`).
#' @param rotate logical indicating if the data should be rotated (defaults to `TRUE`).
#' @param rotcenter should the vectors for rotation be centered in the achromatic
#' center ("achro") or the data centroid ("mean", the default)?
#' @param ref1 the cone to be used as a the first reference. May be `NULL`
#' (for no first rotation in the 3-dimensional case) or must match name
#' in the original data that was used for [coldist()]. Defaults to 'l'.
# " (only used if data has 2 or 3 dimensions)
#' @param ref2 the cone to be used as a the second reference. May be `NULL`
#' (for no first rotation in the 3-dimensional case) or must match name
#' in the original data that was used for [coldist()]. Defaults to 'u'.
#' (only used if data has 3 dimensions).
#' @param axis1 A vector of length number of cones minus 1 composed of 0's and
#' 1's, with 1's representing the axes (x, y, z) to rotate around. Defaults to
#' c(1, 1, 0) in 3 dimensions, such that the rotation aligns with the xy plane,
#' and c(1, 0) in 2 dimentions, such that the rotation is centered on the x
#' axis. Ignored if `ref1` is `NULL` (in 3-dimensional case only). Ignored for
#' dichromats.
#' @param axis2 A vector of length number of cones minus 1 composed of 0's and
#' 1's, with 1's representing the axes (x, y, z) to rotate around. Defaults to
#' c(0, 0, 1) in 3 dimensions, such that the rotation aligns with the z axis,
#' and c(0, 1) in 2 dimentions, such that the rotation is centered on the y
#' axis. Ignored if `ref1` is `NULL` (in 3-dimensional case only). Ignored for
#' dichromats.
#'
#' @examples
#' # Load floral reflectance spectra
#' data(flowers)
#'
#' # Estimate quantum catches visual phenotype of a Blue Tit
#' vis.flowers <- vismodel(flowers, visual = "bluetit")
#'
#' # Estimate noise-weighted colour distances between all flowers
#' cd.flowers <- coldist(vis.flowers)
#'
#' # Convert points to Cartesian coordinates in which Euclidean distances are
#' # noise-weighted.
#' jnd2xyz(cd.flowers)
#' @author Rafael Maia \email{rm72@@zips.uakron.edu}
#'
#' @importFrom stats cmdscale
#'
#' @export
#'
#' @references Pike, T.W. (2012). Preserving perceptual distances in chromaticity diagrams.
#' Behavioral Ecology, 23, 723-728.
#' @references Maia, R., White, T. E., (2018) Comparing colors using visual models.
#' Behavioral Ecology, ary017 \doi{10.1093/beheco/ary017}


jnd2xyz <- function(coldistres, center = TRUE, rotate = TRUE,
                    rotcenter = c("mean", "achro"), ref1 = "l", ref2 = "u",
                    axis1, axis2) {
  ncone <- as.numeric(attr(coldistres, "ncone"))
  ndim <- ncone - 1

  if (ncone < 2 || ncone > 4) {
    stop("only methods for di-, tri- and tetrachromatic models are implemented so far", call. = FALSE)
  }

  references <- attr(coldistres, "resref")
  references <- references[
    !grepl("jnd2xyzrrf", references$patch1, fixed = TRUE) &
      grepl("jnd2xyzrrf", references$patch2, fixed = TRUE), , drop = FALSE
  ]

  # Subsetting a data frame drops custom attributes, so strip dL from both.
  if (all(is.na(coldistres$dL))) {
    coldistres <- coldistres[names(coldistres) != "dL"]
    references <- references[names(references) != "dL"]
  }

  colmat <- coldist2mat(rbind(coldistres, references))
  cdmat <- colmat$dS
  ptnames <- rownames(cdmat)
  isref <- grepl("jnd2xyzrrf", ptnames, fixed = TRUE)
  anchors <- seq_len(ncone)

  if (sum(!isref) <= ndim) {
    stop("not enough samples to embed the distances with cmdscale()", call. = FALSE)
  }

  fit <- suppressWarnings(cmdscale(cdmat[!isref, !isref], k = ndim))
  if (ncol(fit) < ndim) {
    stop("distances cannot be embedded in ", ndim, " dimensions", call. = FALSE)
  }

  # Use the first ncone samples as anchors. Expressing everything relative to
  # the first anchor lets samples and references share one coordinate system.
  origin <- fit[anchors[1], ]
  delta <- sweep(fit[anchors[-1], , drop = FALSE], 2, origin, "-")
  refdist <- cdmat[isref, anchors, drop = FALSE]
  rhs <- sweep(
    refdist[, 1]^2 - refdist[, -1, drop = FALSE]^2,
    2, rowSums(delta^2), "+"
  )
  refcoords <- t(qr.coef(qr(2 * delta), t(rhs)))
  refcoords[is.na(refcoords)] <- 0

  coords <- matrix(NA_real_, nrow(cdmat), ndim,
    dimnames = list(ptnames, c("x", "y", "z")[seq_len(ndim)])
  )
  coords[!isref, ] <- sweep(fit, 2, origin, "-")
  coords[isref, ] <- refcoords

  # QR alignment puts the anchors on the coordinate axes, with positive signs.
  decomposition <- qr(t(delta))
  rotation <- sweep(qr.Q(decomposition), 2, sign(diag(qr.R(decomposition))), "*")
  coords <- coords %*% rotation
  colnames(coords) <- c("x", "y", "z")[seq_len(ndim)]

  if ("dL" %in% names(colmat)) {
    ldmat <- colmat$dL
    lum <- ldmat[, 1]
    lum[ldmat[, 2] >= ldmat[1, 2] + lum] <- -lum[ldmat[, 2] >= ldmat[1, 2] + lum]
    coords <- cbind(coords, lum = lum - lum["jnd2xyzrrf.achro"])
  }

  centroids <- colMeans(coords[!isref, , drop = FALSE])
  if (center) {
    coords <- sweep(coords, 2, centroids, "-")
  }

  chromcoords <- as.data.frame(coords[!isref, , drop = FALSE])
  refstosave <- as.data.frame(rbind(
    coords[isref, , drop = FALSE],
    jnd2xyzrrf.ctrd = colMeans(coords[!isref, , drop = FALSE])
  ))

  attr(chromcoords, "class") <- c("colspace", "jnd2xyz", "data.frame")
  attr(chromcoords, "resref") <- refstosave

  if (rotate) {
    axis1 <- c(rep_len(1, ncone - 2), 0)
    axis2 <- c(0, 0, 1)
    rotcenter <- match.arg(rotcenter)
    rotarg <- list(
      jnd2xyzres = chromcoords, center = rotcenter,
      ref1 = ref1, ref2 = ref2, axis1 = axis1, axis2 = axis2
    )

    chromcoords <- do.call(jndrot, rotarg)
  }

  chromcoords
}
