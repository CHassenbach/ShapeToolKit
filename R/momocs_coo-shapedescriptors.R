# Shape descriptors from Momocs
#
# This file contains code adapted from the Momocs package
# (https://github.com/MomX/Momocs)
# Original authors: Vincent Bonhomme, Sandrine Picq, Cedric Gaucherel, Julien Claude
# Momocs is licensed under GPL-2 | GPL-3
# Reference: Bonhomme et al. (2014) J. Stat. Softw. 56(13). doi:10.18637/jss.v056.i13

# coo_lw ------


# coo_boundingbox -----------




# coo_area ------
#' Calculates the area of a shape
#'
#' Calculates the area for a (non-crossing) shape.
#' @param coo a \code{matrix} of (x; y) coordinates.
#' @return \code{numeric}, the area.
#' @note Using \code{area.poly} in gpc package is a good idea, but their licence
#' impedes Momocs to rely on it. but here is the function to do it, once gpc is loaded:
#' \code{ area.poly(as(coo, 'gpc.poly')) }
#' @family coo_ descriptors
#' @examples
#' if (exists("bot", inherits = TRUE)) {
#'   coo_area(bot[[1]])
#'   # for the distribution of the area of the bottles dataset
#'   hist(sapply(bot$coo, coo_area), breaks = 10)
#' }
#' @noRd
coo_area <- function(coo){
  UseMethod("coo_area")
}
#' @export
coo_area.default <- function(coo) {
  coo <- coo_check(coo)
  coo <- coo_close(coo)
  nr <- nrow(coo) - 1
  y <- x <- numeric(nr)
  for (i in 1:nr) {
    x[i] <- coo[i, 1] * coo[i + 1, 2]
    y[i] <- coo[i + 1, 1] * coo[i, 2]
  }
  area <- (0.5 * (sum(x) - sum(y)))
  return(abs(area))
}

#' @export
coo_area.Coo <- function(coo){
  sapply(coo$coo, coo_area)
}
# area.poly(as(coo, 'gpc.poly'))}

# coo_rectilinearity ------

# coo_circularity ------

# coo_eccentricity ------

# coo_rectangularity -----

# coo_chull --------
#' Calculates the (recursive) convex hull of a shape
#'
#' `coo_chull` returns the ids of points that define the convex hull of a shape. A simple wrapper
#' around \link{chull}, mainly used in graphical functions.
#'
#' `coo_chull_onion` recursively find their convex hull,
#' remove them, until less than 3 points are left.
#' @param coo a \code{matrix} of (x; y) coordinates or any `Coo`.
#' @param close `logical` whether to close onion rings (`TRUE` by default)
#' @return `coo_chull` returns a `matrix` of points defining
#' the convex hull of the shape; a `list` for `Coo`.
#' `coo_chull_onion` returns a `list` of successive onions rings,
#'  and a `list` of `list`s for `Coo`.
#' @family coo_ descriptors
#' @examples
#' # coo_chull on simulated 2D points
#' xy <- cbind(rnorm(50), rnorm(50))
#' ch <- coo_chull(xy)
#' dim(ch)
#'
#' # recursive convex hull (onion peeling)
#' onion <- coo_chull_onion(xy)
#' length(onion$coo)
#' @rdname coo_chull
#' @name coo_chull
#' @noRd
coo_chull <- function(coo){
  UseMethod("coo_chull")
}

#' @rdname coo_chull
#' @name coo_chull
#' @export
coo_chull.default <- function(coo) {
  coo <- coo_check(coo)
  return(coo[grDevices::chull(coo), ])
}

#' @rdname coo_chull
#' @name coo_chull
#' @export
coo_chull.Coo <- function(coo) {
  lapply(coo$coo, coo_chull)
}


# coo_chull_onion -----------

# coo_convexity -------

# coo_solidity -------

# coo_tac -------

# coo_tac -------

