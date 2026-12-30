#' @title Logical Functions for Images
#'
#' @param e1,e2 Either 2 \code{\link{Image}} objects or 1 \code{\link{Image}}
#'  object and 1 numeric value/vector. 2 images must have the same rows, columns
#'  and bit depth, and the same number of channels, unless one has 1 channel,
#'  which is then applied to each channel of the other. A numeric value/vector
#'  must have length 1 or the number of channels of the image, without NA or NaN.
#'
#' @param target The location where the results should be stored. It can take 3
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{"self":}{the results are stored back into \code{e1} if it is an
#'    \code{\link{Image}} object, otherwise into \code{e2} (faster but
#'    destructive).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast and will not replace the
#'    content of \code{e1} or \code{e2} but will replace that of \code{target}.
#'    \code{target} must have the rows, columns and bit depth of the image(s),
#'    and the largest of their numbers of channels, or an error is thrown.}
#'  }
#'
#'  With 2 images, \code{target="self"} requires that \code{e1} does not have
#'  fewer channels than \code{e2}.
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. If \code{target="self"}, the function returns nothing and modifies
#'  \code{e1} in place if it is an \code{\link{Image}} object, otherwise it
#'  modifies \code{e2} in place. If \code{target} is an \code{\link{Image}}
#'  object, the function returns nothing and modifies that \code{\link{Image}}
#'  object in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon1 <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' balloon2 <- image(system.file("sample_img/balloon2.png", package = "Rvision"))
#'
#' @name imageLogic
NULL
#> NULL

#' @rdname imageLogic
#' @export
setGeneric("bitAnd", function(e1, e2, target) {
  standardGeneric("bitAnd")
})

#' @rdname imageLogic
#' @export
setGeneric("bitOr", function(e1, e2, target) {
  standardGeneric("bitOr")
})

#' @rdname imageLogic
#' @export
setGeneric("bitNot", function(e1, target) {
  standardGeneric("bitNot")
})


#' @title Bitwise NOT of an Image
#'
#' @description This function inverts every bit of an \code{\link{Image}} object.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param target The location where the results should be stored. It can take 3
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{"self":}{the results are stored back into \code{image} (faster but
#'    destructive).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast and will not replace the
#'    content of \code{image} but will replace that of \code{target}.
#'    \code{target} must have the same dimensions, number of channels and bit
#'    depth as \code{image}, or an error is thrown.}
#'  }
#'
#' @return If \code{target="new"}, \code{not} returns an \code{\link{Image}} object. If
#'  \code{target="self"}, \code{not} returns nothing and modifies \code{image}
#'  in place. If \code{target} is an \code{\link{Image}} object, \code{not}
#'  returns nothing and modifies that \code{\link{Image}} object in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon1 <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' not(balloon1)
#'
#' @export
not <- function(image, target = "new") {
  if (!isImage(image)) {
    stop("'image' must be an Image object.")
  }

  if (isImage(target)) {
    checkTarget(
      target,
      nrow(image),
      ncol(image),
      nchan(image),
      bitdepth(image)
    )
    `_not`(image, target)
  } else if (target == "self") {
    `_not`(image, image)
  } else if (target == "new") {
    out <- cloneImage(image)
    `_not`(image, out)
    out
  } else {
    stop("'target' must be an Image object, \"self\" or \"new\".")
  }
}

#' @title Find Non-Zero Pixels in an Image
#'
#' @description \code{findNonZero} retrieves the locations of all non-zero
#'  pixels in an image.
#'
#' @param image A single-channel \code{\link{Image}} object.
#'
#' @param values A logical indicating whether the values of the non-zero pixels
#'  should also be returned (default: FALSE).
#'
#' @return If \code{values=FALSE}, a matrix with two columns, corresponding to
#'  the x (columns) and y (rows) coordinates of the non-zero pixels. If
#'  \code{values=TRUE}, an additional column corresponding to the pixel values
#'  will also be returned.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' balloon_gray <- changeColorSpace(balloon, "BGR", "GRAY")
#' findNonZero(balloon_gray)
#'
#' @export
findNonZero <- function(image, values = FALSE) {
  if (!isImage(image)) {
    stop("'image' must be an Image object.")
  }

  if (nchan(image) != 1) {
    stop("'image' must be a single-channel Image object.")
  }

  `_findNonZero`(image, values)
}
