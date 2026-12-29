# Intent: return a resized copy of an Image. The size comes from height and
# width, from the factors fx (width) and fy (height), or from one of each on
# different axes. A fraction of a size is cut off. Channels, bit depth and
# device stay the same. target is "new" or an Image of the resulting size.
#' @title Resize an \code{\link{Image}}
#'
#' @description \code{resize} returns a resized version of an \code{\link{Image}}.
#'  An error is thrown if the resized image is larger than the limit given by
#'  \code{mem.maxVSize()}.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param height A positive number for the new height in pixels of the image
#'  (default: NULL). A fraction is cut off.
#'
#' @param width A positive number for the new width in pixels of the image
#'  (default: NULL). A fraction is cut off.
#'
#' @param fx A positive numeric representing the ratio by which the width of
#'  the image must be resized (default: NULL). Ignored if \code{width} is set.
#'
#' @param fy A positive numeric representing the ratio by which the height of
#'  the image must be resized (default: NULL). Ignored if \code{height} is set.
#'
#' @param interpolation A character string representing the type of interpolation
#'  to use during resizing (default: "linear"). It can be any of the following:
#'  \describe{
#'   \item{"nearest": }{nearest neighbor interpolation.}
#'   \item{"linear": }{bilinear interpolation.}
#'   \item{"cubic": }{bicubic interpolation.}
#'   \item{"area": }{resampling using pixel area relation.}
#'   \item{"Lanczos": }{Lanczos interpolation over 8x8 neighborhood.}
#'   \item{"exact": }{bit exact bilinear interpolation.}
#'  }
#'
#' @param target The location where the results should be stored. It can take 2
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast but will replace the
#'    content of \code{target}. It must have the size
#'    given by \code{height}, \code{width}, \code{fx} and \code{fy}, and the
#'    channels and bit depth of \code{image}, or an error is thrown.}
#'  }
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. If \code{target} is an \code{\link{Image}} object, the function
#'  returns nothing and modifies that \code{\link{Image}} object in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' balloon_resized <- resize(balloon, fx = 0.2, fy = 0.5)
#'
#' @export
resize <- function(
  image,
  height = NULL,
  width = NULL,
  fx = NULL,
  fy = NULL,
  interpolation = "linear",
  target = "new"
) {
  if (!isImage(image)) {
    stop("'image' must be an Image object.")
  }

  args <- list(height = height, width = width, fx = fx, fy = fy)
  for (name in names(args)) {
    x <- args[[name]]
    if (
      !is.null(x) &&
        # C++ reads the bits of an integer64 as a double
        !(!inherits(x, "integer64") &&
          is.numeric(x) &&
          length(x) == 1 &&
          is.finite(x) &&
          x > 0)
    ) {
      stop("'", name, "' must be a single finite number above 0.")
    }
  }

  test <- !c(is.null(height), is.null(width), is.null(fx), is.null(fy))

  if (sum(test[1:2]) == 2) {
    if (sum(test[3:4]) > 0) {
      warning("When 'height' and 'width' are set 'fx' and 'fy' are ignored.")
    }

    fx <- 0
    fy <- 0
  } else if (sum(test[1:2]) == 1) {
    if (test[1]) {
      if (test[4]) {
        warning("When 'height' is set 'fy' is ignored.")
      }

      if (!test[3]) {
        stop("When 'width' is not set, 'fx' must be set")
      }

      fy <- 0
      width <- as.double(ncol(image)) * fx
      fx <- 0
    } else {
      if (test[3]) {
        warning("When 'width' is set 'fx' is ignored.")
      }

      if (!test[4]) {
        stop("When 'height' is not set, 'fy' must be set")
      }

      fx <- 0
      height <- as.double(nrow(image)) * fy
      fy <- 0
    }
  } else if (sum(test[3:4]) == 2) {
    height <- 0
    width <- 0
  } else {
    stop("At least two of 'height', 'width', 'fx' and 'fy' must be set.")
  }

  # in the order of OpenCV's codes, from 0
  interpolations <- c("nearest", "linear", "cubic", "area", "Lanczos", "exact")
  if (!isString(interpolation) || !interpolation %in% interpolations) {
    stop("'interpolation' must be one of: ", toString(interpolations))
  }
  interp <- match(interpolation, interpolations) - 1L

  # OpenCV rounds a size from 'fx' and 'fy', and Rcpp truncates the others
  size <- if (height == 0) {
    round(c(as.double(nrow(image)) * fy, as.double(ncol(image)) * fx))
  } else {
    trunc(c(height, width))
  }
  if (any(size < 1 | size > .Machine$integer.max)) {
    stop(
      "'height', 'width', 'fx' and 'fy' must give from 1 to 2147483647 rows ",
      "and columns."
    )
  }
  checkImageSize(
    size[1],
    size[2],
    nchan(image),
    bitdepth(image),
    "'height', 'width', 'fx' and 'fy'"
  )

  if (isImage(target)) {
    checkTarget(target, size[1], size[2], nchan(image), bitdepth(image))
    `_resize`(image, height, width, fx, fy, interp, target)
  } else if (identical(target, "new")) {
    # OpenCV allocates the result, but it must already be on the right device
    out <- `_emptyImage`()
    if (onGPU(image)) {
      `_toGPU`(out)
    }
    `_resize`(image, height, width, fx, fy, interp, out)
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}


# Intent: mirror an Image. type = 0 flips it top to bottom, a positive type left
# to right, and a negative type both. The result keeps the size, channels, bit
# depth and device of the source.
#' @title Flip an \code{\link{Image}}
#'
#' @description \code{flip} returns a flipped version of an \code{\link{Image}}
#'  around one or both of its axes.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param type An integer indicating the type of flipping to be performed. If
#'  \code{type = 0} (the default), the image is flipped around its x-axis; if
#'  \code{type = 1} (or any positive value, then it is flipped around its y-axis;
#'  finally, if \code{type = -1} (or any negative value, then it is flipped
#'  around both axes.)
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
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. If \code{target="self"}, the function returns nothing and modifies
#'  \code{image} in place. If \code{target} is an \code{\link{Image}} object,
#'  the function returns nothing and modifies that \code{\link{Image}} object in
#'  place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' balloon_flipped <- flip(balloon, -1)
#'
#' @export
flip <- function(image, type = 0, target = "new") {
  if (!isImage(image)) {
    stop("'image' must be an Image object.")
  }

  if (!isWhole(type)) {
    stop("'type' must be a finite whole number.")
  }

  if (isImage(target)) {
    checkTarget(
      target,
      nrow(image),
      ncol(image),
      nchan(image),
      bitdepth(image)
    )
    `_flip`(image, type, target)
  } else if (identical(target, "self")) {
    `_flip`(image, type, image)
  } else if (identical(target, "new")) {
    out <- `_emptyImage`()
    if (onGPU(image)) {
      `_toGPU`(out)
    }
    `_flip`(image, type, out)
    out
  } else {
    stop("'target' must be an Image object, \"self\" or \"new\".")
  }
}
