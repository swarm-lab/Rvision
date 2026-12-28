#' @title Table of Color Space Conversions
#'
#' @description A data frame containing all the possible color space conversions
#'  that can be done with \code{\link{changeColorSpace}}.
#'
#' @docType data
#'
#' @usage data(cc_table)
#'
#' @format An object of class \code{"data.frame"}.
#'
#' @keywords datasets
#'
#' @seealso \code{\link{Image}}, \code{\link{changeColorSpace}}
#'
#' @examples
#' data(cc_table)
#' cc_table
#'
"cc_table"


# Intent: convert an Image from color space 'from' to color space 'to' with
# OpenCV. An Image does not store its color space, so the caller gives both. A
# new result has the shape that OpenCV produces and stays on the device of the
# source. 'target' can be "new", "self" or an Image of the shape of the result.
#' @title Convert Image to New Color Space
#'
#' @description This function takes an \code{\link{Image}} object and converts
#'  it to another color space (e.g BGR to grayscale).
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param from A string corresponding to the color space of \code{image} (e.g.,
#'  "BGR"). An \code{\link{Image}} object does not store its color space, so
#'  \code{from} must always be given.
#'
#' @param to A string corresponding to the color space the image should be
#'  converted to. Not all conversions between color spaces are possible. All
#'  available color space conversions can be found in \code{\link{cc_table}}.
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
#'    content of \code{image} but will replace that of \code{target}. Note that
#'    \code{target} must have the rows, columns, channels and bit depth of the
#'    result, or an error is thrown.}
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
#' @seealso \code{\link{Image}}, \code{\link{changeBitDepth}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' grey_balloon <- changeColorSpace(balloon, "BGR", "GRAY")
#'
#' @export
changeColorSpace <- function(image, from, to, target = "new") {
  if (!isImage(image)) {
    stop("'image' must be an Image object.")
  }

  if (
    missing(from) || !is.character(from) || length(from) != 1 || is.na(from)
  ) {
    stop("'from' must be a single string naming the color space of 'image'.")
  }

  if (missing(to) || !is.character(to) || length(to) != 1 || is.na(to)) {
    stop("'to' must be a single string naming the color space to convert to.")
  }

  if (isImage(target)) {
    # convert a small probe to learn the shape of the result from OpenCV
    probe <- zeros(12, 12, nchan(image), bitdepth(image))
    out <- zeros(12, 12, nchan(image), bitdepth(image))
    `_changeColorSpace`(probe, from, to, out)
    rows <- nrow(image) * nrow(out) / 12
    cols <- ncol(image) * ncol(out) / 12
    if (rows %% 1 != 0 || cols %% 1 != 0) {
      stop("'image' does not have a size that this conversion accepts.")
    }
    checkTarget(target, rows, cols, nchan(out), bitdepth(out))
    `_changeColorSpace`(image, from, to, target)
  } else if (identical(target, "self")) {
    `_changeColorSpace`(image, from, to, image)
  } else if (identical(target, "new")) {
    # OpenCV allocates the result, but it must already be on the right device
    out <- `_emptyImage`()
    if (onGPU(image)) {
      `_toGPU`(out)
    }
    `_changeColorSpace`(image, from, to, out)
    out
  } else {
    stop("'target' must be an Image object, \"self\" or \"new\".")
  }
}


# Intent: convert an Image to another bit depth, after multiplying each value by
# 'scale'. Integer depths round halves to even and stop at their limits. Size,
# channels and device stay the same. 'target' can be "new", "self" or an Image
# of the same shape with the new depth.
#' @title Convert Image to New Bit Depth
#'
#' @description This function takes an \code{\link{Image}} object and modifies
#'  its bit depth (e.g. from 16 bits to 8 bits).
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param bitdepth A string corresponding to the bit depth the image should
#'  be converted to. Options are "8U", "8S", "16U", "16S", "32S", "32F", and
#'  "64F". Converting from a higher bit depth to a lower one (e.g., "16U" to
#'  "8U" may result in data loss).
#'
#' @param scale A finite number that multiplies each value (default: 1). For
#'  integer depths, the result is rounded, with halves going to the even number,
#'  and a value outside the range of the depth becomes the nearest limit.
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
#'    content of \code{image} but will replace that of \code{target}. Note that
#'    \code{target} must have the rows, columns, channels and bit depth of the
#'    result, or an error is thrown.}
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
#' @seealso \code{\link{Image}}, \code{\link{changeColorSpace}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' balloon_16 <- changeBitDepth(balloon, "16U")
#'
#' @export
changeBitDepth <- function(
  image,
  bitdepth,
  scale = 1,
  target = "new"
) {
  if (!isImage(image)) {
    stop("'image' must be an Image object.")
  }

  depths <- c("8U", "8S", "16U", "16S", "32S", "32F", "64F")
  if (missing(bitdepth) || !isString(bitdepth) || !bitdepth %in% depths) {
    stop("'bitdepth' must be one of: ", toString(depths))
  }
  if (!is.numeric(scale) || length(scale) != 1 || !is.finite(scale)) {
    stop("'scale' must be a finite number.")
  }
  code <- match(bitdepth, depths) - 1L

  if (isImage(target)) {
    checkTarget(target, nrow(image), ncol(image), nchan(image), bitdepth)
    `_changeBitDepth`(image, code, scale, target)
  } else if (identical(target, "self")) {
    `_changeBitDepth`(image, code, scale, image)
  } else if (identical(target, "new")) {
    # OpenCV allocates the result, but it must already be on the right device
    out <- `_emptyImage`()
    if (onGPU(image)) {
      `_toGPU`(out)
    }
    `_changeBitDepth`(image, code, scale, out)
    out
  } else {
    stop("'target' must be an Image object, \"self\" or \"new\".")
  }
}
