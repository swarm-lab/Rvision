#' @title Hanning Window
#'
#' @description \code{createHanningWindow} creates a Hanning window. A Hanning
#'  window contains windowing coefficients that reduce edge effects in
#'  frequency-domain computations, for example in \code{\link{phaseCorrelate}}.
#'
#' @param win_size A numeric vector of length 2 giving the width and height
#'  in pixels (default: c(10, 10)). Both values must be larger than 1. If
#'  \code{target="new"}, both must also be finite whole numbers no greater
#'  than 2147483647. With an Image
#'  \code{target}, it can be omitted. If given, it must match \code{target}.
#'
#' @param target The location where the results should be stored. It can take 2
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing single channel \code{\link{Image}} object. This is fast and will
#'    replace the content of \code{target}. The size and the bit depth of
#'    \code{target} set the size and the bit depth of the window.}
#'  }
#'
#'  An Image \code{target} must be a single-channel image.
#'
#' @param bitdepth A character string indicating the bit depth of the new
#'  \code{\link{Image}} object. It can be "8U", "8S", "16U", "16S", "32S", "32F"
#'  (the default) or "64F". With an Image \code{target}, it
#'  can be omitted. If given, it must match \code{target}.
#'
#' @return If \code{target="new"}, the function returns a single channel
#'  \code{\link{Image}} object. If \code{target} is an \code{\link{Image}}
#'  object, the function returns nothing and modifies that \code{\link{Image}}
#'  object in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{phaseCorrelate}}
#'
#' @examples
#' window <- createHanningWindow(c(64, 32))
#' dim(window)
#'
#' @export
createHanningWindow <- function(
  win_size = c(10, 10),
  target = "new",
  bitdepth = "32F"
) {
  if (isImage(target) && missing(win_size)) {
    win_size <- dim(target)[2:1]
  }

  if (any(win_size <= 1)) {
    stop("All elements in 'win_size' must be > 1.")
  }

  if (length(win_size) != 2) {
    stop("'win_size' must contain only two elements. ")
  }

  if (isImage(target)) {
    if (onGPU(target)) {
      stop("'target' is on the GPU. Call fromGPU() on 'target' first.")
    }

    type <- switch(
      bitdepth(target),
      "8U" = 0L,
      "8S" = 1L,
      "16U" = 2L,
      "16S" = 3L,
      "32S" = 4L,
      "32F" = 5L,
      "64F" = 6L,
      stop("Invalid bit depth.")
    )

    if (nchan(target) > 1) {
      stop("'target' must be a single channel Image object.")
    }

    depth <- if (missing(bitdepth)) bitdepth(target) else bitdepth
    check_target(target, win_size[2], win_size[1], 1, depth)

    `_createHanningWindow`(win_size, type, target)
  } else if (target == "new") {
    type <- switch(
      bitdepth,
      "8U" = 0L,
      "8S" = 1L,
      "16U" = 2L,
      "16S" = 3L,
      "32S" = 4L,
      "32F" = 5L,
      "64F" = 6L,
      stop("Invalid bit depth.")
    )

    if (
      any(
        !is.finite(win_size) |
          win_size %% 1 != 0 |
          win_size > .Machine$integer.max
      )
    ) {
      stop(
        "'win_size' must contain two finite whole numbers ",
        "between 2 and 2147483647."
      )
    }

    out <- zeros(win_size[2], win_size[1], 1, bitdepth)
    `_createHanningWindow`(win_size, type, out)
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}


#' @title Translational Shift Detector
#'
#' @description \code{phaseCorrelate} detects translational shifts that occur
#'  between two images.
#'
#' @param image1 A 32- (32F) or 64-bit (64F) single channel \code{\link{Image}}
#'  object.
#'
#' @param image2 A 32- (32F) or 64-bit (64F) single channel \code{\link{Image}}
#'  object.
#'
#' @param window A 32- (32F) or 64-bit (64F) single channel \code{\link{Image}}
#'  object with windowing coefficients to reduce edge effects (default: NULL).
#'
#' @return A 3-element vector corresponding to the signal power within the 5x5
#'  centroid around the peak (between 0 and 1) and the detected shift in x and y
#'  coordinates.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{warpAffine}}
#'
#' @examples
#' file <- system.file("sample_img/dots.jpg", package = "Rvision")
#' dots <- changeBitDepth(changeColorSpace(image(file), "BGR", "GRAY"), "32F")
#' m <- rbind(c(1, 0, 10), c(0, 1, 10))
#' dots_shifted <- warpAffine(dots, m)
#' phaseCorrelate(dots, dots_shifted)
#'
#' @export
phaseCorrelate <- function(image1, image2, window = NULL) {
  if (!isImage(image1)) {
    stop("'image1' is not an Image object.")
  }

  if (!isImage(image2)) {
    stop("'image2' is not an Image object.")
  }

  if (!(bitdepth(image1) %in% c("32F", "64F"))) {
    stop("'image1' is not an 32F or 64F 'Image' object.")
  }

  if (!(bitdepth(image2) %in% c("32F", "64F"))) {
    stop("'image2' is not an 32F or 64F 'Image' object.")
  }

  if (nchan(image1) != 1) {
    stop("'image1' is not a single channel 'Image' object.")
  }

  if (nchan(image2) != 1) {
    stop("'image2' is not a single channel 'Image' object.")
  }

  if (onGPU(image1) || onGPU(image2)) {
    stop(
      "'image1' and 'image2' must be on the CPU. ",
      "Call fromGPU() on them first."
    )
  }

  if (!is.null(window) && !isImage(window)) {
    stop("'window' must be an Image object or NULL.")
  }

  if (isImage(window)) {
    if (onGPU(window)) {
      stop("'window' is on the GPU. Call fromGPU() on 'window' first.")
    }

    if (!(bitdepth(window) %in% c("32F", "64F"))) {
      stop("'window' is not an 32F or 64F 'Image' object.")
    }

    if (nchan(window) != 1) {
      stop("'window' is not a single channel 'Image' object.")
    }

    `_phaseCorrelateWin`(image1, image2, window)
  } else {
    `_phaseCorrelate`(image1, image2)
  }
}
