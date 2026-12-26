.now <- function() {
  options(digits.secs = 6)
  time <- as.numeric(Sys.time()) * 1000
  options(digits.secs = NULL)
  time
}


#' @title Color to BGR Conversion
#'
#' @description Convert R colors to BGR (blue/green/red) channel values.
#'
#' @param col Vector of any of the three kinds of R color specifications, i.e.,
#'  either a color name (as listed by \code{\link{colors}}()), a hexadecimal
#'  string of the form "\code{#rrggbb}" or "\code{#rrggbbaa}" (see \code{\link{rgb}}),
#'  or a positive integer \code{i} meaning \code{\link{palette}()[i]}.
#'
#' @param alpha Logical value indicating whether the alpha channel (opacity)
#'  values should be returned.
#'
#' @param scale A single logical value. If \code{TRUE}, scale R color values
#'  from 0 to 255 to the image's bit-depth range. The default is \code{FALSE}.
#'
#' @param image An optional \code{\link{Image}} object. Required when
#'  \code{scale = TRUE}. Its bit depth determines the scale, and its number
#'  of channels determines whether a color-loss warning is needed.
#'
#' @param warn A single logical value. If \code{TRUE}, warn when a color
#'  loses information in a 1- or 2-channel image. Use \code{FALSE} for a
#'  function's default color.
#'
#' @details \code{\link{NA}} (as integer or character) and "NA" mean transparent.
#'
#' Values of \code{col} not of one of these types are coerced: real vectors are
#'  coerced to integer and other types to character. (factors are coerced to
#'  character: in all other cases the class is ignored when doing the coercion.)
#'
#' Zero and negative values of \code{col} are an error.
#'
#' @section Image colors:
#' With \code{scale = FALSE}, R color values remain between 0 and 255,
#' regardless of the image's bit depth. With \code{scale = TRUE}, that range
#' maps to 0 to 255 (8U), 0 to 65535 (16U), 0 to the positive type maximum
#' (127 for 8S, 32767 for 16S, 2147483647 for 32S), or 0 to 1 (32F and 64F).
#' Alpha values use the same scale.
#'
#' A 1-channel image uses only blue. A 2-channel image uses blue and green.
#' A user-supplied color produces a warning if it is not gray on a 1-channel
#' image, or if it is not gray and has nonzero red on a 2-channel image.
#' Gray means equal blue, green and red values. Default colors do not warn.
#'
#' @return A matrix with three or four (for \code{alpha = TRUE}) rows and
#'  one column per color. The matrix is integer when \code{scale = FALSE}
#'  and numeric when \code{scale = TRUE}. Names of \code{col} become column
#'  names of the result.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{col2rgb}}, \code{\link{rgb}}, \code{\link{palette}}
#'
#' @examples
#' col2bgr("red")
#' col2bgr(1:10)
#'
#' @export
col2bgr <- function(
  col,
  alpha = FALSE,
  scale = FALSE,
  image = NULL,
  warn = TRUE
) {
  if (!is.logical(scale) || length(scale) != 1 || is.na(scale)) {
    stop("'scale' must be TRUE or FALSE.")
  }

  if (!is.logical(warn) || length(warn) != 1 || is.na(warn)) {
    stop("'warn' must be TRUE or FALSE.")
  }

  if ((!is.null(image) || scale) && !isImage(image)) {
    stop("'image' must be an Image object.")
  }

  color <- if (alpha) {
    col2rgb(col, alpha)[c(3:1, 4), , drop = FALSE]
  } else {
    col2rgb(col, alpha)[3:1, , drop = FALSE]
  }

  if (!is.null(image) && warn) {
    channels <- nchan(image)
    if (channels < 3) {
      not_gray <- color[1, ] != color[2, ] | color[2, ] != color[3, ]
      if (channels == 1 && any(not_gray)) {
        warning(
          "The color is not gray. A 1-channel image uses only blue.",
          call. = FALSE
        )
      } else if (channels == 2 && any(not_gray & color[3, ] != 0)) {
        warning(
          "The color is not gray and has nonzero red. ",
          "A 2-channel image uses only blue and green.",
          call. = FALSE
        )
      }
    }
  }

  if (scale) {
    maximum <- switch(
      bitdepth(image),
      "8U" = 255,
      "8S" = 127,
      "16U" = 65535,
      "16S" = 32767,
      "32S" = 2147483647,
      "32F" = 1,
      "64F" = 1
    )
    color <- color / 255 * maximum
  }

  color
}
