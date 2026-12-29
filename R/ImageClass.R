#' @title An S4 Class Containing an OpenCV Image
#'
#' @name Image-class
#'
#' @aliases Rcpp_Image Image
#'
#' @docType class
#'
#' @description \code{Image} objects are the base objects of the
#'  \pkg{\link{Rvision}} package. They contain an
#'  \href{http://opencv.org/}{OpenCV} image that can originate from an image
#'  file, an array, a video file or a video stream. This image can be
#'  manipulated using the functions of \pkg{\link{Rvision}}.
#'
#'  Pixel coordinates count from 1, and the origin is at the bottom left. The x
#'  value is the column and increases to the right. The y value is the row and
#'  increases upward. Row 1 of \code{as.array} and \code{[} is the bottom row of
#'  the image.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{image}}

# Intent: an Image from a file path, with the file's depth and channels, or from
# a numeric matrix or 3-D array. Anything else stops with an error that names the
# argument.
#' @title Create an Object of Class \code{Image}
#'
#' @description Function for creating \code{\link{Image}} objects from arrays
#'  and image files.
#'
#' @param ... When created from an image file, \code{image} takes one argument
#'  that is a character string indicating the path to the image file. When
#'  created from an array (e.g. a matrix), it takes this array as its single
#'  argument. A numeric array must be a matrix or have 3 dimensions. Its third
#'  dimension cannot be greater than 4. Logical input is rejected.
#'
#' @param bitdepth The bit depth of an image created from an array: "8U", "8S",
#'  "16U", "16S", "32S", "32F" or "64F". With \code{NULL} (the default), an
#'  integer array gives a 32S image and a numeric (double) array gives a 64F
#'  image, so that no precision is lost. Other depths round and clip the values
#'  to their range, without scaling. Some functions, such as
#'  \code{\link{changeColorSpace}}, do not accept 64F images. Use
#'  \code{bitdepth = "32F"} for them. It must be \code{NULL} for a file, which
#'  keeps its own depth. \code{NA} and \code{NaN} values are stored as
#'  \code{NaN} in a 32F or 64F image. An integer depth cannot store them and
#'  gives an error.
#'
#' @return An \code{\link{Image}} object.
#'
#' @note \code{Image} objects can be created from video files and video streams
#'  using the following functions: \code{\link{video}}, \code{\link{stream}}.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' noise <- image(array(sample(0:255, 100 * 100 * 3, replace = TRUE),
#'                      dim = c(100, 100, 3)))
#'
#' @export
image <- function(..., bitdepth = NULL) {
  bitdepths <- c("8U", "8S", "16U", "16S", "32S", "32F", "64F")
  if (!is.null(bitdepth) && !(isString(bitdepth) && bitdepth %in% bitdepths)) {
    stop("'bitdepth' must be NULL or one of: ", toString(bitdepths), ".")
  }

  if (...length() == 0) {
    stop("image() needs a file path, a matrix or an array with 3 dimensions.")
  }

  if (!is.null(bitdepth) && is.character(..1)) {
    stop("'bitdepth' must be NULL unless image() creates an image from data.")
  }

  if (...length() == 1 && isString(..1)) {
    return(checkFileDepth(`_imageFromFile`(path.expand(..1)), "..."))
  }

  if (...length() > 1 || !is.numeric(..1)) {
    stop(
      "'...' must be one string that is not NA, a numeric matrix or a numeric array with 3 dimensions."
    )
  }

  if (!(length(dim(..1)) %in% 2:3)) {
    stop(
      "The numeric argument of image() must be a matrix or an array with 3 dimensions. Use dim() or array() to set the dimensions."
    )
  }

  if (any(dim(..1) == 0)) {
    stop(
      "The numeric argument of image() must not be empty. All its dimensions must be greater than 0."
    )
  }

  if (length(dim(..1)) == 3 && dim(..1)[3] > 4) {
    stop(
      "The numeric argument of image() must have 4 channels or fewer. Its third dimension cannot be greater than 4."
    )
  }

  if (is.null(bitdepth)) {
    bitdepth <- if (is.integer(..1)) "32S" else "64F"
  }

  data <- ..1
  if (anyNA(data)) {
    if (!(bitdepth %in% c("32F", "64F"))) {
      stop(
        "The data of image() must not contain NA or NaN for an integer bit depth. Use bitdepth = \"32F\" or \"64F\" to keep them as NaN."
      )
    }
    # NA_integer_ is an ordinary number to C++. A double NA becomes NaN.
    storage.mode(data) <- "double"
  }

  `_imageFromArray`(data, bitdepth)
}


# Intent: draw a CPU or GPU image in the current graphics device, to inspect it,
# without a change to it. Pixels are square, pixel centers have whole-number
# coordinates, and (1, 1) is at the bottom left. 1 channel is gray, 2 are blue
# and green, 3 are BGR, and 4 are BGR with alpha. "auto" uses the range of an
# integer bit depth, or the finite range of a float image. 'xlim' and 'ylim'
# select the pixels to show.
#' @title Plot \pkg{Rvision} Images
#'
#' @name plot.Image
#'
#' @aliases plot.Rcpp_Image
#'
#' @description Plotting method for objects inheriting from class
#'  \code{\link{Image}}. A 2-channel image is drawn with channel 1 in blue and
#'  channel 2 in green.
#'
#' @param x An \code{\link{Image}} object.
#'
#' @param range Either \code{"auto"} (the default) or a numeric vector of 2
#'  increasing values. With \code{"auto"}, an integer image uses the range of
#'  its bit depth (for example 0 to 65535 for 16U), and a float image uses the
#'  lowest and highest finite values of the color channels of the whole image,
#'  whatever \code{xlim} and \code{ylim} are. A message reports the range. A
#'  float image with no variation is drawn in black. With \code{c(low, high)},
#'  \code{low} is shown in black, \code{high} in white, and the pixels outside
#'  the range are clipped. \code{NaN} pixels are shown in black. \code{range}
#'  does not apply to the alpha channel of a 4-channel image: alpha uses the
#'  range of an integer bit depth, or 0 to 1 for a float image.
#'
#' @param ... Additional arguments to be passed to \code{\link{rasterImage}}.
#'  \code{xlim} and \code{ylim} select the columns and rows to show. Each is 2
#'  numbers, the first not above the second. The view extends half a pixel
#'  beyond each of them and must show part of the image.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' suppressMessages(plot(balloon))
#'
#' @export
plot.Rcpp_Image <- function(x, range = "auto", ...) {
  if (!isImage(x)) {
    stop("'x' must be an Image object.")
  }

  if (
    !identical(range, "auto") &&
      !(is.numeric(range) &&
        !is.object(range) &&
        length(range) == 2 &&
        all(is.finite(range)) &&
        range[1] < range[2])
  ) {
    stop(
      "'range' must be \"auto\" or a numeric vector of 2 increasing values."
    )
  }

  args <- list(...)
  xlim <- args$xlim
  if (is.null(xlim)) {
    xlim <- c(1, ncol(x))
  }

  ylim <- args$ylim
  if (is.null(ylim)) {
    ylim <- c(1, nrow(x))
  }

  if (
    !(is.numeric(xlim) &&
      !is.object(xlim) &&
      length(xlim) == 2 &&
      all(is.finite(xlim)) &&
      xlim[1] <= xlim[2])
  ) {
    stop("'xlim' must be 2 finite numbers, the first not above the second.")
  }

  # The view is half a pixel wider than 'xlim' on each side.
  if (xlim[1] >= ncol(x) + 1 || xlim[2] <= 0) {
    stop("'xlim' must overlap the columns of the image.")
  }

  if (
    !(is.numeric(ylim) &&
      !is.object(ylim) &&
      length(ylim) == 2 &&
      all(is.finite(ylim)) &&
      ylim[1] <= ylim[2])
  ) {
    stop("'ylim' must be 2 finite numbers, the first not above the second.")
  }

  if (ylim[1] >= nrow(x) + 1 || ylim[2] <= 0) {
    stop("'ylim' must overlap the rows of the image.")
  }

  cols <- c(max(1, floor(xlim[1])), min(ncol(x), ceiling(xlim[2])))
  rows <- c(max(1, floor(ylim[1])), min(nrow(x), ceiling(ylim[2])))

  src <- x
  if (onGPU(x)) {
    src <- cloneImage(x)
    fromGPU(src)
  }

  # Reorder BGR to RGB during the read, to avoid a second copy.
  channels <- nchan(src)
  color <- switch(channels, 1, 1:2, 3:1, 3:1)
  img <- src[rows[2]:rows[1], cols[1]:cols[2], color, drop = FALSE]

  depth <- bitdepth(src)
  float <- depth %in% c("32F", "64F")
  full <- switch(
    depth,
    "8U" = c(0, 255),
    "8S" = c(-128, 127),
    "16U" = c(0, 65535),
    "16S" = c(-32768, 32767),
    "32S" = c(-2147483648, 2147483647),
    c(0, 1)
  )

  if (identical(range, "auto")) {
    range <- full
    if (float) {
      cropped <- nrow(img) < nrow(src) || ncol(img) < ncol(src)
      whole <- if (cropped) src[,, color, drop = FALSE] else img
      finite <- is.finite(whole)
      range <- if (any(finite)) base::range(whole[finite]) else c(0, 0)
      whole <- finite <- NULL
    }

    if (range[1] == range[2]) {
      message(
        "Plot range: none. The image has no variation and is drawn in black."
      )
    } else {
      message(
        "Plot range: ",
        format(range[1], scientific = FALSE),
        " to ",
        format(range[2], scientific = FALSE),
        "."
      )
    }
  }

  # Map 'limits' to 0 and 1, clip, and draw NaN as 0.
  scale01 <- function(v, limits) {
    v <- (v - limits[1]) / (limits[2] - limits[1])
    if (anyNA(v)) {
      v[is.na(v)] <- 0
    }
    if (min(v) < 0) {
      v[v < 0] <- 0
    }
    if (max(v) > 1) {
      v[v > 1] <- 1
    }
    v
  }

  if (range[1] == range[2]) {
    img[] <- 0
  } else {
    img <- scale01(img, range)
  }

  if (channels == 1) {
    img <- array(img, dim = c(dim(img)[1:2], 3))
  } else if (channels == 2) {
    img <- array(
      c(numeric(length(img) / 2), img[,, 2:1]),
      dim = c(dim(img)[1:2], 3)
    )
  } else if (channels == 4) {
    alpha <- src[rows[2]:rows[1], cols[1]:cols[2], 4, drop = FALSE]
    img <- array(c(img, scale01(alpha, full)), dim = c(dim(img)[1:2], 4))
  }

  op <- par(mar = rep(0, 4))
  on.exit(par(op))
  plot(
    NA,
    xlim = xlim + c(-0.5, 0.5),
    ylim = ylim + c(-0.5, 0.5),
    asp = 1,
    xaxt = "n",
    yaxt = "n",
    ann = FALSE,
    bty = "n",
    xaxs = "i",
    yaxs = "i"
  )

  rasterImage(
    img,
    xleft = cols[1] - 0.5,
    xright = cols[2] + 0.5,
    ybottom = rows[1] - 0.5,
    ytop = rows[2] + 0.5,
    ...
  )
}


# Intent: TRUE if object is an Image with a C++ object behind it and pixels, on
# CPU or GPU. It never stops.
#' @title Test for an Image Object
#'
#' @description Tests whether the object is of class \code{\link{Image}}
#'
#' @param object Any R object.
#'
#' @return A logical indicating whether the object is of class
#'  \code{\link{Image}} (TRUE) or not (FALSE). An empty Image gives
#'  \code{FALSE}.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}, \code{\link{image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' isImage(balloon)
#'
#' @export
isImage <- function(object) {
  inherits(object, "Rcpp_Image") &&
    !isNullPointer(object) &&
    tryCatch(`_dimImage`(object)[2L], error = function(e) 0L) > 0L
}


# Intent: make an Image a GPU image in place and return it invisibly. It stops
# for anything that is not an Image.
#' @title Move an Image Between the CPU and the GPU
#'
#' @description \code{toGPU} copies the pixels of an \code{\link{Image}} object
#'  to GPU memory and removes them from CPU memory. \code{fromGPU} copies them
#'  back to CPU memory. Both functions change \code{x} in place.
#'
#' @param x An \code{\link{Image}} object.
#'
#' @details When OpenCL is not available, \code{toGPU} gives no error.
#'  \code{onGPU} then returns \code{TRUE}, but OpenCV runs the operations on the
#'  CPU. Both functions give a warning when the image is already on the
#'  requested device.
#'
#' @return \code{x}, invisibly.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}, \code{\link{image}}
#'
#' @examples
#' \dontrun{
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' toGPU(balloon)
#' fromGPU(balloon)
#' }
#'
#' @rdname toGPU
#' @export
toGPU <- function(x) {
  if (!isImage(x)) {
    stop("'x' must be an Image object.")
  }

  `_toGPU`(x)
  invisible(x)
}

# Intent: move an Image to the CPU in place and return it invisibly. It stops
# for anything that is not an Image.
#' @rdname toGPU
#' @export
fromGPU <- function(x) {
  if (!isImage(x)) {
    stop("'x' must be an Image object.")
  }

  `_fromGPU`(x)
  invisible(x)
}


# Intent: after a successful write, warn if the format of 'file' cannot keep the
# bit depths in 'depths'. The warning does not stop or undo the write.
# TIFF keeps every depth. Other formats keep only 8U for 2 or more images.
# HDR and PIC keep none: they change even 32F values.
warnDepthLoss <- function(file, depths) {
  all_depths <- c("8U", "8S", "16U", "16S", "32S", "32F", "64F")
  ext <- tolower(sub(".*\\.", "", file))
  kept <- if (ext %in% c("tif", "tiff")) {
    all_depths
  } else if (length(depths) > 1) {
    "8U"
  } else {
    switch(
      ext,
      png = ,
      pgm = ,
      ppm = ,
      pnm = ,
      pam = ,
      jp2 = c("8U", "16U"),
      jxl = c("8U", "16U", "32F"),
      hdr = ,
      pic = character(0),
      pfm = setdiff(all_depths, c("32S", "64F")),
      exr = "32F",
      "8U"
    )
  }

  if (!all(depths %in% kept)) {
    warning(
      "The file format cannot hold the bit depth of the image. ",
      "The saved values can differ from the image.",
      call. = FALSE
    )
  }
}


# Intent: after a successful write of a 4-channel image, warn if the format of
# 'file' cannot hold the 4th channel.
warnChannelLoss <- function(file, nchan) {
  if (nchan == 4 && grepl("\\.(jpg|jpeg|jpe|sr|ras|gif)$", tolower(file))) {
    warning(
      "The file format cannot hold the 4th channel of the image. ",
      "The saved image can differ from the image.",
      call. = FALSE
    )
  }
}


# Intent: write an Image (CPU or GPU) to the format that the extension of 'file'
# names, without changing the image. Replace an existing file only if asked and
# only if writing succeeds, keeping its permissions and a symbolic link to it.
# Warn when the format loses the bit depth or the 4th channel.
#' @title Image Output
#'
#' @description Writes the content of an \code{\link{Image}} object to a file.
#'
#' @param x An \code{\link{Image}} object.
#'
#' @param file A character string naming the path to a file.
#'
#' @param overwrite Should the file be overwritten if it already exists?
#'  (default: FALSE)
#'
#' @return Nothing useful. The function prints a message on success and stops
#'  with an error on failure.
#'
#' @note The function will guess the format of the output file using the file
#'  extension provided by the user. A warning is given if the file format cannot
#'  hold the bit depth or the 4th channel of the image. The file is still
#'  written. GIF keeps only fully transparent and fully opaque values. An
#'  existing file is replaced only if writing succeeds, and it keeps its
#'  permissions. If \code{file} is a symbolic link to an existing file, that
#'  file is replaced and the link stays.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}, \code{\link{image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' write.Image(balloon, tempfile(fileext = ".png"))
#'
#' @export
write.Image <- function(x, file, overwrite = FALSE) {
  if (!isImage(x)) {
    stop("'x' must be an Image object.")
  }

  if (!isString(file)) {
    stop("'file' must be one string that is not NA.")
  }

  if (!(isTRUE(overwrite) || isFALSE(overwrite))) {
    stop("'overwrite' must be TRUE or FALSE.")
  }

  file <- path.expand(file)

  if (file.exists(file) && !overwrite) {
    stop("'file' already exists. Set 'overwrite = TRUE' to replace it.")
  }

  if (!dir.exists(dirname(file))) {
    stop("The folder of 'file' does not exist.")
  }

  # Replace the file that a symbolic link points to, not the link
  target <- if (file.exists(file)) normalizePath(file) else file

  # OpenCV deletes its file when some writes fail: write next to 'target', with
  # the extension of 'file', and replace 'target' only on success
  tmp <- tempfile(
    "rvision",
    dirname(target),
    sub("^.*(?=\\.)", "", basename(file), perl = TRUE)
  )
  on.exit(unlink(tmp))

  written <- `_write`(x, tmp)

  if (written && file.exists(target)) {
    Sys.chmod(tmp, file.mode(target), use_umask = FALSE)
  }

  if (!written || !file.rename(tmp, target)) {
    stop(
      "The image could not be saved. Check that OpenCV can write the format of ",
      "'file' with bit depth ",
      bitdepth(x),
      " and ",
      nchan(x),
      " channel(s)."
    )
  }

  warnDepthLoss(file, bitdepth(x))
  warnChannelLoss(file, nchan(x))
  message("Image saved successfully.")
}


# Intent: dim() of an Image gives rows, columns and channels as integers, CPU or
# GPU. It stops for anything that is not an Image with a C++ object behind it.
#' @title Dimensions of an Image
#'
#' @description Retrieve the dimensions of an \code{\link{Image}} object.
#'  \code{nrow} and \code{ncol} use \code{dim} to return the number of rows and
#'  columns.
#'
#' @param x An \code{\link{Image}} object.
#'
#' @return An integer vector with 3 values corresponding to the number of rows,
#'  columns and channels of the image (in this order).
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}, \code{\link{image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' dim(balloon)
#'
#' @export
dim.Rcpp_Image <- function(x) {
  if (!inherits(x, "Rcpp_Image") || isNullPointer(x)) {
    stop("'x' must be an Image object that was not restored from a file.")
  }

  `_dimImage`(x)
}


# Intent: TRUE for an image stored as cv::UMat, FALSE for cv::Mat. It stops for
# anything that is not an Image with a C++ object behind it.
#' @title Check Whether an Image Is on the GPU
#'
#' @param x An \code{\link{Image}} object.
#'
#' @details \code{TRUE} does not guarantee that a GPU is used. When OpenCL is
#'  not available, OpenCV runs the operations on the CPU.
#'
#' @return \code{TRUE} if the image is on the GPU, otherwise \code{FALSE}.
#'
#' @export
onGPU <- function(x) {
  if (!inherits(x, "Rcpp_Image") || isNullPointer(x)) {
    stop("'x' must be an Image object that was not restored from a file.")
  }

  `_onGPU`(x)
}


# Intent: the number of channels of an Image as an integer, on CPU or GPU. It
# stops for anything that isImage() rejects.
#' @title The Number of Channels of an Image
#'
#' @description nchan returns the number of channels present in an
#'  \code{\link{Image}} object. Use \code{nrow} and \code{ncol} for the number
#'  of rows and columns.
#'
#' @param x An \code{\link{Image}} object.
#'
#' @return An integer.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link[=dim.Rcpp_Image]{dim}} which returns \emph{all}
#'  dimensions.
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' nrow(balloon)
#' ncol(balloon)
#' nchan(balloon)
#'
#' @export
nchan <- function(x) {
  if (!isImage(x)) {
    stop("'x' must be an Image object.")
  }

  `_nchan`(x)
}


# Intent: the depth of an Image as a string such as "8U", on CPU or GPU. It
# stops for anything that isImage() rejects.
#' @title The Bit Depth of an Image
#'
#' @description This function returns the bit depth of an \code{\link{Image}}
#'  object, that is the number of bits of information used to encode each
#'  channel of each pixel in an image.
#'
#' @param x An \code{\link{Image}} object.
#'
#' @return A character string indicating the bit depth of the image. It is one
#'  of the following:
#'  \describe{
#'   \item{8U:}{an image with a bit depth of 8 unsigned bits.}
#'   \item{8S:}{an image with a bit depth of 8 signed bits.}
#'   \item{16U:}{an image with a bit depth of 16 unsigned bits.}
#'   \item{16S:}{an image with a bit depth of 16 signed bits.}
#'   \item{32S:}{an image with a bit depth of 32 signed bits.}
#'   \item{32F:}{an image with a bit depth of 32 floating point bits.}
#'   \item{64F:}{an image with a bit depth of 64 floating point bits.}
#'  }
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}.
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' bitdepth(balloon)
#'
#' @export
bitdepth <- function(x) {
  if (!isImage(x)) {
    stop("'x' must be an Image object.")
  }

  `_depth`(x)
}


# Intent: all pixels of a CPU Image as a rows x columns x channels array of
# doubles. onGPU() rejects empty objects.
#' @title Convert Image to Array or Matrix
#'
#' @aliases as.matrix.Rcpp_Image
#'
#' @description \code{as.array} returns all pixels of an \code{\link{Image}}
#'  as an array, \code{as.matrix} those of a single-channel image as a matrix.
#'
#' @param x An \code{\link{Image}} object.
#'
#' @param ... Ignored.
#'
#' @return \code{as.array} returns an array with the same dimensions as the
#'  \code{\link{Image}} object. \code{as.matrix} returns a rows by columns
#'  matrix, and stops for an image with more than one channel.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}, \code{\link{matrix}}, \code{\link{array}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' balloon_arr <- as.array(balloon)
#' balloon_mat <- as.matrix(extractChannel(balloon, 1))
#'
#' @export
as.array.Rcpp_Image <- function(x, ...) {
  if (onGPU(x)) {
    stop(
      "'as.array' is not available when 'x' is on the GPU. ",
      "Call fromGPU() on 'x' first."
    )
  }

  `_toR`(x)
}

#' @export
as.matrix.Rcpp_Image <- function(x, ...) {
  # Intent: the pixels of a single-channel CPU Image as a rows x columns matrix
  # of doubles. onGPU() rejects empty objects.
  if (onGPU(x)) {
    stop(
      "'as.matrix' is not available when 'x' is on the GPU. ",
      "Call fromGPU() on 'x' first."
    )
  }

  if (nchan(x) != 1) {
    stop("'x' must have 1 channel. Use as.array() for more channels.")
  }

  out <- `_toR`(x)
  dim(out) <- dim(out)[1:2]
  out
}


# Intent: copy the pixels of an Image, so that a change to the copy does not
# change the original. "new" stays on the device of x. An existing target of the
# same shape keeps its own device, and nothing is returned.
#' @title Make a copy of an Image object
#'
#' @description \code{\link{Image}} objects are pointers toward C++ objects
#'  stored in memory. When copying an \code{\link{Image}} object using an
#'  assignment operator, this creates a copy of the pointer, but not a copy of
#'  the C++ object. Any operation on the copied \code{\link{Image}} object will
#'  therefore result in a modification of the original \code{\link{Image}}
#'  object.
#'  This function duplicates the original \code{\link{Image}} object instead,
#'  allowing safe operations on it while maintaining the integrity of the
#'  original \code{\link{Image}} object.
#'
#' @param x An \code{\link{Image}} object.
#'
#' @param target The location where the results should be stored. It can take 2
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast and will not replace the
#'    content of \code{image} but will replace that of \code{target}. Note that
#'    \code{target} must have the same dimensions, number of channels and bit
#'    depth as \code{x}, or an error is thrown.}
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
#' balloon_clone <- cloneImage(balloon)
#'
#' @export
cloneImage <- function(x, target = "new") {
  if (!isImage(x)) {
    stop("'x' must be an Image object.")
  }

  if (isImage(target)) {
    checkTarget(target, nrow(x), ncol(x), nchan(x), bitdepth(x))
    `_cloneImage`(x, target)
  } else if (identical(target, "new")) {
    out <- `_emptyImage`()
    `_cloneImage`(x, out)
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}


# Intent: return each channel of an Image (CPU or GPU) as an independent
# 1-channel image of the same size, depth and device, in stored order and named
# by channel count. The source does not change.
#' @title Split an Image into Separate Channels
#'
#' @description \code{splitChannels} returns a list of grayscale images
#'  corresponding to each of the channels (blue, green, red, or alpha) of an
#'  image.
#'
#' @param x An \code{\link{Image}} object.
#'
#' @return A list of single channel (grayscale) \code{\link{Image}} objects, on
#'  the same device (CPU or GPU) as \code{x}. The names are \code{I} for 1
#'  channel, \code{I1} and \code{I2} for 2, \code{B}, \code{G} and \code{R} for
#'  3, and \code{B}, \code{G}, \code{R} and \code{A} for 4.
#'
#' @note Color images are usually represented by 3 channels (possibly 4) in the
#'  following order: blue (1), green (2), red (3), and possibly alpha (4).
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{mergeChannels}}, \code{\link{Image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' balloon_chan <- splitChannels(balloon)
#'
#' @export
splitChannels <- function(x) {
  if (!isImage(x)) {
    stop("'x' must be an Image object.")
  }

  out <- `_split`(x)
  names(out) <- switch(
    nchan(x),
    "I",
    c("I1", "I2"),
    c("B", "G", "R"),
    c("B", "G", "R", "A"),
    NULL
  )
  out
}


# Intent: combine a list of Images of equal size, channel count, depth and device
# into one image of at most 4 channels, in list order, on that device, without
# changing the inputs. 'target' is "new" or a matching Image on the same device.
#' @title Merge Separate Channels into an Image
#'
#' @description \code{mergeChannels} returns an image from the combination of
#'  grayscale images corresponding to single channels (blue, green, red, or
#'  alpha).
#'
#' @param x A list of \code{\link{Image}} objects, usually single channel
#'  (grayscale) images such as the output of \code{\link{splitChannels}}, after
#'  each channel has been processed. All images must have the same dimensions
#'  (including the number of channels) and the same bit depth, and they must
#'  have 4 channels or fewer in total. All images, including \code{target}, must
#'  be on the same device (CPU or GPU).
#'
#' @param target The location where the results should be stored. It can take 2
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast but will replace the
#'    content of \code{target}. \code{target} must have the rows, columns and
#'    bit depth of the images in \code{x}, and their total number of channels.
#'    If it does not, an error is thrown.}
#'  }
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. It is on the GPU if the images in \code{x} are on the GPU. If
#'  \code{target} is an \code{\link{Image}} object, the function returns nothing
#'  and modifies that \code{\link{Image}} object in place.
#'
#' @note Color images are usually represented by 3 channels (possibly 4) in the
#'  following order: blue (1), green (2), red (3), and possibly alpha (4).
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{splitChannels}}, \code{\link{Image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' balloon_chan <- splitChannels(balloon)
#' balloon_merged <- mergeChannels(balloon_chan)
#'
#' @export
mergeChannels <- function(x, target = "new") {
  if (!is.list(x)) {
    stop("'x' must be a list of Image objects.")
  }

  if (length(x) == 0) {
    stop("'x' must contain at least one Image object.")
  }

  if (!all(sapply(x, isImage))) {
    stop("All elements of 'x' must be Image objects.")
  }

  if (length(unique(lapply(x, dim))) != 1) {
    stop("All images in 'x' must have the same dimensions.")
  }

  if (sum(sapply(x, nchan)) > 4) {
    stop("The images in 'x' must have 4 channels or fewer in total.")
  }

  if (length(unique(sapply(x, bitdepth))) > 1) {
    stop("All images in 'x' must have the same bit depth.")
  }

  devices <- c(sapply(x, onGPU), if (isImage(target)) onGPU(target))
  if (length(unique(devices)) > 1) {
    stop(
      "The images in 'x' and 'target' must all be on the same device ",
      "(CPU or GPU)."
    )
  }

  if (isImage(target)) {
    if (
      nrow(target) != nrow(x[[1]]) ||
        ncol(target) != ncol(x[[1]]) ||
        nchan(target) != sum(sapply(x, nchan))
    ) {
      stop(
        "'target' must have the rows and columns of the images in 'x', ",
        "and their total number of channels."
      )
    }
    if (bitdepth(target) != bitdepth(x[[1]])) {
      stop("'target' must have the same bit depth as the images in 'x'.")
    }
    `_merge`(x, target)
  } else if (identical(target, "new")) {
    out <- `_emptyImage`()
    if (onGPU(x[[1]])) {
      `_toGPU`(out)
    }
    `_merge`(x, out)
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}


# Intent: copy one channel of an Image (CPU or GPU), numbered from 1 in stored
# order, into a 1-channel image of the same size, depth and device, or into a
# matching 'target'. The source does not change.
#' @title Extract Single Channel from Image
#'
#' @description \code{extractChannel} extracts a single color channel from the
#'  source image.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param channel An integer specifying the index of the channel to extract.
#'
#' @param target The location where the results should be stored. It can take 2
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast and will not replace the
#'    content of \code{image} but will replace that of \code{target}.
#'    \code{target} must be a single-channel \code{\link{Image}} object with the
#'    same dimensions and bit depth as \code{image}, or an error is thrown.}
#'  }
#'
#' @return If \code{target="new"}, the function returns a single-channel
#'  \code{\link{Image}} object. It is on the GPU if \code{image} is on the GPU.
#'  If \code{target} is an \code{\link{Image}} object, the function returns
#'  nothing and modifies that \code{\link{Image}} object in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}, \code{\link{splitChannels}},
#'  \code{\link{mergeChannels}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' extractChannel(balloon, 2)
#'
#' @export
extractChannel <- function(image, channel, target = "new") {
  if (!isImage(image)) {
    stop("'image' must be an Image object.")
  }

  if (!isWhole(channel) || !(channel %in% 1:nchan(image))) {
    stop(
      "'channel' must be an integer between 1 and the number of channels of 'image'."
    )
  }

  if (isImage(target)) {
    checkTarget(target, nrow(image), ncol(image), 1, bitdepth(image))
    `_extractChannel`(image, channel - 1L, target)
  } else if (identical(target, "new")) {
    out <- zeros(nrow(image), ncol(image), 1, bitdepth(image))
    if (onGPU(image)) {
      toGPU(out)
    }
    `_extractChannel`(image, channel - 1L, out)
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}


# Intent: replace one channel of an Image, numbered from 1, with a 1-channel
# image of the same size and depth, in place. The two can be on different
# devices. The other channels and 'insert' do not change. Return nothing.
#' @title Insert Single Channel into Image
#'
#' @description \code{insertChannel} replaces one channel of \code{image} with a
#'  single-channel image.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param channel An integer specifying the index of the channel that will be
#'  replaced by \code{insert}
#'
#' @param insert A single-channel \code{\link{Image}} object with the same bit
#'  depth as \code{image}. It can be on a different device (CPU or GPU) than
#'  \code{image}.
#'
#' @return The function returns nothing and modifies \code{image} in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}, \code{\link{splitChannels}},
#'  \code{\link{mergeChannels}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' red <- extractChannel(balloon, 3)
#' insertChannel(balloon, 1, red)
#'
#' @export
insertChannel <- function(image, channel, insert) {
  if (!isImage(image)) {
    stop("'image' must be an Image object.")
  }

  if (!isWhole(channel) || !(channel %in% 1:nchan(image))) {
    stop(
      "'channel' must be an integer between 1 and the number of channels of 'image'."
    )
  }

  if (isImage(insert)) {
    if (nchan(insert) > 1) {
      stop("'insert' must be a single-channel Image object.")
    }

    if (bitdepth(insert) != bitdepth(image)) {
      stop("'insert' must have the same bit depth as 'image'.")
    }

    if (
      nrow(insert) != nrow(image) ||
        ncol(insert) != ncol(image)
    ) {
      stop("'insert' must have the same dimensions as 'image'.")
    }

    `_insertChannel`(image, channel - 1L, insert)
  } else {
    stop("'insert' must be an Image object.")
  }
}


#' @title Read a Multi-Page Image
#'
#' @description \code{readMulti} reads a multi-page image and returns a list of
#'  \code{\link{Image}} objects, each corresponding to a different page.
#'
#' @param x A character string naming the path to a multi-page image file.
#'
#' @return A list of \code{\link{Image}} objects.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon <- readMulti(system.file("sample_img/multipage.tif",
#'                                  package = "Rvision"))
#'
#' @export
readMulti <- function(x) {
  if (!isString(x)) {
    stop("'x' must be one string that is not NA.")
  }

  x <- path.expand(x)

  if (!file.exists(x)) {
    stop("'x' must be the path to an existing file.")
  }

  out <- `_readMulti`(x)

  if (length(out) == 0) {
    stop(
      "Could not read 'x' as a multi-page image. ",
      "Check that the file is a valid multi-page image such as a TIFF."
    )
  }

  lapply(out, checkFileDepth, arg = "x")
}


#' @title Write a Multi-Page Image
#'
#' @description \code{writeMulti} writes a list of \code{\link{Image}} objects
#'  to a multi-page image.
#'
#' @param x A character string naming the path to a multi-page image file.
#'
#' @param img_list A list of \code{\link{Image}} objects. All images must be on
#'  the CPU. Call \code{fromGPU()} on an image that is on the GPU before
#'  writing it.
#'
#' @param overwrite Should the file be overwritten if it already exists?
#'  (default: FALSE)
#'
#' @return A message indicating whether writing was successful or not.
#'
#' @note A warning is given if the file format cannot hold the bit depth of an
#'  image. The file is still written.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon <- readMulti(system.file("sample_img/multipage.tif",
#'                                  package = "Rvision"))
#' writeMulti(tempfile(fileext = ".tiff"), balloon)
#'
#'
#' @export
writeMulti <- function(x, img_list, overwrite = FALSE) {
  if (!isString(x)) {
    stop("'x' must be one string that is not NA.")
  }

  x <- path.expand(x)

  if (file.exists(x) && !overwrite) {
    stop("'x' already exists. Set 'overwrite = TRUE' to replace it.")
  }

  if (!all(sapply(img_list, isImage))) {
    stop("All elements of 'img_list' must be Image objects.")
  }

  if (any(vapply(img_list, function(img) onGPU(img), logical(1)))) {
    stop(
      "'img_list' contains an image on the GPU. ",
      "Call fromGPU() on each image before writing."
    )
  }

  if (!dir.exists(dirname(x))) {
    stop("The folder of 'x' does not exist.")
  }

  out <- `_writeMulti`(x, img_list)

  if (!out) {
    stop(
      "The images could not be saved. Check that OpenCV can write the format of 'x' ",
      "with bit depth ",
      toString(unique(vapply(img_list, bitdepth, character(1)))),
      " and ",
      toString(unique(vapply(img_list, nchan, numeric(1)))),
      " channel(s)."
    )
  }

  warnDepthLoss(x, vapply(img_list, bitdepth, character(1)))
  message("Image saved successfully.")
}


# Intent: the values of the pixels at (x, y) of a CPU Image, one column per
# point, rows named by channel. It stops for coordinates outside the image.
#' @title Return Pixel Value at Specified Locations
#'
#' @description \code{pget} returns the values of the pixels at the specified x
#'  and y coordinates in the image.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param x A vector of x locations (columns) in the image, counted from 1 at
#'  the left. The values must be whole numbers and must not be \code{NA}.
#'
#' @param y A vector of y locations (rows) in the image, counted from 1 at the
#'  bottom. The values must be whole numbers and must not be \code{NA}.
#'
#' @return A matrix with one row for each channel of the image (for example
#'  blue, green and red) and one column for each pair of x/y coordinates.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' pget(balloon, c(1, 100, 200), c(200, 100, 1))
#'
#' @export
pget <- function(image, x, y) {
  if (!isImage(image)) {
    stop("'image' must be an Image object.")
  }

  if (onGPU(image)) {
    stop(
      "'pget' is not available when 'image' is on the GPU. ",
      "Call fromGPU() on 'image' first."
    )
  }

  # a logical NA passes here and gets the NA message below
  if (!(is.numeric(x) || anyNA(x)) || !(is.numeric(y) || anyNA(y))) {
    stop("'x' and 'y' must be numeric.")
  }

  if (length(x) != length(y) || !is.vector(x) || !is.vector(y)) {
    stop("'x' and 'y' must be vectors of the same length.")
  }

  if (anyNA(x) || anyNA(y)) {
    stop("'x' and 'y' must not contain NA.")
  }

  if (any(x != round(x)) || any(y != round(y))) {
    stop("'x' and 'y' must be whole numbers.")
  }

  if (
    length(x) > 0 &&
      (max(x) > ncol(image) ||
        max(y) > nrow(image) ||
        min(x) < 1 ||
        min(y) < 1)
  ) {
    stop(
      "'x' must be between 1 and ncol('image'). ",
      "'y' must be between 1 and nrow('image')."
    )
  }

  out <- `_pget`(image, x, y)
  rownames(out) <- switch(
    nchan(image),
    "I",
    c("I1", "I2"),
    c("B", "G", "R"),
    c("B", "G", "R", "A"),
    NA
  )
  out
}


# Intent: set the pixels at (x, y) of a CPU Image to an R color or to the values
# of a channel x point matrix. It stops for coordinates outside the image.
#' @title Set Pixel Value at Specified Locations
#'
#' @description \code{pset} sets the values of the pixels at the specified x
#'  and y coordinates in the image.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param x A vector of x locations (columns) in the image, counted from 1 at
#'  the left. The values must be whole numbers and must not be \code{NA}.
#'
#' @param y A vector of y locations (rows) in the image, counted from 1 at the
#'  bottom. The values must be whole numbers and must not be \code{NA}.
#'
#' @param color A value or vector of any kind of R color specification
#'  compatible with \code{\link{col2bgr}}. The number of colors must divide the
#'  number of points. It can also be a matrix with the same
#'  number of
#'  columns as the number of elements in \code{x} and the same number of rows as
#'  the number of channels in \code{image}.
#'
#' @inheritParams col2bgr scale
#' @inheritSection col2bgr Image colors
#'
#' @details A numeric or logical color matrix supplies channel values
#'  directly. Its values are not scaled, and it does not produce color-loss
#'  warnings. \code{NA} is accepted only by 32F and 64F images.
#'
#' @return This functions returns nothing and changes the values of the pixels
#'  in \code{image} in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' pset(balloon, 1:100, 200:101, "red")
#'
#' @export
pset <- function(image, x, y, color, scale = TRUE) {
  invisible({
    if (!isImage(image)) {
      stop("'image' must be an Image object.")
    }

    if (onGPU(image)) {
      stop(
        "'pset' is not available when 'image' is on the GPU. ",
        "Call fromGPU() on 'image' first."
      )
    }

    # a logical NA passes here and gets the NA message below
    if (!(is.numeric(x) || anyNA(x)) || !(is.numeric(y) || anyNA(y))) {
      stop("'x' and 'y' must be numeric.")
    }

    if (length(x) != length(y) || !is.vector(x) || !is.vector(y)) {
      stop("'x' and 'y' must be vectors of the same length.")
    }

    if (anyNA(x) || anyNA(y)) {
      stop("'x' and 'y' must not contain NA.")
    }

    if (any(x != round(x)) || any(y != round(y))) {
      stop("'x' and 'y' must be whole numbers.")
    }

    if (
      length(x) > 0 &&
        (max(x) > ncol(image) ||
          max(y) > nrow(image) ||
          min(x) < 1 ||
          min(y) < 1)
    ) {
      stop(
        "'x' must be between 1 and ncol('image'). ",
        "'y' must be between 1 and nrow('image')."
      )
    }

    if (!is.logical(scale) || length(scale) != 1 || is.na(scale)) {
      stop("'scale' must be TRUE or FALSE.")
    }

    if (is.matrix(color)) {
      if (!(is.numeric(color) || is.logical(color))) {
        stop("'color' must be numeric or logical when it is a matrix.")
      }

      if (ncol(color) != length(x)) {
        stop(
          "The number of columns of 'color' should be equal to the length of 'x'."
        )
      }

      if (nrow(color) != nchan(image)) {
        stop(
          "The number of rows of 'color' should be equal to the number of channels of 'image'."
        )
      }

      if (anyNA(color) && !(bitdepth(image) %in% c("32F", "64F"))) {
        stop("'color' must not contain NA or NaN for an integer bit depth.")
      }
    } else {
      if (
        length(x) > 0 &&
          (length(color) == 0 || length(x) %% length(color) != 0)
      ) {
        stop(
          "'color' must have at least 1 value, and its length must divide ",
          "the number of points."
        )
      }

      cr <- rep_len(color, length(x))
      u <- unique(cr)
      color <- col2bgr(
        u,
        alpha = nchan(image) == 4,
        scale = scale,
        image = image
      )[,
        match(cr, u),
        drop = FALSE
      ]
    }

    `_pset`(image, x, y, color)
  })
}


# Intent: index a CPU Image like a rows x columns x channels array. onGPU()
# rejects empty objects.
#' @title Extract or Replace Parts of an Image
#'
#' @description Operators acting on \code{\link{Image}} objects to extract or
#'  replace parts.
#'
#' @aliases [.Rcpp_Image [<-.Rcpp_Image
#'
#' @method [ Rcpp_Image
#'
#' @param x An \code{\link{Image}} object.
#'
#' @param i,j Indices specifying elements to extract or replace. Indices are
#'  numeric vectors which values are coerced to integer as by
#'  \code{\link{as.integer}} (and hence truncated towards zero) or logical
#'  vectors which are recycled if necessary to match the dimensions of the
#'  image.
#'  \code{i} counts rows from the bottom of the image, and \code{j} counts
#'  columns from the left. A single index differs between the two. In
#'  \code{x[i]}, \code{i} counts the elements of the array, over all channels.
#'  In \code{x[i] <- value}, \code{i} counts pixels, down each column, and sets
#'  all channels of the pixel.
#'
#' @param ... Other arguments passed to \code{\link{[}} when extracting parts.
#'  In this case, the function treat that image as an R array and will
#'  accept/require the same arguments.
#'
#' @param value A numeric or logical vector or matrix of raw channel values.
#'  Values use BGR order (blue, green, red, then alpha) for the channels
#'  present in \code{x}. Values are not scaled to the image's bit depth.
#'  R color specifications are not accepted. Use \code{\link{pset}} to
#'  convert and optionally scale R colors. The length of \code{value} must
#'  divide the number of values to set. \code{NA} is accepted only by 32F and
#'  64F images.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}, \code{\link{col2bgr}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' balloon[1:100, 1:100, ]
#' balloon[1:100, 1:100] <- col2bgr(c("red", "green", "blue", "yellow"))
#'
#' @export
`[.Rcpp_Image` <- function(x, ...) {
  if (onGPU(x)) {
    stop(
      "'[' is not available when 'x' is on the GPU. ",
      "Call fromGPU() on 'x' first."
    )
  }

  `_toR`(x)[...]
}


# Intent: set pixels of a CPU Image in place. It stops if 'value' does not divide
# the number of values, or has NA in an integer depth.
#' @title Extract or Replace Parts of an Image
#' @rdname sub-.Rcpp_Image
#' @method [<- Rcpp_Image
#' @export
`[<-.Rcpp_Image` <- function(x, i = NULL, j = NULL, value) {
  if (!isImage(x)) {
    stop("'x' must be an Image object.")
  }

  if (onGPU(x)) {
    stop(
      "Setting pixels is not available when 'x' is on the GPU. ",
      "Call fromGPU() on 'x' first."
    )
  }

  if (nargs() == 3) {
    if (missing(i)) {
      i <- 1:nrow(x)
      j <- 1:ncol(x)
      pixel <- expand.grid(row = i, column = j)
    } else {
      if (is.matrix(i) && !is.logical(i) && ncol(i) > 1) {
        stop(
          "'i' must be a vector or a matrix with 1 column of linear indices. ",
          "Use x[i, j] to give rows and columns."
        )
      }

      if (is.logical(i)) {
        i <- which(rep_len(i, prod(dim(x)[1:2])))
      }

      if (anyNA(i)) {
        stop("'i' must not contain NA.")
      }

      if (any(i < 1 | i > prod(dim(x)[1:2]))) {
        stop("'i' must be between 1 and nrow('x') * ncol('x').")
      }

      pixel <- data.frame(
        row = ((i - 1) %% nrow(x)) + 1,
        column = floor((i - 1) / nrow(x)) + 1
      )
    }
  } else {
    if (missing(j)) {
      j <- 1:ncol(x)
    }

    if (missing(i)) {
      i <- 1:nrow(x)
    }

    if (is.logical(i)) {
      i <- which(rep_len(i, nrow(x)))
    }

    if (is.logical(j)) {
      j <- which(rep_len(j, ncol(x)))
    }

    if (anyNA(i) || anyNA(j)) {
      stop("'i' and 'j' must not contain NA.")
    }

    if (any(i < 1 | i > nrow(x)) || any(j < 1 | j > ncol(x))) {
      stop(
        "'i' must be between 1 and nrow('x'). ",
        "'j' must be between 1 and ncol('x')."
      )
    }

    pixel <- expand.grid(row = i, column = j)
  }

  if (!(is.numeric(value) || is.logical(value))) {
    stop("'value' must be numeric or logical.")
  }

  total <- as.double(nchan(x)) * nrow(pixel)
  if (total > 0 && (length(value) == 0 || total %% length(value) != 0)) {
    stop(
      "The length of 'value' must be at least 1 and must divide the number ",
      "of values to set (", format(total, scientific = FALSE), ")."
    )
  }

  if (anyNA(value) && !(bitdepth(x) %in% c("32F", "64F"))) {
    stop("'value' must not contain NA or NaN for an integer bit depth.")
  }

  color <- matrix(value, nrow = nchan(x), ncol = nrow(pixel))

  `_pset`(x, pixel$column, pixel$row, color)
  x
}


# Intent: add a border of whole-number widths around an Image, without changing
# its pixels, bit depth or channels. border_type says how the new pixels are
# filled, and border_color applies to "constant" only. A new image stays on the
# device of the source. A size above the memory limit stops with an error.
#' @title Add Border to Image
#'
#' @description \code{border} adds a border to an image. An error is thrown if
#'  the image is larger than the limit given by \code{mem.maxVSize()}.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param top,bottom,left,right The width in pixels of the border on each side
#'  of the image. Each value must be a finite whole number from 0 to
#'  2147483647. By default, \code{bottom}, \code{left} and \code{right} are
#'  set to the same value as \code{top}. The resulting image dimensions must
#'  not exceed 2147483647.
#'
#' @param border_type A character string indicating the extrapolation method to
#'  use when filling empty pixels created during the transformation. It can be
#'  any of the following:
#'  \describe{
#'   \item{"constant" (the default):}{
#'    \code{iiiiii|abcdefgh|iiiiii} with \code{i}
#'    specified by \code{border_color}.}
#'   \item{"replicate":}{\code{aaaaaa|abcdefgh|hhhhhh}.}
#'   \item{"reflect":}{\code{fedcba|abcdefgh|hgfedc}.}
#'   \item{"wrap":}{\code{cdefgh|abcdefgh|abcdef}.}
#'   \item{"reflect_101":}{\code{gfedcb|abcdefgh|gfedcb}.}
#'  }
#'
#' @param border_color A single R color specification compatible with
#'  \code{\link{col2bgr}} representing the color of the border (default:
#'  "black"). For an image with 4 channels, the border is opaque, unless the
#'  color has an alpha value (for example "transparent" or "#FF000080").
#'
#' @inheritParams col2bgr scale
#' @inheritSection col2bgr Image colors
#'
#' @param target The location where the results should be stored. It can take 3
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{"self":}{the results are stored back into \code{image} (faster but
#'    destructive). \code{image} will be resized accordingly.}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast and will not replace the
#'    content of \code{image} but will replace that of \code{target}.
#'    \code{target} must have the dimensions of the bordered image, and the
#'    number of channels and bit depth of \code{image}, or an error is thrown.}
#'  }
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. It is on the GPU if \code{image} is on the GPU. If
#'  \code{target="self"}, the function returns nothing and modifies \code{image}
#'  in place. If \code{target} is an \code{\link{Image}} object, the function
#'  returns nothing and modifies that \code{\link{Image}} object in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' balloon_border <- border(balloon, 10)
#'
#' @export
border <- function(
  image,
  top,
  bottom = top,
  left = top,
  right = top,
  border_type = "constant",
  border_color = "black",
  target = "new",
  scale = TRUE
) {
  if (!isImage(image)) {
    stop("'image' must be an Image object.")
  }

  border_types <- c(
    "constant",
    "replicate",
    "reflect",
    "wrap",
    "reflect_101"
  )
  border_vals <- 0:4
  if (!isString(border_type) || !(border_type %in% border_types)) {
    stop(
      "'border_type' must be one of: ",
      toString(border_types),
      "."
    )
  }

  sides <- list(top, bottom, left, right)
  if (!all(vapply(sides, isWhole, NA)) || any(unlist(sides) < 0)) {
    stop(
      "'top', 'bottom', 'left' and 'right' must be finite whole numbers ",
      "from 0 to 2147483647."
    )
  }

  if (
    as.double(nrow(image)) + top + bottom > .Machine$integer.max ||
      as.double(ncol(image)) + left + right > .Machine$integer.max
  ) {
    stop("The dimensions of the bordered image must not exceed 2147483647.")
  }

  checkImageSize(
    as.double(nrow(image)) + top + bottom,
    as.double(ncol(image)) + left + right,
    nchan(image),
    bitdepth(image),
    "'top', 'bottom', 'left' and 'right'"
  )

  if (length(border_color) != 1) {
    stop("'border_color' must be a single color.")
  }

  if (isImage(target)) {
    checkTarget(
      target,
      nrow(image) + top + bottom,
      ncol(image) + left + right,
      nchan(image),
      bitdepth(image)
    )

    `_copyMakeBorder`(
      image,
      top,
      bottom,
      left,
      right,
      border_vals[border_type == border_types],
      col2bgr(
        border_color,
        alpha = nchan(image) == 4,
        scale = scale,
        image = image
      ),
      target
    )
  } else if (identical(target, "self")) {
    `_copyMakeBorder`(
      image,
      top,
      bottom,
      left,
      right,
      border_vals[border_type == border_types],
      col2bgr(
        border_color,
        alpha = nchan(image) == 4,
        scale = scale,
        image = image
      ),
      image
    )
  } else if (identical(target, "new")) {
    out <- `_emptyImage`()
    if (onGPU(image)) {
      `_toGPU`(out)
    }
    `_copyMakeBorder`(
      image,
      top,
      bottom,
      left,
      right,
      border_vals[border_type == border_types],
      col2bgr(
        border_color,
        alpha = nchan(image) == 4,
        scale = scale,
        image = image
      ),
      out
    )
    out
  } else {
    stop("'target' must be an Image object, \"self\" or \"new\".")
  }
}


# Intent: copy a rectangle of an Image into a new image or into target. x and y
# name its bottom-left corner, counted from 1 with y upward. The rectangle must
# be inside the image. The copy is independent, and a new image stays on the
# device of the source.
#' @title Extract Subimage
#'
#' @description \code{subImage} extracts a portion of an \code{\link{Image}} and
#'  returns it as an \code{\link{Image}} object.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param x,y The coordinates of the bottom-left corner of the subimage within
#'  the original image. The values must be finite whole numbers.
#'
#' @param width The width of the subimage, a finite whole number from 1 to
#'  2147483647. If \code{target} is an \code{\link{Image}} object, it can be
#'  omitted, and it is then the width of \code{target}.
#'
#' @param height The height of the subimage, a finite whole number from 1 to
#'  2147483647. If \code{target} is an \code{\link{Image}} object, it can be
#'  omitted, and it is then the height of \code{target}.
#'
#' @param target The location where the results should be stored. It can take 2
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast but will replace the
#'    content of \code{target}. \code{target} must have the number of channels
#'    and bit depth of \code{image}, and the rows and columns given by
#'    \code{height} and \code{width}, or an error is thrown.}
#'  }
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. It is on the GPU if \code{image} is on the GPU. If \code{target} is
#'  an \code{\link{Image}} object, the function returns nothing and modifies
#'  that \code{\link{Image}} object in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' balloon_sub <- subImage(balloon, 290, 170, 150, 150)
#'
#' @export
subImage <- function(image, x, y, width, height, target = "new") {
  if (!isImage(image)) {
    stop("'image' must be an Image object.")
  }

  if (isImage(target)) {
    if (missing(width)) {
      width <- ncol(target)
    }
    if (missing(height)) {
      height <- nrow(target)
    }
  }

  if (!isWhole(width) || width < 1 || !isWhole(height) || height < 1) {
    stop(
      "'width' and 'height' must be finite whole numbers ",
      "between 1 and 2147483647."
    )
  }

  if (!isWhole(x) || !isWhole(y)) {
    stop("'x' and 'y' must be finite whole numbers.")
  }

  # written so that integer arguments cannot overflow
  if (
    y < 1 ||
      x < 1 ||
      y - 1 > nrow(image) - height ||
      x - 1 > ncol(image) - width
  ) {
    stop(
      "The region set by 'x', 'y', 'width' and 'height' must be inside ",
      "'image'."
    )
  }

  if (isImage(target)) {
    checkTarget(target, height, width, nchan(image), bitdepth(image))
    `_subimage`(image, x, y, width, height, target)
  } else if (identical(target, "new")) {
    # OpenCV allocates the result, but it must already be on the right device
    out <- `_emptyImage`()
    if (onGPU(image)) {
      `_toGPU`(out)
    }
    `_subimage`(image, x, y, width, height, out)
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}


# Intent: a new CPU Image of zeros. It stops, naming the argument, for an invalid
# size, channel count or depth, or a size above the memory limit.
#' @title Create a Zero-Filled Image
#'
#' @description \code{zeros} creates an \code{\link{Image}} object filled with
#'  zeros. An error is thrown if the image is larger than the limit given by
#'  \code{mem.maxVSize()}.
#'
#' @param nrow A single finite whole number between 1 and 2147483647,
#'  giving the number of rows.
#'
#' @param ncol A single finite whole number between 1 and 2147483647,
#'  giving the number of columns.
#'
#' @param nchan An integer indicating the desired number of channels for the
#'  image.
#'
#' @param bitdepth A string indicating the desired bit depth for the image.
#'  Options are "8U" (the default), "8S", "16U", "16S", "32S", "32F", and "64F".
#'
#' @return An \code{\link{Image}} object.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}, \code{\link{ones}}
#'
#' @examples
#' zero <- zeros(100, 100)
#'
#' @export
zeros <- function(nrow, ncol, nchan = 3, bitdepth = "8U") {
  if (anyNA(nrow) || anyNA(ncol)) {
    stop("'nrow' and 'ncol' must not contain NA.")
  }

  if (
    length(nrow) != 1 ||
      length(ncol) != 1 ||
      !is.numeric(nrow) ||
      !is.numeric(ncol) ||
      is.complex(nrow) ||
      is.complex(ncol)
  ) {
    stop("'nrow' and 'ncol' must each be a single real number.")
  }

  if (any(nrow < 0) || any(ncol < 0)) {
    stop("'nrow' and 'ncol' must not be negative.")
  }

  sizes <- c(nrow, ncol)
  if (
    any(
      !is.finite(sizes) |
        sizes %% 1 != 0 |
        sizes < 1 |
        sizes > .Machine$integer.max
    )
  ) {
    stop(
      "'nrow' and 'ncol' must be finite whole numbers ",
      "between 1 and 2147483647."
    )
  }

  if (!(is.numeric(nchan) && length(nchan) == 1 && nchan %in% 1:4)) {
    stop("'nchan' must be 1, 2, 3 or 4.")
  }

  bitdepths <- c("8U", "8S", "16U", "16S", "32S", "32F", "64F")
  if (!(isString(bitdepth) && bitdepth %in% bitdepths)) {
    stop("'bitdepth' must be one of: ", toString(bitdepths), ".")
  }

  checkImageSize(
    nrow,
    ncol,
    nchan,
    bitdepth,
    "'nrow', 'ncol', 'nchan' and 'bitdepth'"
  )

  `_zeros`(nrow, ncol, bitdepth, nchan)
}


#' @title Create a One-Filled Image
#'
#' @description \code{ones} creates an \code{\link{Image}} object filled with
#'  ones. An error is thrown if the image is larger than the limit given by
#'  \code{mem.maxVSize()}.
#'
#' @param nrow A single finite whole number between 1 and 2147483647,
#'  giving the number of rows.
#'
#' @param ncol A single finite whole number between 1 and 2147483647,
#'  giving the number of columns.
#'
#' @param nchan An integer indicating the desired number of channels for the
#'  image.
#'
#' @param bitdepth A string indicating the desired bit depth for the image.
#'  Options are "8U" (the default), "8S", "16U", "16S", "32S", "32F", and "64F".
#'
#' @return An \code{\link{Image}} object.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}, \code{\link{zeros}}
#'
#' @examples
#' one <- ones(100, 100)
#'
#' @export
ones <- function(nrow, ncol, nchan = 3, bitdepth = "8U") {
  if (anyNA(nrow) || anyNA(ncol)) {
    stop("'nrow' and 'ncol' must not contain NA.")
  }

  if (
    length(nrow) != 1 ||
      length(ncol) != 1 ||
      !is.numeric(nrow) ||
      !is.numeric(ncol) ||
      is.complex(nrow) ||
      is.complex(ncol)
  ) {
    stop("'nrow' and 'ncol' must each be a single real number.")
  }

  if (any(nrow < 0) || any(ncol < 0)) {
    stop("'nrow' and 'ncol' must not be negative.")
  }

  sizes <- c(nrow, ncol)
  if (
    any(
      !is.finite(sizes) |
        sizes %% 1 != 0 |
        sizes < 1 |
        sizes > .Machine$integer.max
    )
  ) {
    stop(
      "'nrow' and 'ncol' must be finite whole numbers ",
      "between 1 and 2147483647."
    )
  }

  if (!(is.numeric(nchan) && length(nchan) == 1 && nchan %in% 1:4)) {
    stop("'nchan' must be 1, 2, 3 or 4.")
  }

  bitdepths <- c("8U", "8S", "16U", "16S", "32S", "32F", "64F")
  if (!(length(bitdepth) == 1 && bitdepth %in% bitdepths)) {
    stop("'bitdepth' must be one of: ", toString(bitdepths), ".")
  }

  checkImageSize(
    nrow,
    ncol,
    nchan,
    bitdepth,
    "'nrow', 'ncol', 'nchan' and 'bitdepth'"
  )

  out <- `_zeros`(nrow, ncol, bitdepth, nchan)
  add(out, 1, "self")
  out
}


#' @title Repeat Image
#'
#' @description \code{tile} duplicates an \code{\link{Image}} object one or more
#'  times along each of its two axes. An error is thrown if the image is larger
#'  than the limit given by \code{mem.maxVSize()}.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param ny A non-zero, positive integer specifying how many times the image is
#'  repeated along the vertical axis. The default is 1.
#'
#' @param nx A non-zero, positive integer specifying how many times the image is
#'  repeated along the horizontal axis. The default is 1.
#'
#' @param target The location where the results should be stored. It can take 2
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast and will not replace the
#'    content of \code{image} but will replace that of \code{target}.
#'    \code{target} must have \code{ny} times the rows and \code{nx} times the
#'    columns of \code{image}, with the same number of channels and bit depth,
#'    or an error is thrown.}
#'  }
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. It is on the GPU if \code{image} is on the GPU. If \code{target} is
#'  an \code{\link{Image}} object, the function returns nothing and modifies
#'  that \code{\link{Image}} object in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}, \code{\link{reduce}}
#'
#' @examples
#' rnd <- zeros(360, 1, 1)
#' randu(rnd)
#' rnd_tiled <- tile(rnd, 1, 640)
#'
#' @export
tile <- function(image, ny = 1, nx = 1, target = "new") {
  if (!isImage(image)) {
    stop("'image' must be an Image object.")
  }

  if (
    length(ny) != 1 ||
      length(nx) != 1 ||
      !is.finite(ny) ||
      !is.finite(nx) ||
      (ny %% 1) != 0 ||
      (nx %% 1) != 0 ||
      ny < 1 ||
      nx < 1
  ) {
    stop("'ny' and 'nx' must be single, finite, positive whole numbers.")
  }

  if (
    as.double(nrow(image)) * ny > .Machine$integer.max ||
      as.double(ncol(image)) * nx > .Machine$integer.max
  ) {
    stop("'ny' and 'nx' must not give more than 2147483647 rows or columns.")
  }
  checkImageSize(
    nrow(image) * ny,
    ncol(image) * nx,
    nchan(image),
    bitdepth(image),
    "'ny' and 'nx'"
  )

  if (isImage(target)) {
    if (identical(image, target)) {
      stop("'image' and 'target' cannot be the same Image object.")
    }

    checkTarget(
      target,
      nrow(image) * ny,
      ncol(image) * nx,
      nchan(image),
      bitdepth(image)
    )
    `_repeat`(image, ny, nx, target)
  } else if (identical(target, "new")) {
    out <- zeros(
      nrow(image) * ny,
      ncol(image) * nx,
      nchan(image),
      bitdepth(image)
    )
    if (onGPU(image)) {
      toGPU(out)
    }
    `_repeat`(image, ny, nx, out)
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}


#' @title Random Uniform Image
#'
#' @description \code{randu} replaces the content of an \code{\link{Image}}
#'  object with uniformly-distributed random pixel values.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param low A vector indicating the inclusive lower boundary of the generated
#'  random numbers. It can have as many elements as the number of channels in
#'  the image. If it has less elements than the number of channels, it is
#'  recycled to match the number of channels. If it has more elements than the
#'  number of channels, the extra elements are ignored without warning (default:
#'  0).
#'
#' @param high A vector indicating the exclusive upper boundary of the generated
#'  random numbers. It can have as many elements as the number of channels in
#'  the image. If it has less elements than the number of channels, it is
#'  recycled to match the number of channels. If it has more elements than the
#'  number of channels, the extra elements are ignored without warning (default:
#'  256).
#'
#' @return This function returns nothing and modifies image in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}, \code{\link{randn}}
#'
#' @examples
#' rnd <- zeros(100, 100)
#' randu(rnd)
#'
#' @export
randu <- function(image, low = 0, high = 256) {
  if (!isImage(image)) {
    stop("'image' must be an Image object.")
  }

  if (!is.numeric(low) || !length(low) || !all(is.finite(low))) {
    stop("'low' must be a numeric vector of finite values.")
  }

  if (!is.numeric(high) || !length(high) || !all(is.finite(high))) {
    stop("'high' must be a numeric vector of finite values.")
  }

  low <- rep(low, length.out = nchan(image))
  high <- rep(high, length.out = nchan(image))

  if (!all(low < high)) {
    stop("'low' must be smaller than 'high' in every channel.")
  }

  `_randu`(image, low, high)
}


#' @title Random Normal Image
#'
#' @description \code{randn} replaces the content of an \code{\link{Image}}
#'  object with normally-distributed random pixel values.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param mean A vector indicating the mean value (expectation) of the generated
#'  random numbers. It can have as many elements as the number of channels in
#'  the image. If it has less elements than the number of channels, it is
#'  recycled to match the number of channels. If it has more elements than the
#'  number of channels, the extra elements are ignored without warning (default:
#'  127).
#'
#' @param sd A vector indicating the standard deviation  of the generated
#'  random numbers. It can have as many elements as the number of channels in
#'  the image. If it has less elements than the number of channels, it is
#'  recycled to match the number of channels. If it has more elements than the
#'  number of channels, the extra elements are ignored without warning (default:
#'  1).
#'
#' @return This function returns nothing and modifies image in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}, \code{\link{randu}}
#'
#' @examples
#' rnd <- zeros(100, 100)
#' randn(rnd)
#'
#' @export
randn <- function(image, mean = 127, sd = 1) {
  if (!isImage(image)) {
    stop("'image' must be an Image object.")
  }

  if (!is.numeric(mean) || !length(mean) || !all(is.finite(mean))) {
    stop("'mean' must be a numeric vector of finite values.")
  }

  if (!is.numeric(sd) || !length(sd) || !all(is.finite(sd)) || any(sd < 0)) {
    stop("'sd' must be a numeric vector of finite, non-negative values.")
  }

  `_randn`(
    image,
    rep(mean, length.out = nchan(image)),
    rep(sd, length.out = nchan(image))
  )
}


#' @title Read HIS Image from Varex Imaging X-ray Panels
#'
#' @description \code{readHIS} reads HIS binary files produced by the X-ray
#'  panels from Varex Imaging and returns \code{\link{Image}} objects that can
#'  be processed by this package.
#'
#' @param x A character string naming the path to a HIS binary image file.
#'
#' @return A 16U grayscale \code{\link{Image}} object.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' img <- readHIS(system.file("sample_img/sample.his", package = "Rvision"))
#'
#' @export
readHIS <- function(x) {
  if (!isString(x)) {
    stop("'x' must be one string that is not NA.")
  }

  x <- path.expand(x)

  if (!file.exists(x)) {
    stop("'x' must be the path to an existing file.")
  }

  header <- readBin(x, "integer", n = 10, size = 2, signed = FALSE)
  if (
    length(header) < 10 ||
      file.size(x) < 68 + header[6] + 2 * header[9] * header[10]
  ) {
    stop(
      "'x' must be the path to a complete HIS file: the file is shorter than its header states."
    )
  }

  `_readHIS`(x)
}
