#' @title An S4 Class Containing an OpenCV Video
#'
#' @name Video-class
#'
#' @aliases Rcpp_Video Video
#'
#' @docType class
#'
#' @description A \code{Video} object contains an \href{http://opencv.org/}{OpenCV}
#'  video that originates from a video file.
#'
#' @slot dim,ncol,nrow Functions returning the dimensions of the object.
#'
#' @slot nframes Function returning the number of frames in the object.
#'
#' @slot codec Function returning the codec of the object.
#'
#' @slot fps Function returning the frame rate of the object.
#'
#' @slot frame Function returning the index of the frame to be read next.
#'
#' @slot isOpened Function to check the status of the video stream.
#'
#' @slot release Function to release the object from memory.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{video}}, \code{\link{queue}}

#' @title Create an Object of Class \code{Video}
#'
#' @description Function for creating \code{\link{Video}} objects from video
#'  files.
#'
#' @param filename An character string corresponding to the path to a video file.
#'
#' @param api A character string corresponding to the API to use for reading the
#'  video from the file (see Note; default: "ANY").
#'
#' @return A \code{\link{Video}} object.
#'
#' @note Hereafter is a list of all supported APIs. Note that not all APIs will
#'  be available on your computer (actually most of them will not be).
#'  \describe{
#'   \item{"ANY": }{automatically select an API.}
#'   \item{"VFW": }{Video For Windows.}
#'   \item{"V4L", "V4L2": }{Video For Linux.}
#'   \item{"FIREWIRE", "FIREWARE", "IEEE1394", "DC1394", "CMU1394": }{IEEE 1394 drivers.}
#'   \item{"QT": }{Quicktime.}
#'   \item{"UNICAP": }{Unicap drivers.}
#'   \item{"DSHOW": }{DirectShow.}
#'   \item{"PVAPI": }{PvAPI, Prosilica GigE SDK.}
#'   \item{"OPENNI": }{OpenNI (for Kinect).}
#'   \item{"OPENNI_ASUS": }{OpenNI (for Asus Xtion).}
#'   \item{"XIAPI": }{XIMEA Camera API.}
#'   \item{"AVFOUNDATION": }{AVFoundation framework for iOS and OSX > Lion.}
#'   \item{"GIGANETIX": }{Smartek Giganetix GigEVisionSDK.}
#'   \item{"MSMF": }{Microsoft Media Foundation.}
#'   \item{"WINRT": }{Microsoft Windows Runtime using Media Foundation.}
#'   \item{"INTELPERC": }{Intel Perceptual Computing SDK.}
#'   \item{"OPENNI2": }{OpenNI2 (for Kinect).}
#'   \item{"OPENNI2_ASUS": }{OpenNI2 (for Asus Xtion and Occipital Structure sensors).}
#'   \item{"GPHOTO2": }{gPhoto2 connection.}
#'   \item{"GSTREAMER": }{GStreamer.}
#'   \item{"FFMPEG": }{FFMPEG library.}
#'   \item{"IMAGES": }{OpenCV Image Sequence.}
#'   \item{"ARAVIS": }{Aravis SDK.}
#'   \item{"OPENCV_MJPEG": }{Built-in OpenCV MotionJPEG codec.}
#'   \item{"INTEL_MFX": }{Intel MediaSDK.}
#'  }
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @examples
#' balloon <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
#'
#' @export
video <- function(filename, api = "ANY") {
  new(Video, filename = path.expand(filename), api = api)
}


#' @title Test for a Video Object
#'
#' @description Tests whether the object is of class \code{\link{Video}}.
#'
#' @param object Any R object.
#'
#' @return A logical indicating whether the object is of class
#'  \code{\link{Video}} (TRUE) or not (FALSE).
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Video}}, \code{\link{video}}
#'
#' @examples
#' balloon <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
#' isVideo(balloon)
#'
#' @export
isVideo <- function(object) {
  inherits(object, "Rcpp_Video") &
    tryCatch(object$isOpened(), error = function(e) FALSE)
}


#' @title Dimensions of a Video
#'
#' @description Retrieve the dimensions a \code{\link{Video}} object.
#'
#' @param x A \code{\link{Video}} object.
#'
#' @return A vector with 3 values corresponding to the number of rows, columns
#'  and frames of the video (in this order).
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Video}}, \code{\link{video}}
#'
#' @examples
#' balloon <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
#' dim(balloon)
#'
#' @export
dim.Rcpp_Video <- function(x) {
  x$dim()
}


#' @title The Number of Rows/Columns/Frames of a Video
#'
#' @aliases ncol.Rcpp_Video nframes.Rcpp_Video
#'
#' @description nrow, ncol and nframes return the number of rows, columns or
#'  frames present in a \code{\link{Video}} object.
#'
#' @param x A \code{\link{Video}} object.
#'
#' @return A numeric value.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link[=dim.Rcpp_Video]{dim}} which returns \emph{all}
#'  dimensions.
#'
#' @examples
#' balloon <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
#' nrow(balloon)
#' ncol(balloon)
#' nframes(balloon)
#'
#' @export
#' @rdname video_dimensions
nrow.Rcpp_Video <- function(x) {
  x$nrow()
}


#' @export
#' @rdname video_dimensions
ncol.Rcpp_Video <- function(x) {
  x$ncol()
}


#' @export
#' @rdname video_dimensions
nframes.Rcpp_Video <- function(x) {
  if (!isVideo(x)) {
    stop("This is not a Video object.")
  }

  x$nframes()
}


#' @export
#' @rdname frame
frame.Rcpp_Video <- function(x) {
  if (!isVideo(x)) {
    stop("This is not a Video object.")
  }

  x$frame()
}


#' @export
#' @rdname frame
`frame<-.Rcpp_Video` <- function(x, value) {
  setProp(x, "POS_FRAMES", value - 1)
  x
}


#' @export
#' @rdname fps
fps.Rcpp_Video <- function(x) {
  if (!isVideo(x)) {
    stop("This is not a Video object.")
  }

  x$fps()
}


#' @export
#' @rdname codec
codec.Rcpp_Video <- function(x) {
  if (!isVideo(x)) {
    stop("This is not a Video object.")
  }

  x$codec()
}


#' @export
#' @rdname release
release.Rcpp_Video <- function(x) {
  if (!isVideo(x)) {
    stop("This is not a Video object.")
  }

  x$release()

  if (!x$isOpened()) {
    tmp <- deparse(substitute(x))
    rm(list = tmp, envir = parent.frame(1))
    cat("Video released successfully.\n")
  } else {
    cat("An error occured while trying to release the video.\n")
  }
}


#' @export
#' @rdname readFrame
readFrame.Rcpp_Video <- function(x, pos, target = "new") {
  if (!isVideo(x)) {
    stop("This is not a Video object.")
  }

  if (
    !is.numeric(pos) ||
      length(pos) != 1 ||
      is.na(pos) ||
      pos < 1 ||
      pos > .Machine$integer.max ||
      pos != round(pos)
  ) {
    stop("'pos' must be one whole number between 1 and 2147483647.")
  }

  if (isImage(target)) {
    `_readFrame`(x, pos, target)
  } else if (target == "new") {
    out <- zeros(nrow(x), ncol(x), 3)
    `_readFrame`(x, pos, out)
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}


#' @export
#' @rdname readNext
readNext.Rcpp_Video <- function(x, target = "new") {
  if (!isVideo(x)) {
    stop("This is not a Video object.")
  }

  if (isImage(target)) {
    `_readNextVideo`(x, target)
  } else if (target == "new") {
    out <- zeros(nrow(x), ncol(x), 3)
    `_readNextVideo`(x, out)
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}


#' @rdname setProp
#' @export
setProp.Rcpp_Video <- function(x, property, value) {
  if (!isVideo(x)) {
    stop("This is not a Video object.")
  }

  if (!is.character(property) || length(property) != 1 || is.na(property)) {
    stop("'property' must be one character string that is not NA.")
  }

  if (!is.numeric(value) || length(value) != 1 || is.na(value)) {
    stop("'value' must be one number that is not NA.")
  }

  tryCatch(
    {
      `_setVideo`(x, property, value)
      TRUE
    },
    finally = FALSE
  )
}


#' @export
#' @rdname setProp
getProp.Rcpp_Video <- function(x, property) {
  if (!isVideo(x)) {
    stop("This is not a Video object.")
  }

  if (!is.character(property) || length(property) != 1 || is.na(property)) {
    stop("'property' must be one character string that is not NA.")
  }

  `_getVideo`(x, property)
}
