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
#'   \item{"V4L", "V4L2": }{Video For Linux.}
#'   \item{"FIREWIRE", "FIREWARE", "IEEE1394", "DC1394", "CMU1394": }{IEEE 1394 drivers.}
#'   \item{"DSHOW": }{DirectShow.}
#'   \item{"PVAPI": }{PvAPI, Prosilica GigE SDK.}
#'   \item{"ANDROID": }{MediaNDK (API level 21) and NDK Camera (API level 24).}
#'   \item{"XIAPI": }{XIMEA Camera API.}
#'   \item{"AVFOUNDATION": }{AVFoundation framework for iOS and OSX > Lion.}
#'   \item{"MSMF": }{Microsoft Media Foundation.}
#'   \item{"WINRT": }{Microsoft Windows Runtime using Media Foundation.}
#'   \item{"INTELPERC", "REALSENSE": }{Intel Perceptual Computing and RealSense.}
#'   \item{"OPENNI2": }{OpenNI2 (for Kinect).}
#'   \item{"OPENNI2_ASUS": }{OpenNI2 (for Asus Xtion and Occipital Structure sensors).}
#'   \item{"OPENNI2_ASTRA": }{OpenNI2 (for Orbbec Astra).}
#'   \item{"GPHOTO2": }{gPhoto2 connection.}
#'   \item{"GSTREAMER": }{GStreamer.}
#'   \item{"FFMPEG": }{FFMPEG library.}
#'   \item{"IMAGES": }{OpenCV Image Sequence.}
#'   \item{"ARAVIS": }{Aravis SDK.}
#'   \item{"OPENCV_MJPEG": }{Built-in OpenCV MotionJPEG codec.}
#'   \item{"INTEL_MFX": }{Intel MediaSDK.}
#'   \item{"XINE": }{XINE engine (Linux).}
#'   \item{"UEYE": }{uEye Camera API.}
#'   \item{"OBSENSOR": }{Orbbec 3D sensors.}
#'  }
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @examples
#' balloon <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
#'
#' @export
video <- function(filename, api = "ANY") {
  if (!is_string(filename)) {
    stop("'filename' must be one string that is not NA.")
  }

  if (!is_string(api)) {
    stop("'api' must be one string that is not NA.")
  }

  `_video`(path.expand(filename), api)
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
  inherits(object, "Rcpp_Video") &&
    !isNullPointer(object) &&
    tryCatch(`_isOpenedVideo`(object), error = function(e) FALSE)
}


#' @title Dimensions of a Video
#'
#' @description Retrieve the dimensions of a \code{\link{Video}} object.
#'  \code{nrow} and \code{ncol} use these values.
#'
#' @param x A \code{\link{Video}} object.
#'
#' @return A vector with 2 values corresponding to the number of rows and
#'  columns of the video (in this order).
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
  if (!inherits(x, "Rcpp_Video") || isNullPointer(x)) {
    stop("'x' must be a Video object that was not restored from a file.")
  }

  `_dimVideo`(x)
}


#' @title Number of Frames of a Video
#'
#' @aliases nframes.Rcpp_Video
#'
#' @description \code{nframes} returns the number of frames present in a
#'  \code{\link{Video}} object.
#'
#' @param x A \code{\link{Video}} object.
#'
#' @return A numeric value. \code{NA} if the video is in a \code{\link{Queue}}
#'  and its frames were not counted before.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link[=dim.Rcpp_Video]{dim}} which returns \emph{all}
#'  dimensions.
#'
#' @examples
#' balloon <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
#' nframes(balloon)
#'
#' @export
#' @rdname video_dimensions
nframes.Rcpp_Video <- function(x) {
  if (!isVideo(x)) {
    stop("This is not a Video object.")
  }

  `_nframesVideo`(x)
}


#' @export
#' @rdname frame
frame.Rcpp_Video <- function(x) {
  if (!isVideo(x)) {
    stop("This is not a Video object.")
  }

  `_frameVideo`(x)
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

  `_fpsVideo`(x)
}


#' @export
#' @rdname codec
codec.Rcpp_Video <- function(x) {
  if (!isVideo(x)) {
    stop("This is not a Video object.")
  }

  `_codecVideo`(x)
}


#' @export
#' @rdname release
release.Rcpp_Video <- function(x) {
  if (!isVideo(x)) {
    stop("This is not a Video object.")
  }

  `_releaseVideo`(x)

  if (!`_isOpenedVideo`(x)) {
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
    check_target(target, nrow(x), ncol(x), nchan(target), bitdepth(target))
    `_readFrame`(x, pos, target)
  } else if (target == "new") {
    out <- `_emptyImage`()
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
    check_target(target, nrow(x), ncol(x), nchan(target), bitdepth(target))
    `_readNextVideo`(x, target)
  } else if (target == "new") {
    out <- `_emptyImage`()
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
