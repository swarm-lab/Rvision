#' @title An S4 Class Containing a Video Stack
#'
#' @name VideoStack-class
#'
#' @aliases VideoStack
#'
#' @docType class
#'
#' @description A \code{VideoStack} object contains a stack of
#'  \code{\link{Video}} objects with similar dimensions and frame rate.
#'
#' @slot .Data A list of \code{\link{Video}} objects.
#'
#' @slot nframes A vector of the number of frames in each video of the stack.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Video}}
#'
#' @export
setClass(
  "VideoStack",
  contains = "list",
  slots = c(nframes = "numeric"),
  prototype = structure(
    list(),
    nframes = numeric()
  )
)


#' @title Create an Object of Class \code{VideoStack}
#'
#' @description Function for creating \code{\link{VideoStack}} objects from
#'  multiple video files.
#'
#' @param ... Character strings (separately or in a vector or list), each
#'  corresponding to the path to a video file, or \code{\link{Video}} objects
#'  (separately or in a vector or list). All videos must have the same
#'  dimensions. If left empty, an empty \code{\link{VideoStack}} object will be
#'  created and videos can be added to it later.
#'
#' @param api A character string corresponding to the API to use for reading the
#'  video from a file (see Note; default: "ANY").
#'
#' @return A \code{\link{VideoStack}} object.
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
#' @seealso \code{\link{Video}}
#'
#' @examples
#' path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
#' balloonStack <- videoStack(path, path)
#'
#' @export
videoStack <- function(..., api = "ANY") {
  stack <- lapply(as.list(unlist(list(...))), function(x) {
    if (is.character(x)) {
      video(x, api = api)
    } else if (isVideo(x)) {
      setProp(x, "POS_FRAMES", 0)
      x
    } else {
      stop("Only video objects and character strings are authorized as inputs.")
    }
  })

  # if (length(unique(lapply(stack, fps))) > 1)
  #   stop("All videos should have the same frame rate.")

  if (length(unique(lapply(stack, nrow))) > 1) {
    stop("All videos should have the same dimensions.")
  }

  if (length(unique(lapply(stack, ncol))) > 1) {
    stop("All videos should have the same dimensions.")
  }

  new(
    "VideoStack",
    stack,
    nframes = if (length(stack) > 0) {
      sapply(stack, function(x) nframes(x))
    } else {
      0
    }
  )
}


#' @title Extract or Replace Videos in Video Stacks
#'
#' @description Operators acting on \code{\link{VideoStack}} objects to extract
#'  or replace the \code{\link{Video}} objects they contain.
#'
#' @aliases [[.VideoStack [[<-.VideoStack [.VideoStack [<-.VideoStack
#'
#' @method [[ VideoStack
#'
#' @param x An \code{\link{VideoStack}} object.
#'
#' @param i An index specifying the element to extract or replace. Indices are
#'  numeric vectors which values are coerced to integer as by
#'  \code{\link{as.integer}} (and hence truncated towards zero) or logical
#'  vectors which are recycled if necessary to match the dimensions of the stack.
#'
#' @param value A \code{\link{Video}} object or a vector of \code{\link{Video}}
#'  objects to replace the \code{\link{Video}} objects in the stack, or a
#'  \code{NULL} value to remove the \code{\link{Video}} objects in the stack.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{VideoStack}}, \code{\link{Video}}
#'
#' @examples
#' path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
#' vid <- video(path)
#' balloonStack <- videoStack(path)
#' balloonStack[[2]] <- vid
#'
#' @rdname sub-.VideoStack
#' @export
`[[.VideoStack` <- function(x, i) {
  x@.Data[[i]]
}


#' @rdname sub-.VideoStack
#' @method [[<- VideoStack
#' @export
`[[<-.VideoStack` <- function(x, i, value) {
  if (!isVideo(value) & !is.null(value)) {
    stop("This is not a Video or a null object.")
  }

  if (missing(i)) {
    stop("[[ ]] with missing subscript.")
  }

  if (any(i > (length(x) + 1))) {
    stop("'i' must not be greater than length(x) + 1.")
  }

  if (length(x@.Data) > 0) {
    pos <- sum(vapply(
      x@.Data,
      function(v) if (isVideo(v)) frame(v) - 1 else 0,
      numeric(1)
    ))
  } else {
    pos <- 0
  }

  x@.Data[[i]] <- value

  # if (length(unique(lapply(x, fps))) > 1)
  #   stop("All videos should have the same frame rate.")

  if (length(unique(lapply(x, nrow))) > 1) {
    stop("All videos should have the same dimensions.")
  }

  if (length(unique(lapply(x, ncol))) > 1) {
    stop("All videos should have the same dimensions.")
  }

  nf <- sapply(x, function(x) nframes(x))

  if (length(nf) > 0) {
    x@nframes <- nf
    test <- which(pos <= cumsum(x@nframes))
    vid <- test[1]
    before <- which(1:length(x) < vid)
    after <- which(1:length(x) > vid)
    pos <- pos - sum(x@nframes[before])
    void <- setProp(x[[vid]], "POS_FRAMES", pos)
    void <- lapply(x[before], function(x) setProp(x, "POS_FRAMES", nframes(x)))
    void <- lapply(x[after], function(x) setProp(x, "POS_FRAMES", 0))
  } else {
    x@nframes <- NA_real_
  }

  x
}


#' @rdname sub-.VideoStack
#' @method [ VideoStack
#' @export
`[.VideoStack` <- function(x, i) {
  x@.Data[i]
}


#' @rdname sub-.VideoStack
#' @method [<- VideoStack
#' @export
`[<-.VideoStack` <- function(x, i, value) {
  if (!is.null(value) && !all(vapply(c(value), isVideo, logical(1)))) {
    stop("This is not a Video or a null object.")
  }

  value <- c(value)

  if (length(x@.Data) > 0) {
    pos <- sum(vapply(
      x@.Data,
      function(v) if (isVideo(v)) frame(v) - 1 else 0,
      numeric(1)
    ))
  } else {
    pos <- 0
  }

  if (missing(i)) {
    x@.Data[] <- value
  } else if (is.null(value)) {
    x@.Data[i] <- value
  } else {
    if (is.logical(i)) {
      i <- which(i)
    }

    if (any(i > (length(x) + 1))) {
      stop("'i' must not be greater than length(x) + 1.")
    }

    for (j in 1:length(i)) {
      x@.Data[[i[j]]] <- value[[((j - 1) %% length(value)) + 1]]
    }
  }

  # if (length(unique(lapply(x, fps))) > 1)
  #   stop("All videos should have the same frame rate.")

  if (length(unique(lapply(x, nrow))) > 1) {
    stop("All videos should have the same dimensions.")
  }

  if (length(unique(lapply(x, ncol))) > 1) {
    stop("All videos should have the same dimensions.")
  }

  nf <- sapply(x, function(x) nframes(x))

  if (length(nf) > 0) {
    x@nframes <- nf
    test <- which(pos <= cumsum(x@nframes))
    vid <- test[1]
    before <- which(1:length(x) < vid)
    after <- which(1:length(x) > vid)
    pos <- pos - sum(x@nframes[before])
    void <- setProp(x[[vid]], "POS_FRAMES", pos)
    void <- lapply(x[before], function(x) setProp(x, "POS_FRAMES", nframes(x)))
    void <- lapply(x[after], function(x) setProp(x, "POS_FRAMES", 0))
  } else {
    x@nframes <- NA_real_
  }

  x
}


#' @title Test for a VideoStack Object
#'
#' @description Tests whether the object is of class \code{\link{VideoStack}}.
#'
#' @param object Any R object.
#'
#' @return A logical indicating whether the object is of class
#'  \code{\link{VideoStack}} (TRUE) or not (FALSE).
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{VideoStack}}, \code{\link{videoStack}}
#'
#' @examples
#' path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
#' balloonStack <- videoStack(path, path)
#' isVideoStack(balloonStack)
#'
#' @export
isVideoStack <- function(object) {
  inherits(object, "VideoStack") & all(sapply(object, isVideo))
}


#' @title Dimensions of a VideoStack
#'
#' @description Retrieve the dimensions of a \code{\link{VideoStack}} object.
#'  \code{nrow} and \code{ncol} use these values.
#'
#' @param x A \code{\link{VideoStack}} object.
#'
#' @return A vector with 2 values corresponding to the number of rows and
#'  columns of the video stack (in this order).
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{VideoStack}}, \code{\link{videoStack}}
#'
#' @examples
#' path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
#' balloonStack <- videoStack(path, path)
#' dim(balloonStack)
#'
#' @export
dim.VideoStack <- function(x) {
  dim(x[[1]])
}


#' @title Number of Frames of a VideoStack
#'
#' @aliases nframes.VideoStack
#'
#' @description \code{nframes} returns the number of frames present in a
#'  \code{\link{VideoStack}} object.
#'
#' @param x A \code{\link{VideoStack}} object.
#'
#' @return A numeric value.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link[=dim.VideoStack]{dim}} which returns \emph{all}
#'  dimensions.
#'
#' @examples
#' path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
#' balloonStack <- videoStack(path, path)
#' nframes(balloonStack)
#'
#' @export
#' @rdname videostack_dimensions
nframes.VideoStack <- function(x) {
  sum(x@nframes)
}


#' @export
#' @rdname frame
frame.VideoStack <- function(x) {
  sum(sapply(x, function(x) frame(x)) - 1) + 1
}


#' @export
#' @rdname frame
`frame<-.VideoStack` <- function(x, value) {
  test <- which(value <= cumsum(x@nframes))
  vid <- test[1]
  before <- which(1:length(x) < vid)
  after <- which(1:length(x) > vid)
  pos <- value - sum(x@nframes[before])
  void <- lapply(x[before], function(x) setProp(x, "POS_FRAMES", nframes(x)))
  void <- lapply(x[after], function(x) setProp(x, "POS_FRAMES", 0))
  setProp(x[[vid]], "POS_FRAMES", pos - 1)
  x
}


#' @export
#' @rdname fps
fps.VideoStack <- function(x) {
  sapply(x, function(x) fps(x))
}


#' @export
#' @rdname codec
codec.VideoStack <- function(x) {
  sapply(x, function(x) codec(x))
}


#' @export
#' @rdname release
release.VideoStack <- function(x) {
  if (!isVideoStack(x)) {
    stop("This is not a VideoStack object.")
  }

  lapply(x, function(x) `_releaseVideo`(x))

  if (!all(sapply(x, function(x) `_isOpenedVideo`(x)))) {
    tmp <- deparse(substitute(x))
    rm(list = tmp, envir = parent.frame(1))
    cat("Video stack released successfully.\n")
  } else {
    cat("An error occured while trying to release the video stack.\n")
  }
}


#' @export
#' @rdname readFrame
readFrame.VideoStack <- function(x, pos, target = "new") {
  if (!isVideoStack(x)) {
    stop("This is not a VideoStack object.")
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

  if (pos > sum(x@nframes)) {
    stop("No more frames available.")
  }

  # checked before any frame position moves
  if (isImage(target)) {
    check_target(target, nrow(x), ncol(x), nchan(target), bitdepth(target))
  } else if (!identical(target, "new")) {
    stop("'target' must be an Image object or \"new\".")
  }

  test <- which(pos <= cumsum(x@nframes))
  vid <- test[1]
  before <- which(1:length(x) < vid)
  after <- which(1:length(x) > vid)
  pos <- pos - sum(x@nframes[before])

  old <- lapply(x, getProp, "POS_FRAMES")
  restore <- function(e) {
    for (i in seq_along(old)) {
      setProp(x[[i]], "POS_FRAMES", old[[i]])
    }
  }
  void <- lapply(x[before], function(x) setProp(x, "POS_FRAMES", nframes(x)))
  void <- lapply(x[after], function(x) setProp(x, "POS_FRAMES", 0))

  if (isImage(target)) {
    withCallingHandlers(`_readFrame`(x[[vid]], pos, target), error = restore)
  } else {
    out <- `_emptyImage`()
    `_readFrame`(x[[vid]], pos, out)
    out
  }
}


#' @export
#' @rdname readNext
readNext.VideoStack <- function(x, target = "new") {
  if (!isVideoStack(x)) {
    stop("This is not a VideoStack object.")
  }

  # checked before any frame position moves
  if (isImage(target)) {
    check_target(target, nrow(x), ncol(x), nchan(target), bitdepth(target))
  } else if (!identical(target, "new")) {
    stop("'target' must be an Image object or \"new\".")
  }

  pos <- sapply(x, function(x) frame(x))
  test <- which(pos <= x@nframes)

  if (length(test) == 0) {
    stop("No more frames available.")
  }

  vid <- test[1]
  after <- which(1:length(x) > vid)
  repos <- after[pos[after] > 1]

  old <- lapply(x, getProp, "POS_FRAMES")
  restore <- function(e) {
    for (i in seq_along(old)) {
      setProp(x[[i]], "POS_FRAMES", old[[i]])
    }
  }
  void <- lapply(x[repos], function(x) setProp(x, "POS_FRAMES", 0))

  if (isImage(target)) {
    withCallingHandlers(`_readNextVideo`(x[[vid]], target), error = restore)
  } else {
    out <- `_emptyImage`()
    `_readNextVideo`(x[[vid]], out)
    out
  }
}
