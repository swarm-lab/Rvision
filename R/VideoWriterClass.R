#' @title An S4 Class Containing an OpenCV Video Writer
#'
#' @name VideoWriter-class
#'
#' @aliases Rcpp_VideoWriter VideoWriter
#'
#' @docType class
#'
#' @description A \code{VideoWriter} object contains an \href{http://opencv.org/}{OpenCV}
#'  video writer to an output file.
#'
#' @slot dim,ncol,nrow Functions returning the dimensions of the object.
#'
#' @slot codec Function returning the codec of the object.
#'
#' @slot fps Function returning the frame rate of the object.
#'
#' @slot api Function returning the api use to write frames to the output file.
#'
#' @slot output Function returning the path to the output file.
#'
#' @slot isOpened Function to check the status of the video writer.
#'
#' @slot release Function to release the object from memory.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{videoWriter}}

#' @title Create an object of class \code{VideoWriter}
#'
#' @description Function for creating \code{\link{VideoWriter}} objects.
#'
#' @param outputFile An character string corresponding to the path to an output
#'  file.
#'
#' @param fourcc A 4-character string corresponding to the fourcc code of the
#'  codec to be used. A list of fourcc codes can be obtained at this archived
#'  page of the fourcc site \href{https://www.fourcc.org/codecs.php}{https://www.fourcc.org/codecs.php}.
#'  Alternatively, the integer value corresponding to a fourcc code.
#'
#' @param fps A numeric value corresponding to the framerate of the output video.
#'
#' @param height An integer value corresponding to the height of the video in
#'  pixels.
#'
#' @param width An integer value corresponding to the width of the video in
#'  pixels.
#'
#' @param isColor A logical indicating whether the output video is a color
#'  (default: TRUE) or grayscale (FALSE) video.
#'
#' @param api A character string corresponding to the API to use for reading the
#'  video from the file (see Note; default: "ANY").
#'
#' @return A \code{\link{VideoWriter}} object.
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
#' \dontrun{
#' writer <- videoWriter("test.mp4", "H264", 25, 1080, 1920)
#' release(writer)
#' }
#'
#' @export
videoWriter <- function(
  outputFile,
  fourcc,
  fps,
  height,
  width,
  isColor = TRUE,
  api = "ANY"
) {
  if (is.numeric(fourcc)) {
    fourcc <- as.integer(fourcc)
  }

  new(
    VideoWriter,
    outputFile = path.expand(outputFile),
    fourcc = fourcc,
    fps = fps,
    height = height,
    width = width,
    isColor = isColor,
    api = api
  )
}


#' @title Test for a VideoWriter Object
#'
#' @description Tests whether the object is of class \code{\link{VideoWriter}}
#'
#' @param object Any R object.
#'
#' @return A logical indicating whether the object is of class
#'  \code{\link{VideoWriter}} (TRUE) or not (FALSE).
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{VideoWriter}}, \code{\link{videoWriter}}
#'
#' @examples
#' \dontrun{
#' writer <- videoWriter("test.mp4", "H264", 25, 1080, 1920)
#' isVideoWriter(writer)
#' release(writer)
#' }
#'
#' @export
#'
isVideoWriter <- function(object) {
  inherits(object, "Rcpp_VideoWriter") &
    tryCatch(object$isOpened(), error = function(e) FALSE)
}


#' @export
#' @rdname release
release.Rcpp_VideoWriter <- function(x) {
  if (!isVideoWriter(x)) {
    stop("This is not a VideoWriter object.")
  }

  x$release()

  if (!x$isOpened()) {
    tmp <- deparse(substitute(x))
    rm(list = tmp, envir = parent.frame(1))
    message("VideoWriter released successfully. \n")
  } else {
    message("An error occured while trying to release the video writer \n")
  }
}


#' @title Write Frame to Output Video
#'
#' @description Write an \code{\link{Image}} object to an output video using a
#'  \code{\link{VideoWriter}} object.
#'
#' @param x A \code{\link{VideoWriter}} object.
#'
#' @param frame An \code{\link{Image}} object.
#'
#' @return This function does not return anything.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{VideoWriter}}, \code{\link{Image}}
#'
#' @examples
#' \dontrun{
#' live <- stream(0)
#' writer <- videoWriter("test.mp4", "H264", 25, 1080, 1920)
#' for (i in 1:250) {
#'   writeFrame(writer, readNext(live))
#' }
#' release(writer)
#' release(live)
#' }
#' @export
writeFrame <- function(x, frame) {
  if (!isVideoWriter(x)) {
    stop("This is not a VideoWriter object.")
  }

  if (!isImage(frame)) {
    stop("'frame' must be an Image object.")
  }

  `_writeFrame`(x, frame)
}


#' @rdname setProp
#' @export
setProp.Rcpp_VideoWriter <- function(x, property, value) {
  if (!isVideoWriter(x)) {
    stop("This is not a VideoWriter object.")
  }

  if (!is.character(property) || length(property) != 1 || is.na(property)) {
    stop("'property' must be one character string that is not NA.")
  }

  if (!is.numeric(value) || length(value) != 1 || is.na(value)) {
    stop("'value' must be one number that is not NA.")
  }

  `_setVideoWriter`(x, property, value)
}


#' @export
#' @rdname setProp
getProp.Rcpp_VideoWriter <- function(x, property) {
  if (!isVideoWriter(x)) {
    stop("This is not a VideoWriter object.")
  }

  if (!is.character(property) || length(property) != 1 || is.na(property)) {
    stop("'property' must be one character string that is not NA.")
  }

  `_getVideoWriter`(x, property)
}


#' @title Dimensions of a Video Writer
#'
#' @description Retrieve the dimensions a \code{\link{VideoWriter}} object.
#'
#' @param x A \code{\link{VideoWriter}} object.
#'
#' @return A vector with 2 values corresponding to the number of rows and columns
#'  of the video writer (in this order).
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{VideoWriter}}, \code{\link{videoWriter}}
#'
#' @examples
#' \dontrun{
#' writer <- videoWriter("test.mp4", "H264", 25, 1080, 1920)
#' dim(writer)
#' release(writer)
#' }
#'
#' @export
dim.Rcpp_VideoWriter <- function(x) {
  x$dim()
}


#' @title The Number of Rows/Columns of a Video Writer
#'
#' @aliases ncol.Rcpp_VideoWriter
#'
#' @description nrow, ncol return the number of rows or columns present in a
#'  \code{\link{VideoWriter}} object.
#'
#' @param x A \code{\link{VideoWriter}} object.
#'
#' @return A numeric value.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link[=dim.Rcpp_VideoWriter]{dim}} which returns \emph{all}
#'  dimensions.
#'
#' @examples
#' \dontrun{
#' writer <- videoWriter("test.mp4", "H264", 25, 1080, 1920)
#' nrow(writer)
#' ncol(writer)
#' release(writer)
#' }
#'
#' @export
#' @rdname videowriter_dimensions
nrow.Rcpp_VideoWriter <- function(x) {
  x$nrow()
}

#' @rdname videowriter_dimensions
#' @export
ncol.Rcpp_VideoWriter <- function(x) {
  x$ncol()
}


#' @export
#' @rdname fps
fps.Rcpp_VideoWriter <- function(x) {
  if (!isVideoWriter(x)) {
    stop("This is not a VideoWriter object.")
  }

  x$fps()
}


#' @export
#' @rdname codec
codec.Rcpp_VideoWriter <- function(x) {
  if (!isVideoWriter(x)) {
    stop("This is not a VideoWriter object.")
  }

  x$codec()
}


#' @title API of a Video Writer
#'
#' @description Retrieve the API of a \code{\link{VideoWriter}} object.
#'
#' @param x A \code{\link{VideoWriter}} object.
#'
#' @return A character string corresponding to the API used by the
#'  \code{\link{VideoWriter}} object to write the video.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{VideoWriter}}, \code{\link{videoWriter}}
#'
#' @examples
#' \dontrun{
#' writer <- videoWriter("test.mp4", "H264", 25, 1080, 1920)
#' api(writer)
#' release(writer)
#' }
#'
#' @export
api <- function(x) {
  if (!isVideoWriter(x)) {
    stop("This is not a VideoWriter object.")
  }

  x$api()
}


#' @title Output File of a Video Writer
#'
#' @description Retrieve the output file of a \code{\link{VideoWriter}} object.
#'
#' @param x A \code{\link{VideoWriter}} object.
#'
#' @return A character string corresponding to the address of the output file on
#'  the hard drive.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{VideoWriter}}, \code{\link{videoWriter}}
#'
#' @examples
#' \dontrun{
#' writer <- videoWriter("test.mp4", "H264", 25, 1080, 1920)
#' writerOuput(writer)
#' release(writer)
#' }
#'
#' @export
writerOuput <- function(x) {
  if (!isVideoWriter(x)) {
    stop("This is not a VideoWriter object.")
  }

  x$output()
}


#' @title Codec Name to FOURCC Code
#'
#' @description \code{fourcc} translates the 4-character name of a video codec
#'  into its corresponding \href{https://www.fourcc.org/codecs.php}{FOURCC} code.
#'
#' @param x A 4-element character chain corresponding to the name of a valid
#'  video codec. A list of valid codec names can be found at this archived
#'  page of the fourcc site \href{https://www.fourcc.org/codecs.php}{https://www.fourcc.org/codecs.php}.
#'
#' @return An integer value corresponding to the FOURCC code of the video codec.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{VideoWriter}}, \code{\link{videoWriter}},
#'  \code{\link{codec}}, \code{\link{invertFourcc}}
#'
#' @examples
#' fourcc("xvid")
#'
#' @export
fourcc <- function(x) {
  if (!is.character(x)) {
    stop("x must be a character string of length 4.")
  }

  if (nchar(x) != 4) {
    stop("x must be a character string of length 4.")
  }

  str <- strsplit(x, "")[[1]]

  `_fourcc`(str[1], str[2], str[3], str[4])
}


#' @title FOURCC Code to Codec Name
#'
#' @description \code{invertFourcc} translates a
#'  \href{https://www.fourcc.org/codecs.php}{FOURCC} code into the 4-character
#'  name of the corresponding video codec.
#'
#' @param x A integer.
#'
#' @return A 4-character strings corresponding to the video codec.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{VideoWriter}}, \code{\link{videoWriter}},
#'  \code{\link{codec}}, \code{\link{fourcc}}
#'
#' @examples
#' invertFourcc(1684633208)
#'
#' @export
invertFourcc <- function(x) {
  if (is.numeric(x)) {
    x <- as.integer(x)
  }

  if (!is.integer(x)) {
    stop("x must be an integer number.")
  }

  `_invertFourcc`(x)
}
