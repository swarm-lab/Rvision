#' @title Find Calibration Chessboard in Image
#'
#' @description \code{findChessboardCorners} finds the positions of the internal
#'  corners of a calibration chessboard.
#'
#' @param image An 8-bit (8U) \code{\link{Image}} object.
#'
#' @param pprow,ppcol The number of internal corners per row and column of the
#'  chessboard.
#'
#' @param adaptive_threshold A logical indicating whether to use adaptive
#'  thresholding (the default) to convert the image to black and white, rather
#'  than a fixed threshold level (computed from the average image brightness).
#'
#' @param normalize A logical indicating whether to normalize (the default) the
#'  image gamma with \code{\link{histEq}} before applying fixed or adaptive
#'  thresholding.
#'
#' @param filter_quads A logical indicating whether to use additional criteria
#'  (like contour area, perimeter, square-like shape) to filter out false quads
#'  extracted at the contour retrieval stage (default: FALSE).
#'
#' @param fast_check  logical indicating whether to run a fast check on the
#'  image that looks for chessboard corners, and shortcut the call if none is
#'  found. This can drastically speed up the call in the degenerate condition
#'  when no chessboard is observed.
#'
#' @return A \code{(pprow * ppcol)}x\code{2} matrix. If the matrix is empty then
#'  no chessboard with the indicated dimensions is detected.
#'
#' @note You can find a suitable chessboard pattern at
#'  \url{https://github.com/opencv/opencv/blob/4.x/doc/pattern.png}
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{cornerSubPix}}, \code{\link{calibrateCamera}}
#'
#' @examples
#' checkerboard <- image(
#'   system.file("sample_img/checkerboard6x9.png", package = "Rvision")
#' )
#' pts <- findChessboardCorners(checkerboard, 6, 9)
#'
#' @export
findChessboardCorners <- function(
  image,
  pprow,
  ppcol,
  adaptive_threshold = TRUE,
  normalize = TRUE,
  filter_quads = FALSE,
  fast_check = TRUE
) {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (bitdepth(image) != "8U") {
    stop("'image' is not an 8U 'Image' object.")
  }

  flags <- 1 *
    adaptive_threshold +
    2 * normalize +
    4 * filter_quads +
    8 * fast_check

  `_findChessboardCorners`(image, pprow, ppcol, flags)[,,]
}


#' @title Refine Corner Locations
#'
#' @description \code{cornerSubPix} finds the sub-pixel locations of corners or
#'  radial saddle points in an image from their estimated locations.
#'
#' @param image An 8-bit (8U), single-channel (GRAY) \code{\link{Image}} object.
#'
#' @param corners A matrix of estimated corner locations as returned by
#'  \code{\link{findChessboardCorners}}.
#'
#' @param win_size A vector of 2 numbers. The first is the half-width and the
#'  second is the half-height of the search window. For example, if
#'  \code{win_size = c(5, 3)}, then a (5*2+1)x(3*2+1)=11x7 search window is
#'  used (default: \code{c(11, 11)}).
#'
#' @param zero_zone A vector of 2 numbers. The first is the half-width and the
#'  second is the half-height of the dead region in the middle of the search
#'  zone. It is sometimes used to avoid singularities in the detection
#'  algorithm. The value \code{c(-1, -1)} means that there is no dead region
#'  (the default).
#'
#' @param maxit The maximum number of iterations of the detection algorithm
#'  (default: 30).
#'
#' @param eps The desired accuracy or change in parameters at which the
#'  iterative algorithm stops (default: 0.0001).
#'
#' @return A \code{(pprow * ppcol)}x\code{2} matrix. If the matrix is empty then no
#'  chessboard with the indicated dimensions is detected.
#'
#' @references Förstner, W., & Gülch, E. (1987). A fast operator for detection
#'  and precise location of distinct points, corners and centres of circular
#'  features. Proc. ISPRS Intercommission Conference on Fast Processing of
#'  Photogrammetric Data, 6, 281–305.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{findChessboardCorners}}, \code{\link{calibrateCamera}}
#'
#' @examples
#' checkerboard <- image(system.file("sample_img/checkerboard6x9.png", package = "Rvision"))
#' pts <- findChessboardCorners(checkerboard, 6, 9)
#' checkerboard_gray <- changeColorSpace(checkerboard, "BGR", "GRAY")
#' pts_refined <- cornerSubPix(checkerboard_gray, pts)
#'
#' @export
cornerSubPix <- function(
  image,
  corners,
  win_size = c(11, 11),
  zero_zone = c(-1, -1),
  maxit = 30,
  eps = 0.0001
) {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (bitdepth(image) != "8U") {
    stop("'image' is not an 8U 'Image' object.")
  }

  if (nchan(image) != 1) {
    stop("'image' is not a single channel 'Image' object.")
  }

  if (ncol(corners) != 2) {
    stop("'corners' is not a 2-column matrix.")
  }

  if (nrow(corners) < 1) {
    stop("'corners' does not contain any value.")
  }

  dim(corners) <- c(nrow(corners), 1, 2)
  `_cornerSubPix`(image, corners, win_size, zero_zone, maxit, eps)[,,]
}


# Intent: estimate the camera matrix, the distortion coefficients, one pose for
# each view and the reprojection error from views of a calibration pattern. Image
# points use Rvision coordinates. Bad input stops with an R error.
#' @title Find a Camera's Intrinsic and Extrinsic Parameters
#'
#' @description \code{calibrateCamera} finds a camera's intrinsic and extrinsic
#'  parameters from several views of a calibration pattern.
#'
#' @param ref_points List of matrices of calibration pattern points for each
#'  view, in the calibration pattern coordinate space, with one point in each row
#'  and the columns x, y and z. The pattern must be flat: z must be 0 for every
#'  point. Each matrix must have the same number of rows as the corresponding
#'  matrix in \code{img_points}.
#'
#' @param img_points List of matrices of the projections of the calibration
#'  pattern points in each view. With the object-releasing method (see
#'  \code{fixed_point}), the same calibration pattern must be used in each view
#'  and it must be fully visible. Moreover, all matrices must have the same
#'  dimensions and all points in the calibration pattern should be roughly
#'  close to a plane. The calibration target has to be rigid, or at least
#'  static if the camera (rather than the calibration target) is shifted when
#'  grabbing views. See \code{\link{findChessboardCorners}} and
#'  \code{\link{cornerSubPix}} for more information about generating projection
#'  matrices from images of the calibration pattern.
#'
#' @param nrow,ncol The number of rows and columns of the images used to capture
#'  different views of the calibration pattern.
#'
#' @param fixed_point The row of \code{ref_points[[1]]} with the point to be
#'  fixed (default: 2). A value from 2 to \code{nrow(ref_points[[1]]) - 1}
#'  selects the object-releasing method, which also always fixes the first row.
#'  Usually the top-right corner point of the calibration pattern is
#'  recommended to be fixed. Any other whole number, such as \code{-1}, selects the
#'  standard calibration method. It fixes no point and is less precise when the
#'  calibration pattern is inaccurate.
#'
#' @param maxit The maximum number of iterations of the detection algorithm
#'  (default: 30).
#'
#' @param eps The desired accuracy or change in parameters at which the
#'  iterative algorithm stops (default: \code{.Machine$double.eps}).
#'
#' @return A list of matrices:
#'  \describe{
#'   \item{\code{camera_matrix}:}{a 3x3 camera intrinsic matrix.}
#'   \item{\code{dist_coeffs:}}{a single row matrix with 4, 5, 8, 12 or 14
#'    elements representing distortion coefficients.}
#'   \item{\code{r_vecs:}}{a \code{length(img_points)}x3 matrix of the rotation
#'    vectors estimated for each calibration pattern view. Row \code{i} is the
#'    view \code{i}. Together with the translation vectors below, this is
#'    equivalent to the position of the calibration pattern with respect to the
#'    camera coordinate space.}
#'   \item{\code{t_vecs:}}{a \code{length(img_points)}x3 matrix of the
#'    translation vectors estimated for each calibration pattern view. Row
#'    \code{i} is the view \code{i}. Together with the rotation vectors above,
#'    this is equivalent to the position of the calibration pattern with
#'    respect to the camera coordinate space.}
#'   \item{\code{new_ref_points:}}{With the object-releasing method (see
#'    \code{fixed_point}), this is an updated matrix of calibration pattern
#'    points. The coordinates might be scaled based on the fixed point defined
#'    above. The returned coordinates are accurate only if the above mentioned
#'    fixed point is accurate. With the standard method, \code{NaN} is returned
#'    instead.}
#'   \item{\code{rms:}}{the reprojection error, in pixels: the root mean square
#'    of the distances between \code{img_points} and the points that the
#'    estimated model predicts. A smaller value means a closer fit to the points,
#'    not more accurate parameters. Do not use it to compare the two calibration
#'    methods.}
#'  }
#'
#' @references Bouguet, J.-Y. (2022). Camera Calibration Toolbox for Matlab.
#'  CaltechDATA. https://doi.org/10.22002/D1.20164
#'
#'  Strobl, K. H., & Hirzinger, G. (2011, November). More accurate pinhole
#'  camera calibration with imperfect planar target. 2011 IEEE International
#'  Conference on Computer Vision Workshops (ICCV Workshops). 2011 IEEE
#'  International Conference on Computer Vision Workshops (ICCV Workshops),
#'  Barcelona, Spain. https://doi.org/10.1109/iccvw.2011.6130369
#'
#'  Zhang, Z. (2000). A flexible new technique for camera calibration. IEEE
#'  Transactions on Pattern Analysis and Machine Intelligence, 22(11), 1330–1334.
#'  https://doi.org/10.1109/34.888718
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{findChessboardCorners}}, \code{\link{cornerSubPix}},
#'  \code{\link{getOptimalNewCameraMatrix}}
#'
#' @examples
#' # See the help vignette:
#' \dontrun{
#' vignette("z8_calib", package = "Rvision")
#' }
#'
#' @export
calibrateCamera <- function(
  ref_points,
  img_points,
  nrow,
  ncol,
  fixed_point = 2,
  maxit = 30,
  eps = .Machine$double.eps
) {
  if (
    !is.list(ref_points) ||
      !is.list(img_points) ||
      length(ref_points) == 0 ||
      length(ref_points) != length(img_points)
  ) {
    stop(
      "'ref_points' and 'img_points' must be lists that are not empty and have ",
      "the same length."
    )
  }

  is_points <- function(x, columns) {
    is.matrix(x) &&
      is.numeric(x) &&
      base::ncol(x) == columns &&
      base::nrow(x) > 0 &&
      all(is.finite(x))
  }

  if (!all(vapply(ref_points, is_points, logical(1), columns = 3))) {
    stop(
      "Each element of 'ref_points' must be a numeric matrix with 3 columns, ",
      "at least 1 row and only finite values."
    )
  }

  if (any(vapply(ref_points, function(x) any(x[, 3] != 0), logical(1)))) {
    stop("The third column (z) of each matrix in 'ref_points' must be 0.")
  }

  if (!all(vapply(img_points, is_points, logical(1), columns = 2))) {
    stop(
      "Each element of 'img_points' must be a numeric matrix with 2 columns, ",
      "at least 1 row and only finite values."
    )
  }

  if (any(vapply(ref_points, NROW, 1L) != vapply(img_points, NROW, 1L))) {
    stop(
      "Each matrix in 'ref_points' must have the same number of rows as the ",
      "corresponding matrix in 'img_points'."
    )
  }

  is_number <- function(x) is.numeric(x) && length(x) == 1 && is.finite(x)
  is_count <- function(x) isWhole(x) && x > 0

  if (!is_count(nrow) || !is_count(ncol) || !is_count(maxit)) {
    stop("'nrow', 'ncol' and 'maxit' must each be one positive whole number.")
  }

  if (!isWhole(fixed_point)) {
    stop("'fixed_point' must be one whole number.")
  }

  if (!is_number(eps)) {
    stop("'eps' must be one finite number.")
  }

  `_calibrateCameraRO`(
    ref_points,
    img_points,
    c(nrow, ncol),
    fixed_point - 1, # OpenCV counts from 0
    0,
    maxit,
    eps
  )
}


# Intent: stop, naming 'arg' and the calling function, if x cannot be a camera
# matrix.
checkCameraMatrix <- function(x, arg) {
  if (
    !is.numeric(x) ||
      !identical(dim(x), c(3L, 3L)) ||
      !all(is.finite(x)) ||
      !all(diag(x) > 0)
  ) {
    message <- paste0(
      "'",
      arg,
      "' must be a 3x3 numeric matrix with only finite values and a positive ",
      "diagonal."
    )
    stop(simpleError(message, sys.call(-1)))
  }
}

# Intent: stop, naming the calling function, if x cannot be the distortion
# coefficients.
checkDistCoefs <- function(x) {
  if (
    !is.matrix(x) ||
      !is.numeric(x) ||
      nrow(x) != 1 ||
      !ncol(x) %in% c(4, 5, 8, 12, 14) ||
      !all(is.finite(x))
  ) {
    message <- paste0(
      "'dist_coefs' must be a numeric matrix with 1 row, 4, 5, 8, 12 or 14 ",
      "columns and only finite values."
    )
    stop(simpleError(message, sys.call(-1)))
  }
}

# Intent: compute a new camera matrix for undistort(), undistortPoints() and
# initUndistortRectifyMap(). 'alpha' goes from 0 (keep only valid pixels) to 1
# (keep all source pixels). 'roi' is the rectangle of valid pixels, with x and y
# at its bottom-left corner, counted from 1. OpenCV estimates it, so it is not
# exact. The caller gives the coefficients in the order of OpenCV.
#' @title Camera Matrix Correction Using the Free Scaling Parameter
#'
#' @description \code{getOptimalNewCameraMatrix} computes and returns an optimal
#'  new camera intrinsic matrix based on the free scaling parameter \code{alpha}.
#'  By varying this parameter, you may retrieve only sensible pixels
#'  \code{alpha = 0} , keep all the original image pixels if there is valuable
#'  information in the corners \code{alpha = 1}, or get something in between.
#'  When \code{alpha > 0}, the undistorted result is likely to have some black
#'  pixels corresponding to "virtual" pixels outside of the captured distorted
#'  image.
#'
#' @param camera_matrix A 3x3 camera intrinsic matrix as returned by
#'  \code{\link{calibrateCamera}}.
#'
#' @param dist_coefs A single row matrix with 4, 5, 8, 12 or 14 elements as
#'  returned by \code{\link{calibrateCamera}}.
#'
#' @param nrow,ncol The number of rows and columns of the image to undistort.
#'
#' @param alpha A numeric value corresponding to the free scaling parameter
#'  between 0 (only valid pixels in the the source image are retained in the
#'  undistorted image; the default) and 1 (all the source image pixels are
#'  retained in the undistorted image).
#'
#' @param center_principal_point A boolean that indicates whether in the new
#'  camera intrinsic matrix the principal point should be at the image center or
#'  not (the default). The principal point is chosen to best fit a subset of the
#'  source image (determined by alpha) to the corrected image.
#'
#' @return A list:
#'  \describe{
#'   \item{\code{new_camera_matrix}:}{the new 3x3 camera intrinsic matrix.}
#'   \item{\code{roi:}}{a 4-element list (\code{x}, \code{y}, \code{width} and
#'    \code{height}) defining a rectangle that outlines the all-valid-pixels
#'    region in the undistorted image. \code{x} and \code{y} are the
#'    coordinates of the bottom left corner of the rectangle, as in
#'    \code{\link{subImage}}.}
#'  }
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{calibrateCamera}}
#'
#' @examples
#' # See the help vignette:
#' \dontrun{
#' vignette("z8_calib", package = "Rvision")
#' }
#'
#' @export
getOptimalNewCameraMatrix <- function(
  camera_matrix,
  dist_coefs,
  nrow,
  ncol,
  alpha = 0,
  center_principal_point = FALSE
) {
  checkCameraMatrix(camera_matrix, "camera_matrix")
  checkDistCoefs(dist_coefs)

  if (!isWhole(nrow) || !isWhole(ncol) || nrow <= 0 || ncol <= 0) {
    stop("'nrow' and 'ncol' must each be one positive whole number.")
  }

  if (
    !is.numeric(alpha) ||
      length(alpha) != 1 ||
      !isTRUE(alpha >= 0 && alpha <= 1)
  ) {
    stop("'alpha' must be one number from 0 to 1.")
  }

  if (!isTRUE(center_principal_point) && !isFALSE(center_principal_point)) {
    stop("'center_principal_point' must be TRUE or FALSE.")
  }

  `_getOptimalNewCameraMatrix`(
    camera_matrix,
    dist_coefs,
    c(nrow, ncol),
    alpha,
    center_principal_point
  )
}


#' @title Transform an Image to Compensate for Lens Distortion
#'
#' @description \code{undistort} transforms an image to compensate for radial
#'  and tangential lens distortion.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param camera_matrix A 3x3 camera intrinsic matrix as returned by
#'  \code{\link{calibrateCamera}}.
#'
#' @param dist_coefs A single row matrix with 4, 5, 8, 12 or 14 elements as
#'  returned by \code{\link{calibrateCamera}}.
#'
#' @param new_camera_matrix A 3x3 camera intrinsic matrix as returned by
#'  \code{\link{getOptimalNewCameraMatrix}} if you chose to execute this
#'  optional step (default: \code{camera_matrix}).
#'
#' @param target The location where the results should be stored. It can take 3
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast and will not replace the
#'    content of \code{image} but will replace that of \code{target}.
#'    \code{target} must have the same dimensions, number of channels and bit
#'    depth as \code{image}, or an error is thrown.}
#'  }
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. If \code{target} is an \code{\link{Image}} object, the function
#'  returns nothing and modifies that \code{\link{Image}} object in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{calibrateCamera}}, \code{\link{getOptimalNewCameraMatrix}},
#'  \code{\link{undistortPoints}}
#'
#' @examples
#' # See the help vignette:
#' \dontrun{
#' vignette("z8_calib", package = "Rvision")
#' }
#'
#' @export
undistort <- function(
  image,
  camera_matrix,
  dist_coefs,
  new_camera_matrix = camera_matrix,
  target = "new"
) {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (!all(dim(camera_matrix) == 3)) {
    stop("'camera_matrix' should have exactly 3 rows and 3 columns.")
  }

  if (!all(dim(new_camera_matrix) == 3)) {
    stop("'new_camera_matrix' should have exactly 3 rows and 3 columns.")
  }

  if (nrow(dist_coefs) != 1) {
    stop("'dist_coefs' should have exactly 1 row.")
  }

  if (!(ncol(dist_coefs) %in% c(4, 5, 8, 12, 14))) {
    stop("'dist_coefs' should have either 4, 5, 8, 12, or 14 columns.")
  }

  if (isImage(target)) {
    checkTarget(
      target,
      nrow(image),
      ncol(image),
      nchan(image),
      bitdepth(image)
    )
    if (identical(image, target)) {
      stop("'image' and 'target' cannot be the same Image object.")
    }

    `_undistort`(image, camera_matrix, dist_coefs, new_camera_matrix, target)
  } else if (target == "new") {
    out <- zeros(
      nrow(image),
      ncol(image),
      nchan(image),
      bitdepth(image)
    )
    `_undistort`(image, camera_matrix, dist_coefs, new_camera_matrix, out)
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}


# Intent: return where the points of an image are after undistort() with the
# same matrices. Input and output are Rvision coordinates (1-based, y upward).
# 'nrow' is the image height, needed to flip y for OpenCV.
#' @title Transform Coordinates to Compensate for Lens Distortion
#'
#' @description \code{undistortPoints} transforms a set of coordinates
#'  representing points in an image to compensate for radial and tangential lens
#'  distortion.
#'
#' @param points An Nx2 matrix of X/Y coordinates (one row for each point). As
#'  elsewhere in Rvision, x increases to the right, y increases upward and the
#'  first pixel is at (1, 1).
#'
#' @param camera_matrix A 3x3 camera intrinsic matrix as returned by
#'  \code{\link{calibrateCamera}}.
#'
#' @param dist_coefs A single row matrix with 4, 5, 8, 12 or 14 elements as
#'  returned by \code{\link{calibrateCamera}}.
#'
#' @param new_camera_matrix A 3x3 camera intrinsic matrix as returned by
#'  \code{\link{getOptimalNewCameraMatrix}} if you chose to execute this
#'  optional step (default: \code{camera_matrix}).
#'
#' @param nrow The number of rows (the height) of the image that the points
#'  come from.
#'
#' @return An Nx2 matrix of transformed X/Y coordinates (one row for each
#'  point), in the same coordinate system as \code{points}.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{undistort}}, \code{\link{calibrateCamera}},
#'  \code{\link{getOptimalNewCameraMatrix}}
#'
#' @examples
#' # See the help vignette:
#' \dontrun{
#' vignette("z8_calib", package = "Rvision")
#' }
#'
#' @export
undistortPoints <- function(
  points,
  camera_matrix,
  dist_coefs,
  new_camera_matrix = camera_matrix,
  nrow
) {
  checkCameraMatrix(camera_matrix, "camera_matrix")
  checkCameraMatrix(new_camera_matrix, "new_camera_matrix")
  checkDistCoefs(dist_coefs)

  if (
    !is.matrix(points) ||
      !is.numeric(points) ||
      base::ncol(points) != 2 ||
      base::nrow(points) == 0 ||
      !all(is.finite(points))
  ) {
    stop(
      "'points' must be a numeric matrix with 2 columns, at least 1 row and ",
      "only finite values."
    )
  }

  if (!isWhole(nrow) || nrow <= 0) {
    stop("'nrow' must be one positive whole number.")
  }

  # Rvision to OpenCV coordinates, and back
  cv_points <- array(
    c(points[, 1] - 1, nrow - points[, 2]),
    c(base::nrow(points), 1, 2)
  )
  out <- `_undistortPoints`(
    cv_points,
    camera_matrix,
    dist_coefs,
    new_camera_matrix
  )
  cbind(out[, 1, 1] + 1, nrow - out[, 1, 2])
}


# Intent: compute 2 maps for remap() that remove the lens distortion, as
# undistort() does, so that you compute them once for many images. It is for one
# camera: the rectification rotation of OpenCV is always the identity, so it
# cannot rectify a stereo pair.
#' @title Compute an Undistortion and Rectification Transformation Map
#'
#' @description \code{initUndistortRectifyMap} computes the joint undistortion
#'  and rectification transformation and represents the result in the form of
#'  maps for \code{\link{remap}}. The undistorted image looks like original, as
#'  if it is captured with a camera using the camera matrix \code{new_camera_matrix}
#'  and zero distortion. In case of a monocular camera, \code{new_camera_matrix}
#'  is usually equal to \code{camera_matrix}, or it can be computed by
#'  \code{\link{getOptimalNewCameraMatrix}} for a better control over scaling.
#'
#' @param camera_matrix A 3x3 camera intrinsic matrix as returned by
#'  \code{\link{calibrateCamera}}.
#'
#' @param dist_coefs A single row matrix with 4, 5, 8, 12 or 14 elements as
#'  returned by \code{\link{calibrateCamera}}.
#'
#' @param new_camera_matrix A 3x3 camera intrinsic matrix as returned by
#'  \code{\link{getOptimalNewCameraMatrix}} if you chose to execute this
#'  optional step (default: \code{camera_matrix}).
#'
#' @param nrow,ncol The number of rows and columns of the undistorted image.
#'
#' @return A list of two 32-bit floating (32F) \code{\link{Image}} objects,
#'  \code{map1} and \code{map2}. They are the maps to use with
#'  \code{\link{remap}}.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{undistort}}, \code{\link{calibrateCamera}},
#'  \code{\link{getOptimalNewCameraMatrix}}
#'
#' @examples
#' # See the help vignette:
#' \dontrun{
#' vignette("z8_calib", package = "Rvision")
#' }
#'
#' @export
initUndistortRectifyMap <- function(
  camera_matrix,
  dist_coefs,
  new_camera_matrix = camera_matrix,
  nrow,
  ncol
) {
  checkCameraMatrix(camera_matrix, "camera_matrix")
  checkCameraMatrix(new_camera_matrix, "new_camera_matrix")
  checkDistCoefs(dist_coefs)

  if (!isWhole(nrow) || !isWhole(ncol) || nrow <= 0 || ncol <= 0) {
    stop("'nrow' and 'ncol' must each be one positive whole number.")
  }
  # 2 maps
  checkImageSize(nrow, ncol, 2, "32F", "'nrow' and 'ncol'")

  `_initUndistortRectifyMap`(
    camera_matrix,
    dist_coefs,
    diag(3),
    new_camera_matrix,
    nrow,
    ncol
  )
}

#' @title Geometrical Transformation to an Image
#'
#' @description \code{remap} transforms the source image using the specified
#'  maps and interpolation methods.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param map1,map2 \code{\link{Image}} objects representing a joint
#'  undistortion and rectification transformation as computed by
#'  \code{\link{initUndistortRectifyMap}}.
#'
#' @param interpolation A character string representing the type of interpolation
#'  to use during transformation (default: "linear"). See notes for all accepted
#'  interpolation methods. It can be any of the following:
#'  \describe{
#'   \item{"nearest": }{nearest neighbor interpolation.}
#'   \item{"linear": }{bilinear interpolation.}
#'   \item{"cubic": }{bicubic interpolation.}
#'   \item{"Lanczos": }{Lanczos interpolation over 8x8 neighborhood.}
#'  }
#'
#' @param border_type A character string indicating the extrapolation method to
#'  use when filling empty pixels created during the transformation. It can be
#'  any of the following:
#'  \describe{
#'   \item{"constant" (the default):}{\code{iiiiii|abcdefgh|iiiiii} with \code{i}
#'    specified by \code{border_value}.}
#'   \item{"replicate":}{\code{aaaaaa|abcdefgh|hhhhhh}.}
#'   \item{"reflect":}{\code{fedcba|abcdefgh|hgfedc}.}
#'   \item{"wrap":}{\code{cdefgh|abcdefgh|abcdef}.}
#'   \item{"reflect_101":}{\code{gfedcb|abcdefgh|gfedcb}.}
#'   \item{"transparent":}{\code{uvwxyz|abcdefgh|ijklmn}.}
#'  }
#'
#' @inheritParams col2bgr scale
#' @inheritSection col2bgr Image colors
#'
#' @param border_color A value or vector of any kind of R color specification
#'  compatible with \code{\link{col2bgr}} representing the color of the border
#'  (default: "#00000000", black that is transparent on 4-channel images).
#'
#' @param target The location where the results should be stored. It can take 3
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast but will replace the
#'    content of \code{target}. Note that \code{target} must have the same
#'    dimensions, bit depth and number of channels as \code{image} but that it
#'    cannot be \code{image} itself or an error will be thrown.}
#'  }
#'
#' @export
remap <- function(
  image,
  map1,
  map2,
  interpolation = "linear",
  border_type = "constant",
  border_color = "#00000000",
  target = "new",
  scale = FALSE
) {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (!isImage(map1)) {
    stop("'map1' is not an Image object.")
  }

  if (!isImage(map2)) {
    stop("'map2' is not an Image object.")
  }

  if (
    (bitdepth(map1) != bitdepth(map2)) ||
      !all(dim(map1) == dim(map2)) ||
      (nchan(map1) != 1) ||
      (nchan(map2) != 1)
  ) {
    stop(
      "'map1' and 'map2' must be single-channel images with the same dimensions and bit depth."
    )
  }

  interp <- switch(
    interpolation,
    nearest = 0,
    linear = 1,
    cubic = 2,
    Lanczos = 4,
    stop("This is not a valid interpolation method.")
  )

  border_mode <- switch(
    border_type,
    constant = 0,
    replicate = 1,
    reflect = 2,
    wrap = 3,
    reflect_101 = 4,
    transparent = 5,
    stop(
      "'border_type' must be one of: constant, replicate, reflect, wrap, reflect_101, transparent."
    )
  )

  if (isImage(target)) {
    if (identical(image, target)) {
      stop("'image' and 'target' cannot be the same Image object.")
    }

    if (!all(dim(target)[1:2] == dim(map1)[1:2])) {
      stop("'target' must have the same dimensions as 'map1'.")
    }

    if (
      (nchan(target) != nchan(image)) || (bitdepth(target) != bitdepth(image))
    ) {
      stop(
        "'target' must have the same bit depth and number of channels as 'image'."
      )
    }

    `_remap`(
      image,
      map1,
      map2,
      interp,
      border_mode,
      col2bgr(
        border_color,
        alpha = TRUE,
        scale = scale,
        image = image
      ),
      target
    )
  } else if (target == "new") {
    out <- zeros(
      nrow(map1),
      ncol(map1),
      nchan(image),
      bitdepth(image)
    )
    `_remap`(
      image,
      map1,
      map2,
      interp,
      border_mode,
      col2bgr(
        border_color,
        alpha = TRUE,
        scale = scale,
        image = image
      ),
      out
    )
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}
