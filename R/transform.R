#' @title Perspective Transformation Between Two Planes
#'
#' @description \code{findHomography} computes a perspective transformation
#'  between two planes.
#'
#' @param from A Nx2 matrix indicating the location (x, y) of N points in the
#'  source image.
#'
#' @param to A Nx2 matrix indicating the location (x, y) of N points in the
#'  destination image. The order of the points must correspond to the order in
#'  \code{from}.
#'
#' @param from_dim A vector which first two elements indicate the number of rows
#'  and columns of the source image.
#'
#' @param to_dim A vector which first two elements indicate the number of rows
#'  and columns of the destination image. If not specified, \code{from_dim} will
#'  be used as a default.
#'
#' @param method A character string indicating the method used to compute a
#'  homography matrix. It can be one of the followings: "LS" (least-square),
#'  "RANSAC" (RANSAC-based robust method; the default), "LMEDS" (Least-Median
#'  robust method), or "RHO" (PROSAC-based robust method).
#'
#' @param ransac_reproj_th Maximum allowed reprojection error to treat a point
#'  pair as an inlier (used in the RANSAC and RHO methods only). If `from` and
#'  `to` are measured in pixels, it usually makes sense to set this parameter
#'  somewhere in the range of 1 to 10.
#'
#' @param max_it The maximum number of RANSAC iterations.
#'
#' @param conf Confidence level, between 0 and 1.
#'
#' @return A 3x3 homography matrix.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{getPerspectiveTransform}}, \code{\link{getAffineTransform}},
#'  \code{\link{warpPerspective}}
#'
#' @examples
#' src <- cbind(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1))
#' dst <- src + 1
#' findHomography(src, dst, c(10, 10))
#'
#' @export
findHomography <- function(
  from,
  to,
  from_dim,
  to_dim = from_dim,
  method = "RANSAC",
  ransac_reproj_th = 3,
  max_it = 2000,
  conf = 0.95
) {
  if (!all(dim(from) == dim(to))) {
    stop("'from' and 'to' must have the same dimensions.")
  }

  if (ncol(from) != 2 | ncol(to) != 2) {
    stop("'from' and 'to' must have only two columns.")
  }

  from[, 1] <- from[, 1] - 1
  from[, 2] <- -from[, 2] + from_dim[1]
  to[, 1] <- to[, 1] - 1
  to[, 2] <- -to[, 2] + from_dim[1] - (from_dim[1] - to_dim[1])

  dim(from) <- c(nrow(from), 1, 2)
  dim(to) <- c(nrow(to), 1, 2)

  `_findHomography`(
    from,
    to,
    switch(
      method,
      "LS" = 0,
      "RANSAC" = 4,
      "LMEDS" = 8,
      "RHO" = 16,
      stop(
        "This is not a valid method. 'homography_method'
                                  must be one of 'LS', 'RANSAC', 'LMEDS', or 'RHO'."
      )
    ),
    ransac_reproj_th,
    max_it,
    conf
  )
}


#' @title Enhanced Correlation Coefficient Value
#'
#' @description \code{computeECC} computes the Enhanced Correlation Coefficient
#'  (ECC) value between two images.
#'
#' @param template A grayscale \code{\link{Image}} object.
#'
#' @param image A grayscale \code{\link{Image}} object of the same dimensions as
#'  \code{template}.
#'
#' @param mask A binary \code{\link{Image}} object of the same dimensions as
#'  \code{template}. Only the pixels of \code{image} where \code{mask} is
#'  nonzero are used in the computation. If \code{NULL}, all pixels are used.
#'
#' @return A numerical value.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{findTransformECC}}
#'
#' @references Evangelidis, G. D., and Psarakis, E. Z. (2008). Parametric image
#'  alignment using enhanced correlation coefficient maximization. IEEE Trans.
#'  Pattern Anal. Mach. Intell. 30, 1858–1865. doi:10.1109/TPAMI.2008.113.
#'
#' @examples
#' file1 <- system.file("sample_img/balloon1.png", package = "Rvision")
#' file2 <- system.file("sample_img/balloon2.png", package = "Rvision")
#' balloon1 <- changeColorSpace(image(file1), "BGR", "GRAY")
#' balloon2 <- changeColorSpace(image(file2), "BGR", "GRAY")
#' computeECC(balloon1, balloon2)
#'
#' @export
computeECC <- function(template, image, mask = NULL) {
  if (!isImage(template)) {
    stop("'template' is not an Image object.")
  }

  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (nchan(template) != 1 | nchan(image) != 1) {
    stop("'template' and 'image' must be grayscale images.")
  }

  if (!all(dim(template) == dim(image))) {
    stop("'template' and 'image' must have the same dimensions.")
  }

  if (is.null(mask)) {
    mask <- ones(
      nrow(template),
      ncol(template),
      1,
      bitdepth(template)
    )
  }

  if (!isImage(mask)) {
    stop("'mask' must be an Image object.")
  }

  `_computeECC`(template, image, mask)
}


#' @title Enhanced Correlation Coefficient-based Geometric Transform
#'
#' @description \code{findTransformECC} computes the geometric transform between
#'  two images in terms of the Enhanced Correlation Coefficient criterion.
#'
#' @param template A grayscale \code{\link{Image}} object.
#'
#' @param image A grayscale \code{\link{Image}} object of the same dimensions as
#'  \code{template}.
#'
#' @param warp_matrix An initial mapping (warp) matrix. It must be a 3x3 matrix
#'  when \code{warp_mode} is set to "homography", a 2x3 matrix otherwise. If set
#'  to \code{NULL} (the default), it will be automatically initialized as an
#'  identity matrix with the appropriate dimensions.
#'
#' @param warp_mode A character string indicating the type of warping required
#'  to transform \code{image} into \code{template}. It can be any of the following:
#'  \describe{
#'   \item{"translation":}{simple translational transformation.}
#'   \item{"euclidean":}{Euclidean (rigid) transformation (translation + rotation).}
#'   \item{"affine" (default):}{affine transformation (Euclidean + shear; this
#'    transformation will preserve parallelism between lines).}
#'   \item{"homography":}{homography transformation (affine + perspective; this
#'    transformation does not preserve parallelism between lines).}
#'  }
#'
#' @param max_it The maximum number of iterations (default: 200).
#'
#' @param epsilon The convergene tolerance (default: 1e-3).
#'
#' @param mask A binary \code{\link{Image}} object of the same dimensions as
#'  \code{template}. Only the pixels of \code{image} where \code{mask} is
#'  nonzero are used in the computation. If \code{NULL}, all pixels are used.
#'
#' @param filt_size The size in pixels of a gaussian blur filter applied to the
#'  images before computation of the transform. When set to 0 (the default), no
#'  filtering is applied.
#'
#' @return A 2x3 or 3x3 (if \code{warp_mode = "homography"}) matrix.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{computeECC}}, \code{\link{findTransformORB}}
#'
#' @references Evangelidis, G. D., and Psarakis, E. Z. (2008). Parametric image
#'  alignment using enhanced correlation coefficient maximization. IEEE Trans.
#'  Pattern Anal. Mach. Intell. 30, 1858–1865. doi:10.1109/TPAMI.2008.113.
#'
#' @examples
#' file1 <- system.file("sample_img/balloon1.png", package = "Rvision")
#' file2 <- system.file("sample_img/balloon2.png", package = "Rvision")
#' balloon1 <- changeColorSpace(image(file1), "BGR", "GRAY")
#' balloon2 <- changeColorSpace(image(file2), "BGR", "GRAY")
#' findTransformECC(balloon1, balloon2)
#'
#' @export
findTransformECC <- function(
  template,
  image,
  warp_matrix = NULL,
  warp_mode = "affine",
  max_it = 200,
  epsilon = 1e-3,
  mask = NULL,
  filt_size = 0
) {
  if (!isImage(template)) {
    stop("'template' is not an Image object.")
  }

  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (nchan(template) != 1 | nchan(image) != 1) {
    stop("'template' and 'image' must be grayscale images.")
  }

  if (!all(dim(template) == dim(image))) {
    stop("'template' and 'image' must have the same dimensions.")
  }

  if (warp_mode == "homography") {
    if (is.null(warp_matrix)) {
      warp_matrix <- diag(1, 3, 3)
    } else {
      if (!all(dim(warp_matrix) == c(3, 3))) {
        stop("warp_matrix must be a 3x3 matrix.")
      }
    }
  } else {
    if (is.null(warp_matrix)) {
      warp_matrix <- diag(1, 2, 3)
    } else {
      if (!all(dim(warp_matrix) == c(2, 3))) {
        stop("warp_matrix must be a 2x3 matrix.")
      }
    }
  }

  if (is.null(mask)) {
    mask <- ones(
      nrow(template),
      ncol(template),
      1,
      bitdepth(template)
    )
  }

  if (!isImage(mask)) {
    stop("'mask' must be an Image object.")
  }

  `_findTransformECC`(
    template,
    image,
    warp_matrix,
    switch(
      warp_mode,
      "translation" = 0,
      "euclidean" = 1,
      "affine" = 2,
      "homography" = 3,
      stop(
        "This is not a valid transformation. 'warp_mode' must be one of 'translation', 'euclidean', 'affine', or 'homography'."
      )
    ),
    max_it,
    epsilon,
    mask,
    filt_size
  )
}


#' @title ORB-based Geometric Transform
#'
#' @description \code{findTransformORB} computes the geometric transform between
#'  two images in terms of the ORB feature detector.
#'
#' @param template A grayscale \code{\link{Image}} object.
#'
#' @param image A grayscale \code{\link{Image}} object of the same dimensions as
#'  \code{template}.
#'
#' @param warp_mode A character string indicating the type of warping required
#'  to transform \code{image} into \code{template}. It can be any of the following:
#'  \describe{
#'   \item{"affine" (default):}{affine transformation (Euclidean + shear; this
#'    transformation will preserve parallelism between lines).}
#'   \item{"homography":}{homography transformation (affine + perspective; this
#'    transformation does not preserve parallelism between lines).}
#'  }
#'
#' @param max_features The maximum number of features to extract (default: 500).
#'
#' @param descriptor_matcher A character string indicating the type of the
#'  descriptor matcher to use. It can be one of the followings: "BruteForce",
#'  "BruteForce-L1", "BruteForce-Hamming" (the default), "BruteForce-Hamming(2)",
#'  or "FlannBased".
#'
#' @param match_frac The fraction of top matches to keep (default: 0.15).
#'
#' @param homography_method A character string indicating the method used to
#'  compute a homography matrix. It can be one of the followings: "LS"
#'  (least-square), "RANSAC" (RANSAC-based robust method; the default), "LMEDS"
#'  (Least-Median robust method), or "RHO" (PROSAC-based robust method).
#'
#' @return A 2x3 or 3x3 (if \code{warp_mode = "homography"}) matrix.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{findTransformECC}}
#'
#' @references Evangelidis, G. D., and Psarakis, E. Z. (2008). Parametric image
#'  alignment using enhanced correlation coefficient maximization. IEEE Trans.
#'  Pattern Anal. Mach. Intell. 30, 1858–1865. doi:10.1109/TPAMI.2008.113.
#'
#' @examples
#' file1 <- system.file("sample_img/balloon1.png", package = "Rvision")
#' file2 <- system.file("sample_img/balloon2.png", package = "Rvision")
#' balloon1 <- changeColorSpace(image(file1), "BGR", "GRAY")
#' balloon2 <- changeColorSpace(image(file2), "BGR", "GRAY")
#' findTransformORB(balloon1, balloon2)
#'
#' @export
findTransformORB <- function(
  template,
  image,
  warp_mode = "affine",
  max_features = 500,
  descriptor_matcher = "BruteForce-Hamming",
  match_frac = 0.15,
  homography_method = "RANSAC"
) {
  if (!isImage(template)) {
    stop("'template' is not an Image object.")
  }

  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (nchan(template) != 1 | nchan(image) != 1) {
    stop("'template' and 'image' must be grayscale images.")
  }

  if (warp_mode == "affine" & !(homography_method %in% c("RANSAC", "LSMEDS"))) {
    stop(
      "When warp_mode='affine', homography_method can only be one of 'RANSAC' or 'LSMEDS'."
    )
  }

  if (
    !(descriptor_matcher %in%
      c(
        "BruteForce",
        "BruteForce-L1",
        "BruteForce-Hamming",
        "BruteForce-Hamming(2)",
        "FlannBased"
      ))
  ) {
    stop("Invalid descriptor matcher.")
  }

  `_findTransformORB`(
    template,
    image,
    switch(
      warp_mode,
      "affine" = 2,
      "homography" = 3,
      stop(
        "This is not a valid transformation. 'warp_mode' must be one of 'affine' or 'homography'."
      )
    ),
    max_features,
    descriptor_matcher,
    match_frac,
    switch(
      homography_method,
      "LS" = 0,
      "RANSAC" = 4,
      "LMEDS" = 8,
      "RHO" = 16,
      stop(
        "This is not a valid method. 'homography_method'
                                  must be one of 'LS', 'RANSAC', 'LMEDS', or 'RHO'."
      )
    )
  )
}


# Intent: rotate an Image clockwise by angle degrees around center (Rvision
# coordinates) and zoom it by scale, so 2 makes objects twice as large. The
# size of the image does not change.
#' @title Image Rotation and Scaling
#'
#' @description \code{rotateScale} rotates (clockwise) and scales an image using
#'  the \code{\link{warpAffine}} function.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param center A 2-elements vector indicating the location (x, y) of the
#'  center of the rotation in the source image, where x is the column and y is
#'  the row. It defaults to the center of the image.
#'
#' @param angle A finite number, the clockwise rotation angle in degrees
#'  (default: 90).
#'
#' @param scale A finite number above 0, the zoom factor (default: 1). With 2,
#'  objects become twice as large. The size of the image does not change.
#'
#' @param ... Additional parameters for the \code{\link{warpAffine}} function,
#'  except \code{warp_matrix} and \code{inverse_map}.
#'
#' @return An \code{\link{Image}} object. If \code{target} is \code{"self"} or an
#'  \code{\link{Image}} object, the function returns nothing and modifies it.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{warpAffine}}
#'
#' @examples
#' img <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' img_rotated <- rotateScale(img, c(50, 50), 45, 1)
#'
#' @export
rotateScale <- function(
  image,
  center = (dim(image)[2:1] + 1) / 2,
  angle = 90,
  scale = 1,
  ...
) {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (
    !is.numeric(center) ||
      is.object(center) ||
      length(center) != 2 ||
      !all(is.finite(center))
  ) {
    stop("'center' must be a vector of 2 finite numbers.")
  }

  if (
    !is.numeric(angle) ||
      is.object(angle) ||
      length(angle) != 1 ||
      !is.finite(angle)
  ) {
    stop("'angle' must be a single finite number.")
  }

  if (
    !is.numeric(scale) ||
      is.object(scale) ||
      length(scale) != 1 ||
      !is.finite(scale) ||
      scale <= 0
  ) {
    stop("'scale' must be a single finite number above 0.")
  }

  center[1] <- center[1] - 1
  center[2] <- -center[2] + nrow(image)

  # OpenCV's matrix maps source to output and turns counterclockwise
  m <- `_getRotationMatrix2D`(center, -angle, scale)
  warpAffine(image, m, inverse_map = FALSE, ...)
}


# Intent: turn an Image by 90 or 180 degrees without interpolation, as seen when
# it is displayed. A 90 degree turn swaps height and width. The result keeps the
# channels, bit depth and device of the source.
#' @title Image Rotation In 90-Degree Increments
#'
#' @description \code{rotate} rotates an image in multiples of 90 degrees.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param rotation A character string indicating the desired rotation:
#'  \describe{
#'   \item{"CLOCKWISE" (default):}{rotate by 90 degrees clockwise.}
#'   \item{"COUNTER":}{rotate by 90 degrees counterclockwise.}
#'   \item{"180":}{rotate by 180 degrees.}
#'  }
#'
#' @param target The location where the results should be stored. It can take 3
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast and will not replace the
#'    content of \code{image} but will replace that of \code{target}.
#'    \code{target} must have the number of channels and bit depth of
#'    \code{image}, and the dimensions of the rotated image, or an error is
#'    thrown.}
#'  }
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. If \code{target} is an \code{\link{Image}} object, the function
#'  returns nothing and modifies that \code{\link{Image}} object in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{rotateScale}}
#'
#' @examples
#' img <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' img_rotated <- rotate(img)
#'
#' @export
rotate <- function(image, rotation = "CLOCKWISE", target = "new") {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  codes <- c("CLOCKWISE" = 0, "COUNTER" = 2, "180" = 1)
  if (!isString(rotation) || !(rotation %in% names(codes))) {
    stop("'rotation' must be one of: ", toString(names(codes)), ".")
  }
  code <- codes[[rotation]]

  if (isImage(target)) {
    checkTarget(
      target,
      if (code %in% c(0, 2)) ncol(image) else nrow(image),
      if (code %in% c(0, 2)) nrow(image) else ncol(image),
      nchan(image),
      bitdepth(image)
    )

    `_rotate`(image, code, target)
  } else if (identical(target, "new")) {
    out <- `_emptyImage`()
    if (onGPU(image)) {
      `_toGPU`(out)
    }
    `_rotate`(image, code, out)
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}


# Intent: apply a 2 x 3 affine matrix to an Image. The matrix uses OpenCV
# coordinates (y down, from 0) and, by default, maps output pixels to source
# pixels. The result keeps the channels, bit depth and device of the source.
#' @title Affine Transformation
#'
#' @description \code{warpAffine} applies an affine transformation to an image.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param warp_matrix A numeric matrix with 2 rows, 3 columns and finite values.
#'  It uses OpenCV coordinates: x increases to the right and y increases
#'  \strong{downward}, both counted from 0 at the top-left pixel. This differs
#'  from the other Rvision coordinates, where y increases upward.
#'
#' @param interp_mode A character string indicating the interpolation method to
#'  be used. It can be
#'  any of the following:
#'  \describe{
#'   \item{"nearest":}{nearest neighbor interpolation.}
#'   \item{"linear" (the default):}{bilinear interpolation.}
#'   \item{"cubic":}{bicubic interpolation.}
#'   \item{"area":}{resampling using pixel area relation. It may be a preferred
#'    method for image decimation, as it gives moiré-free results, but when the
#'    image is zoomed, it is similar to the nearest neighbor method.}
#'   \item{"lanczos4":}{Lanczos interpolation over 8x8 neighborhood.}
#'  }
#'
#' @param inverse_map TRUE (the default) if \code{warp_matrix} maps each output
#'  pixel to its source position. FALSE if it maps source to output.
#'
#' @param border_type A character string indicating the extrapolation method to
#'  use when filling empty pixels created during the transformation. It can be
#'  any of the following:
#'  \describe{
#'   \item{"constant" (the default):}{\code{iiiiii|abcdefgh|iiiiii} with \code{i}
#'    specified by \code{border_color}.}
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
#' @param border_color A single R color specification compatible with
#'  \code{\link{col2bgr}} representing the color of the border
#'  (default: "#00000000", black that is transparent on 4-channel images).
#'  With \code{border_type = "transparent"}, this color is not used: pixels
#'  with no source pixel keep the values that \code{target} already has.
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
#'    \code{target} must have the rows and columns given by \code{output_size},
#'    and the same bit depth and number of channels as \code{image}, or an error
#'    is thrown.}
#'  }
#'
#' @param output_size A vector of two finite whole numbers between 1 and
#'  2147483647, giving the rows and columns of the output image. Defaults to the
#'  dimensions of \code{image}. Ignored if \code{target="self"}.
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object, on the GPU if \code{image} is on the GPU. If \code{target="self"},
#'  the function returns nothing and modifies \code{image} in place. If
#'  \code{target} is an \code{\link{Image}} object, the function returns nothing
#'  and modifies that \code{\link{Image}} object in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{warpPerspective}}, \code{\link{findTransformECC}}
#'
#' @examples
#' file1 <- system.file("sample_img/balloon1.png", package = "Rvision")
#' file2 <- system.file("sample_img/balloon2.png", package = "Rvision")
#' balloon1 <- changeColorSpace(image(file1), "BGR", "GRAY")
#' balloon2 <- changeColorSpace(image(file2), "BGR", "GRAY")
#' ecc <- findTransformORB(balloon1, balloon2)
#' balloon2_transformed <- warpAffine(balloon2, ecc)
#'
#' @export
warpAffine <- function(
  image,
  warp_matrix,
  interp_mode = "linear",
  inverse_map = TRUE,
  border_type = "constant",
  border_color = "#00000000",
  target = "new",
  output_size = dim(image)[1:2],
  scale = TRUE
) {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (
    !is.matrix(warp_matrix) ||
      !is.numeric(warp_matrix) ||
      !identical(dim(warp_matrix), c(2L, 3L)) ||
      !all(is.finite(warp_matrix))
  ) {
    stop(
      "'warp_matrix' must be a numeric matrix with 2 rows, 3 columns and ",
      "finite values."
    )
  }

  interp_modes <- c("nearest", "linear", "cubic", "area", "lanczos4")
  interp_vals <- 0:4
  if (!isString(interp_mode) || !(interp_mode %in% interp_modes)) {
    stop("'interp_mode' must be one of: ", toString(interp_modes), ".")
  }

  border_types <- c(
    "constant",
    "replicate",
    "reflect",
    "wrap",
    "reflect_101",
    "transparent"
  )
  border_vals <- 0:5
  if (!isString(border_type) || !(border_type %in% border_types)) {
    stop(
      "'border_type' must be one of: ",
      toString(border_types),
      "."
    )
  }

  if (!isTRUE(inverse_map) && !isFALSE(inverse_map)) {
    stop("'inverse_map' must be TRUE or FALSE.")
  }

  if (length(border_color) != 1) {
    stop("'border_color' must be a single color.")
  }

  # is.object() rejects classed numbers such as integer64
  if (
    !identical(target, "self") &&
      (!is.numeric(output_size) ||
        is.object(output_size) ||
        length(output_size) != 2 ||
        any(
          !is.finite(output_size) |
            output_size %% 1 != 0 |
            output_size < 1 |
            output_size > .Machine$integer.max
        ))
  ) {
    stop(
      "'output_size' must contain two finite whole numbers ",
      "between 1 and 2147483647."
    )
  }

  if (isImage(target)) {
    checkTarget(
      target,
      output_size[1],
      output_size[2],
      nchan(image),
      bitdepth(image)
    )
    `_warpAffine`(
      image,
      warp_matrix,
      interp_vals[interp_modes == interp_mode] + inverse_map * 16,
      border_vals[border_type == border_types],
      col2bgr(
        border_color,
        alpha = TRUE,
        scale = scale,
        image = image
      ),
      target
    )
  } else if (identical(target, "self")) {
    `_warpAffine`(
      image,
      warp_matrix,
      interp_vals[interp_modes == interp_mode] + inverse_map * 16,
      border_vals[border_type == border_types],
      col2bgr(
        border_color,
        alpha = TRUE,
        scale = scale,
        image = image
      ),
      image
    )
  } else if (identical(target, "new")) {
    out <- zeros(
      output_size[1],
      output_size[2],
      nchan(image),
      bitdepth(image)
    )
    if (onGPU(image)) {
      toGPU(out)
    }
    `_warpAffine`(
      image,
      warp_matrix,
      interp_vals[interp_modes == interp_mode] + inverse_map * 16,
      border_vals[border_type == border_types],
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
    stop("'target' must be an Image object, \"self\" or \"new\".")
  }
}


#' @title Perspective Transform
#'
#' @description \code{getPerspectiveTransform} computes the matrix of a perspective
#'  transform from 4 pairs of corresponding points in a source and destination
#'  image.
#'
#' @param from A 4x2 matrix indicating the location (x, y) of 4 points in the
#'  source image.
#'
#' @param to A 4x2 matrix indicating the location (x, y) of 4 points in the
#'  destination image. The order of the points must correspond to the order in
#'  \code{from}.
#'
#' @param from_dim A vector which first two elements indicate the number of rows
#'  and columns of the source image.
#'
#' @param to_dim A vector which first two elements indicate the number of rows
#'  and columns of the destination image. If not specified, \code{from_dim} will
#'  be used as a default.
#'
#' @return A 3x3 matrix.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{warpPerspective}}, \code{\link{findHomography}}
#'
#' @examples
#' from <- matrix(c(1, 1, 2, 5, 6, 5, 5, 1), nrow = 4, byrow = TRUE)
#' to <- matrix(c(1, 1, 1, 5, 5, 5, 5, 1), nrow = 4, byrow = TRUE)
#' getPerspectiveTransform(from, to, c(1080, 1920), c(1080, 1920))
#'
#' @export
getPerspectiveTransform <- function(from, to, from_dim, to_dim = from_dim) {
  if (any(dim(from) != c(4, 2)) | any(dim(to) != c(4, 2))) {
    stop("'from' and 'to' must be 4x2 matrices.")
  }

  from[, 1] <- from[, 1] - 1
  from[, 2] <- -from[, 2] + from_dim[1]
  to[, 1] <- to[, 1] - 1
  to[, 2] <- -to[, 2] + from_dim[1] - (from_dim[1] - to_dim[1])

  `_getPerspectiveTransform`(from, to)
}


#' @title Affine Transform
#'
#' @description \code{getAffineTransform} computes the matrix of an affine
#'  transform from 4 pairs of corresponding points in a source and destination
#'  image.
#'
#' @param from A 4x2 matrix indicating the location (x, y) of 4 points in the
#'  source image.
#'
#' @param to A 4x2 matrix indicating the location (x, y) of 4 points in the
#'  destination image. The order of the points must correspond to the order in
#'  \code{from}.
#'
#' @param from_dim A vector which first two elements indicate the number of rows
#'  and columns of the source image.
#'
#' @param to_dim A vector which first two elements indicate the number of rows
#'  and columns of the destination image. If not specified, \code{from_dim} will
#'  be used as a default.
#'
#' @return A 2x3 matrix.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{warpAffine}}, \code{\link{findHomography}}
#'
#' @examples
#' from <- matrix(c(1, 1, 2, 5, 6, 5, 5, 1), nrow = 4, byrow = TRUE)
#' to <- matrix(c(1, 1, 1, 5, 5, 5, 5, 1), nrow = 4, byrow = TRUE)
#' getAffineTransform(from, to, c(1080, 1920), c(1080, 1920))
#'
#' @export
getAffineTransform <- function(from, to, from_dim, to_dim = from_dim) {
  if (any(dim(from) != c(4, 2)) | any(dim(to) != c(4, 2))) {
    stop("'from' and 'to' must be 4x2 matrices.")
  }

  from[, 1] <- from[, 1] - 1
  from[, 2] <- -from[, 2] + from_dim[1]
  to[, 1] <- to[, 1] - 1
  to[, 2] <- -to[, 2] + from_dim[1] - (from_dim[1] - to_dim[1])

  `_getAffineTransform`(from, to)
}


#' @title Perspective Transformation
#'
#' @description \code{warpPerspective} applies a perspective transformation to
#'  an image.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param warp_matrix A 3x3 numeric matrix.
#'
#' @param interp_mode A character string indicating the interpolation method to
#'  be used. It can be
#'  any of the following:
#'  \describe{
#'   \item{"nearest":}{nearest neighbor interpolation.}
#'   \item{"linear" (the default):}{bilinear interpolation.}
#'   \item{"cubic":}{bicubic interpolation.}
#'   \item{"area":}{resampling using pixel area relation. It may be a preferred
#'    method for image decimation, as it gives moiré-free results, but when the
#'    image is zoomed, it is similar to the nearest neighbor method.}
#'   \item{"lanczos4":}{Lanczos interpolation over 8x8 neighborhood.}
#'   \item{"linear_exact":}{bit exact bilinear interpolation.}
#'   \item{"nearest_exact":}{Bit exact nearest neighbor interpolation. This will
#'    produce same results as the nearest neighbor method in PIL, scikit-image
#'    or Matlab.}
#'   \item{"fill_outliers":}{fills all of the destination image pixels. If some
#'    of them correspond to outliers in the source image, they are set to zero.}
#'  }
#'
#' @param inverse_map A logical. TRUE if \code{warp_matrix} represents an inverse
#'  transformation. If FALSE, \code{warp_matrix} will be inverted.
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
#'   \item{"self":}{the results are stored back into \code{image} (faster but
#'    destructive).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast and will not replace the
#'    content of \code{image} but will replace that of \code{target}. Note that
#'    \code{target} must have the rows and columns given by \code{output_size},
#'    and the same bit depth and number of channels as \code{image}, or an error
#'    is thrown.}
#'  }
#'
#' @param output_size A vector of two finite whole numbers between 1 and
#'  2147483647, giving the rows and columns of the output image. Defaults to the
#'  dimensions of \code{image}. Ignored if \code{target="self"}.
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. If \code{target="self"}, the function returns nothing and modifies
#'  \code{image} in place. If \code{target} is an \code{\link{Image}} object,
#'  the function returns nothing and modifies that \code{\link{Image}} object in
#'  place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{warpPerspective}}, \code{\link{findTransformECC}},
#'  \code{\link{findHomography}}
#'
#' @examples
#' file1 <- system.file("sample_img/balloon1.png", package = "Rvision")
#' file2 <- system.file("sample_img/balloon2.png", package = "Rvision")
#' balloon1 <- changeColorSpace(image(file1), "BGR", "GRAY")
#' balloon2 <- changeColorSpace(image(file2), "BGR", "GRAY")
#' ecc <- findTransformORB(balloon1, balloon2, warp_mode = "homography")
#' balloon2_transformed <- warpPerspective(balloon2, ecc)
#'
#' @export
warpPerspective <- function(
  image,
  warp_matrix,
  interp_mode = "linear",
  inverse_map = TRUE,
  border_type = "constant",
  border_color = "#00000000",
  target = "new",
  output_size = dim(image)[1:2],
  scale = TRUE
) {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (!all(dim(warp_matrix) == c(3, 3))) {
    stop("'warp_matrix' should have exactly 3 rows and 3 columns.")
  }

  interp_modes <- c(
    "nearest",
    "linear",
    "cubic",
    "area",
    "lanczos4",
    "linear_exact",
    "nearest_exact",
    "fill_outliers"
  )
  interp_vals <- c(0:6, 8)
  if (!all(interp_mode %in% interp_modes)) {
    stop("This is not a valid combination of interpolation modes.")
  }

  border_types <- c(
    "constant",
    "replicate",
    "reflect",
    "wrap",
    "reflect_101",
    "transparent"
  )
  border_vals <- 0:5
  if (!(border_type %in% border_types)) {
    stop(
      "'border_type' must be one of: ",
      toString(border_types),
      "."
    )
  }

  if (!is.logical(inverse_map)) {
    stop("inverse_map must be a logical.")
  }

  if (
    !identical(target, "self") &&
      any(
        !is.finite(output_size) |
          output_size %% 1 != 0 |
          output_size < 1 |
          output_size > .Machine$integer.max
      )
  ) {
    stop(
      "'output_size' must contain two finite whole numbers ",
      "between 1 and 2147483647."
    )
  }

  if (isImage(target)) {
    checkTarget(
      target,
      output_size[1],
      output_size[2],
      nchan(image),
      bitdepth(image)
    )
    `_warpPerspective`(
      image,
      warp_matrix,
      interp_vals[interp_modes == interp_mode] + inverse_map * 16,
      border_vals[border_type == border_types],
      col2bgr(
        border_color,
        alpha = TRUE,
        scale = scale,
        image = image
      ),
      target
    )
  } else if (target == "self") {
    `_warpPerspective`(
      image,
      warp_matrix,
      interp_vals[interp_modes == interp_mode] + inverse_map * 16,
      border_vals[border_type == border_types],
      col2bgr(
        border_color,
        alpha = TRUE,
        scale = scale,
        image = image
      ),
      image
    )
  } else if (target == "new") {
    out <- zeros(
      output_size[1],
      output_size[2],
      nchan(image),
      bitdepth(image)
    )
    `_warpPerspective`(
      image,
      warp_matrix,
      interp_vals[interp_modes == interp_mode] + inverse_map * 16,
      border_vals[border_type == border_types],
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
    stop("'target' must be an Image object, \"self\" or \"new\".")
  }
}


#' @title Polar Transformation
#'
#' @description \code{warpPolar} remaps an image to polar or semilog-polar
#'  coordinates space.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param center A numeric vector of length 2 giving the x (column) and y (row)
#'  coordinates of the center of the transformation. The default is the center
#'  of the image.
#'
#' @param max_radius A number. The radius of the bounding circle to transform.
#'
#' @param mode A character string indicating the type of polar mapping. It can
#'  be
#'  any of the following:
#'  \describe{
#'   \item{"linear" (the default):}{linear polar mapping.}
#'   \item{"log":}{semilog-polar mapping.}
#'  }
#'
#' @param interp_mode A character string indicating the interpolation method to
#'  be used. It can be
#'  any of the following:
#'  \describe{
#'   \item{"nearest":}{nearest neighbor interpolation.}
#'   \item{"linear" (the default):}{bilinear interpolation.}
#'   \item{"cubic":}{bicubic interpolation.}
#'   \item{"area":}{resampling using pixel area relation. It may be a preferred
#'    method for image decimation, as it gives moiré-free results, but when the
#'    image is zoomed, it is similar to the nearest neighbor method.}
#'   \item{"lanczos4":}{Lanczos interpolation over 8x8 neighborhood.}
#'   \item{"linear_exact":}{bit exact bilinear interpolation.}
#'   \item{"nearest_exact":}{Bit exact nearest neighbor interpolation. This will
#'    produce same results as the nearest neighbor method in PIL, scikit-image
#'    or Matlab.}
#'   \item{"fill_outliers":}{fills all of the destination image pixels. If some
#'    of them correspond to outliers in the source image, they are set to zero.}
#'  }
#'
#' @param inverse_map A logical. TRUE if \code{image} is a polar or semilog-polar
#'  transformed image and you want to inverse that transformation. If FALSE,
#'  then the image will be transformed (the default).
#'
#' @param target The location where the results should be stored. It can take 2
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast and will not replace the
#'    content of \code{image} but will replace that of \code{target}. Note that
#'    \code{target} must have the rows and columns given by \code{output_size},
#'    and the same bit depth and number of channels as \code{image}, or an error
#'    is thrown.}
#'  }
#'
#' @param output_size A vector of two finite whole numbers between 1 and
#'  2147483647, giving the rows and columns of the output image. Defaults to the
#'  dimensions of \code{image}.
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. If \code{target} is an \code{\link{Image}} object, the function
#'  returns nothing and modifies that \code{\link{Image}} object in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @examples
#' file <- system.file("sample_img/dots.jpg", package = "Rvision")
#' dots <- changeColorSpace(image(file), "BGR", "GRAY")
#' dots_polar <- warpPolar(dots)
#' dots_log_polar <- warpPolar(dots, mode = "log")
#'
#' @export
warpPolar <- function(
  image,
  center = (dim(image)[2:1] + 1) / 2,
  max_radius = min(dim(image)[1:2]) / 2,
  mode = "linear",
  interp_mode = "linear",
  inverse_map = FALSE,
  target = "new",
  output_size = dim(image)[1:2]
) {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (length(output_size) != 2 || !is.numeric(output_size)) {
    stop("'output_size' should be a numeric vector of length 2.")
  }

  modes <- c("linear", "log")
  if (!(is.character(mode) && length(mode) == 1 && mode %in% modes)) {
    stop("mode must be 'linear' or 'log'.")
  }

  interp_modes <- c(
    "nearest",
    "linear",
    "cubic",
    "area",
    "lanczos4",
    "linear_exact",
    "nearest_exact",
    "fill_outliers"
  )
  interp_vals <- c(0:6, 8)
  if (!all(interp_mode %in% interp_modes)) {
    stop("This is not a valid combination of interpolation modes.")
  }

  if (!is.logical(inverse_map)) {
    stop("inverse_map must be a logical.")
  }

  flags <- interp_vals[interp_modes == interp_mode] +
    inverse_map * 16 +
    (mode == "log") * 256

  if (
    any(
      !is.finite(output_size) |
        output_size %% 1 != 0 |
        output_size < 1 |
        output_size > .Machine$integer.max
    )
  ) {
    stop(
      "'output_size' must contain two finite whole numbers ",
      "between 1 and 2147483647."
    )
  }

  if (isImage(target)) {
    checkTarget(
      target,
      output_size[1],
      output_size[2],
      nchan(image),
      bitdepth(image)
    )
    `_warpPolar`(image, center, max_radius, flags, target)
  } else if (target == "new") {
    out <- zeros(
      output_size[1],
      output_size[2],
      nchan(image),
      bitdepth(image)
    )
    `_warpPolar`(image, center, max_radius, flags, out)
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}


#' @title Distance Transform
#'
#' @description \code{distanceTransform} calculates the distance to the closest
#'  zero pixel for each pixel of the source image.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param distance_type A character string indicating the type of distance
#'  to be calculated. It can be any of the following:
#'  \describe{
#'   \item{"L1" (the default):}{\code{distance = |x1-x2| + |y1-y2|}.}
#'   \item{"L2":}{the simple euclidean distance.}
#'   \item{"C":}{\code{distance = max(|x1-x2|,|y1-y2|)}.}
#'   \item{"L12":}{L1-L2 metric. \code{distance = 2(sqrt(1+x*x/2) - 1))}.}
#'   \item{"FAIR":}{\code{distance = c^2(|x|/c-log(1+|x|/c)), c = 1.3998}.}
#'   \item{"WELSCH":}{\code{distance = c^2/2(1-exp(-(x/c)^2)), c = 2.9846}.}
#'   \item{"HUBER":}{\code{distance = |x|<c ? x^2/2 : c(|x|-c/2), c=1.345}.}
#'  }
#'
#' @param mask_size A numeric value indicating the size of the distance
#'  transform mask. It can be any of the following:
#'  \describe{
#'   \item{0:}{used only to indicate the Felzenszwalb algorithm when
#'    \code{distance_type = "L2"}.}
#'   \item{3 (the default):}{3x3 mask.}
#'   \item{5:}{5x5 mask.}
#'  }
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
#'    \code{target} must be a single-channel \code{\link{Image}} object with the
#'    dimensions of \code{image} and a 32F bit depth, or an error is thrown. 8U
#'    is also accepted if \code{distance_type = "L1"}.}
#'  }
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. If \code{target="self"}, the function returns nothing and modifies
#'  \code{image} in place. If \code{target} is an \code{\link{Image}} object,
#'  the function returns nothing and modifies that \code{\link{Image}} object in
#'  place.
#'
#' @return An \code{\link{Image}} object.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' changeColorSpace(balloon, "BGR", "GRAY", target = "self")
#' bin <- balloon < 200
#' dst <- distanceTransform(bin)
#'
#' @export
distanceTransform <- function(
  image,
  distance_type = "L1",
  mask_size = 3,
  target = "new"
) {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (nchan(image) != 1) {
    stop("'image' should be a grayscale object.")
  }

  if (min(image) > 0) {
    stop("There are no zero pixel in this image.")
  }

  if (!(mask_size %in% c(0, 3, 5))) {
    stop(
      "This is not a valid mask size. 'mask_size' must be one of 0, 3, or 5."
    )
  }

  dt <- switch(
    distance_type,
    "L1" = 1,
    "L2" = 2,
    "C" = 3,
    "L12" = 4,
    "FAIR" = 5,
    "WELSCH" = 6,
    "HUBER" = 7,
    stop(
      "This is not a valid distance type. 'distance_type' must be one of 'L1', 'L2', 'C', 'L12', 'FAIR', 'WELSCH', or 'HUBER'."
    )
  )

  if (isImage(target)) {
    depth <- if (distance_type == "L1" && bitdepth(target) == "8U") {
      "8U"
    } else {
      "32F"
    }
    checkTarget(target, nrow(image), ncol(image), 1, depth)
    `_distanceTransform`(image, dt, mask_size, target)
  } else if (target == "self") {
    `_distanceTransform`(image, dt, mask_size, image)
  } else if (target == "new") {
    out <- zeros(nrow(image), ncol(image), 1, "32F")
    `_distanceTransform`(image, dt, mask_size, out)
    out
  } else {
    stop("'target' must be an Image object, \"self\" or \"new\".")
  }
}


#' @title Fills a Connected Component with a Given Color.
#'
#' @description \code{floodFill} fills a connected component starting from a
#'  seed point with a specified color.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param seed A 2-element vector indicating the x and y coordinates of the seed
#'  point from where to start the filling.
#'
#' @param color A value or vector of any kind of R color specification
#'  compatible with \code{\link{col2bgr}} representing the color of the border
#'  (default: "white").
#'
#' @param lo_diff Maximal lower brightness/color difference between the
#'  currently observed pixel and one of its neighbors belonging to the component,
#'  or a seed pixel being added to the component (see Details). It can be a
#'  single value or a vector of the same length as the number \code{n} of
#'  channels in \code{image}. If it is shorter, its elements will be recycled.
#'  If it has more, only the first \code{n} elements will be used.
#'
#' @param up_diff Maximal upper brightness/color difference between the
#'  currently observed pixel and one of its neighbors belonging to the component,
#'  or a seed pixel being added to the component (see Details). It can be a
#'  single value or a vector of the same length as the number \code{n} of
#'  channels in \code{image}. If it is shorter, its elements will be recycled.
#'  If it has more, only the first \code{n} elements will be used.
#'
#' @param connectivity The connetivity neighborhood to decide whether 2 pixels
#'  are contiguous. This parameter can take two values:
#'  \describe{
#'   \item{4: }{the neighborhood of a pixel are the four pixels located above
#'    (north), below (south), to the left (west) and right (east) of the pixel.}
#'   \item{8 (the default): }{the neighborhood of a pixel includes the four
#'    4-neighbors and the four pixels along the diagonal directions (northeast,
#'    northwest, southeast, and southwest).}
#'  }
#'
#' @details The connectivity is determined by the color/brightness closeness of
#'  the neighbor pixels. The pixel at (x,y) is considered to belong to the
#'  repainted domain if:
#'  \itemize{
#'   \item{in case of a floating range:
#'    \itemize{
#'     \item{\code{image[x',y'] - lo_diff <= image[x,y] <= image[x',y'] + up_diff}}
#'    }
#'   }
#'   \item{in case of a fixed range:
#'    \itemize{
#'     \item{\code{image[seed$x,seed$y] − lo_diff <= image[x,y] <= image(seed$x,seed$y) + up_diff }}
#'    }
#'   }
#'  }
#'  where image[x′,y′] is the value of one of pixel neighbors that is already
#'  known to belong to the component. That is, to be added to the connected
#'  component, a color/brightness of the pixel should be close enough to:
#'  \itemize{
#'   \item{Color/brightness of one of its neighbors that already belong to the
#'    connected component in case of a floating range.}
#'   \item{Color/brightness of the seed point in case of a fixed range.}
#'  }
#'
#' @inheritParams col2bgr scale
#' @inheritSection col2bgr Image colors
#'
#' @return This function returns the number of pixels that were filled and
#'  modifies \code{image} in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{connectedComponents}}
#'
#' @examples
#' dots <- image(system.file("sample_img/dots.jpg", package = "Rvision"))
#' floodFill(dots, color = "green")
#'
#' @export
floodFill <- function(
  image,
  seed = c(1, 1),
  color = "white",
  lo_diff = 0,
  up_diff = 0,
  connectivity = 4,
  scale = TRUE
) {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (length(seed) != 2) {
    stop("'seed' should be a vector of length 2.")
  }

  if (!(connectivity %in% c(4, 8))) {
    stop("'connectivity' must be either 4 or 8.")
  }

  `_floodFill`(
    image,
    c(seed[1] - 1, -seed[2] + nrow(image)),
    col2bgr(
      color,
      alpha = TRUE,
      scale = scale,
      image = image
    ),
    rep(lo_diff, length.out = nchan(image)),
    rep(up_diff, length.out = nchan(image)),
    connectivity
  )
}


#' @title Look-up Table Transform
#'
#' @description \code{LUT} performs a look-up table transform of an
#'  \code{\link{Image}} object.
#'
#' @param image An 8-bit (8U) \code{\link{Image}} object.
#'
#' @param lut A look-up table. This should be a vector with 256 elements, or a
#'  \code{256 x n} matrix, with n corresponding to the number of channels in
#'  \code{image}. If \code{lut} is a vector and \code{image} has more than one
#'  channel, then \code{lut} is recycled for each channel.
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
#' @seealso \code{\link{Image}}, \code{\link{histmatch}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' high_contrast_lut <- 255 * pbeta(0:255 / 255, 4, 4)
#' high_contrast_balloon <- LUT(balloon, high_contrast_lut)
#'
#' @export
LUT <- function(image, lut, target = "new") {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (bitdepth(image) != "8U") {
    stop("The 'image' depth must be 8U.")
  }

  if (is.vector(lut)) {
    if (length(lut) != 256) {
      stop("'lut' should have 256 elements.")
    }

    im_lut <- image(array(lut, dim = c(1, 256, nchan(image))))
  }

  if (is.matrix(lut)) {
    if (nrow(lut) != 256) {
      stop("'lut' should have 256 rows")
    }

    if (ncol(lut) != nchan(image)) {
      stop(
        "'lut' should have the same number of columns as the number of channels in 'image'."
      )
    }

    im_lut <- image(array(lut, dim = c(1, 256, nchan(image))))
  }

  if (bitdepth(im_lut) != bitdepth(image)) {
    changeBitDepth(im_lut, bitdepth(image), target = "self")
  }

  if (isImage(target)) {
    checkTarget(
      target,
      nrow(image),
      ncol(image),
      nchan(image),
      bitdepth(image)
    )
    `_LUT`(image, im_lut, target)
  } else if (target == "self") {
    `_LUT`(image, im_lut, image)
  } else if (target == "new") {
    out <- cloneImage(image)
    `_LUT`(image, im_lut, out)
    out
  } else {
    stop("'target' must be an Image object, \"self\" or \"new\".")
  }
}


#' @title Histogram Matching/Specification
#'
#' @description \code{histmatch} transforms an \code{\link{Image}} object so
#'  that its histogram matches (approximately) that of another
#'  \code{\link{Image}} object.
#'
#' @param image An 8-bit (8U) \code{\link{Image}} object to transform.
#'
#' @param reference An 8-bit (8U) \code{\link{Image}} object which histogram
#'  will be used as a reference to transform \code{image}.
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
#' @seealso \code{\link{Image}}, \code{\link{histmatch}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' dots <- image(system.file("sample_img/dots.jpg", package = "Rvision"))
#' dots_matched <- histmatch(dots, balloon)
#'
#' @export
histmatch <- function(image, reference, target = "new") {
  if (!isImage(image) | !isImage(reference)) {
    stop("'image' and 'reference' must be Image objects.")
  }

  if (bitdepth(image) != "8U" | bitdepth(reference) != "8U") {
    stop("The 'image' and 'reference' depths must be 8U.")
  }

  if (nchan(reference) != nchan(image)) {
    stop("'image' and 'reference' must have the same number of channels.")
  }

  if (bitdepth(reference) != bitdepth(image)) {
    stop("'image' and 'reference' must have the same bit depth.")
  }

  cdf_target <- apply(
    imhist(reference)[, 1:nchan(reference) + 1, drop = FALSE],
    2,
    cumsum
  )
  cdf_image <- apply(
    imhist(image)[, 1:nchan(image) + 1, drop = FALSE],
    2,
    cumsum
  )

  map <- matrix(0, nrow = nrow(cdf_target), ncol = nchan(image))
  for (j in 1:nchan(reference)) {
    map[, j] <- apply(
      abs(outer(cdf_image[, j], cdf_target[, j], "-")),
      1,
      which.min
    ) -
      1
  }

  LUT(image, map, target)
}


#' @title Histogram Equalization
#'
#' @description \code{histEq} performs the histogram equalization of an image.
#'  The function equalizes the histogram of the input image using the following
#'  algorithm:
#'  \itemize{
#'   \item{Calculate the histogram of the image.}
#'   \item{Normalize the histogram so that the sum of histogram bins is 255.}
#'   \item{Compute the integral of the histogram.}
#'   \item{Transform the image using the integral of the histogram as a look-up
#'    table.}
#'  }
#'
#' @param image An 8-bit (8U) \code{\link{Image}} object to transform.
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
#'    \code{target} must have the dimensions and bit depth of \code{image}, with
#'    1 channel if \code{image} has 1 channel, and 3 channels otherwise, or an
#'    error is thrown.}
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
#' @seealso \code{\link{Image}}, \code{\link{histmatch}}, \code{\link{LUT}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' balloon_eq <- histEq(balloon)
#'
#' @export
histEq <- function(image, target = "new") {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (bitdepth(image) != "8U") {
    stop("The 'image' depth must be 8U.")
  }

  if (nchan(image) == 1) {
    if (isImage(target)) {
      checkTarget(target, nrow(image), ncol(image), 1, bitdepth(image))
      `_histEqGRAY`(image, target)
    } else if (target == "self") {
      `_histEqGRAY`(image, image)
    } else if (target == "new") {
      out <- cloneImage(image)
      `_histEqGRAY`(image, out)
      out
    } else {
      stop("'target' must be an Image object, \"self\" or \"new\".")
    }
  } else if (nchan(image) >= 3) {
    if (isImage(target)) {
      checkTarget(target, nrow(image), ncol(image), 3, bitdepth(image))
      `_histEqBGR`(image, target)
    } else if (target == "self") {
      `_histEqBGR`(image, image)
    } else if (target == "new") {
      out <- cloneImage(image)
      `_histEqBGR`(image, out)
      out
    } else {
      stop("'target' must be an Image object, \"self\" or \"new\".")
    }
  } else {
    stop("'image' must have 1 or 3 or more channels.")
  }
}


#' @title Segmentation with GrabCut Algorithm
#'
#' @description \code{grabCut} performs image segmentation (i.e., partition of
#'  the image into coherent regions) using the GrabCut method.
#'
#' @param image An 8-bit (8U), 3-channel \code{\link{Image}} object to segment.
#'
#' @param mask An 8-bit (8U), single-channel \code{\link{Image}} object. Each
#'  pixel can take any of the following 4 values:
#'  \describe{
#'     \item{0: }{an obvious background pixels.}
#'     \item{1: }{an obvious foreground (object) pixel.}
#'     \item{2: }{a possible background pixel.}
#'     \item{3: }{a possible foreground pixel.}
#'  }
#'
#' @param rect A vector defining the region of interest containing a segmented
#'  object. The pixels outside of the region of interest are marked as "obvious
#'  background". \code{rect} must be a 4-element numeric vector which elements
#'  correspond to - in this order - the x and y coordinates of the bottom left
#'  corner of the region of interest, and to its width and height. The parameter
#'  is only used when \code{mode="RECT"} (default: rep(1, 4)).
#'
#' @param bgdModel A 1x65, single-channel, 64-bit (64F) \code{\link{Image}}
#'  object to set and store the parameters of the background model.
#'
#' @param fgdModel A 1x65, single-channel, 64-bit (64F) \code{\link{Image}}
#'  object to set and store the parameters of the foreground model.
#'
#' @param iter Number of iterations (default: 1) the algorithm should make
#'  before returning the result. Note that the result can be refined with
#'  further calls with \code{mode="MASK"} or \code{mode="MASK"}.
#'
#' @param mode A character string indicating the operation mode of the function.
#'  It can be any of the following:
#'  \describe{
#'     \item{"RECT": }{The function initializes the state and the mask using the
#'      provided \code{rect}. After that it runs \code{iter} iterations of the
#'      algorithm.}
#'     \item{"MASK":}{The function initializes the state using the provided
#'      \code{mask}.}
#'     \item{"EVAL":}{The value means that the function should just resume.}
#'     \item{"FREEZE":}{The value means that the function should just run the
#'      grabCut algorithm (a single iteration) with the fixed model.}
#'  }
#'
#' @return This function returns nothing. It modifies in place \code{mask},
#'  \code{bgdModel}, and \code{fgdModel}.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' mask <- zeros(nrow(balloon), ncol(balloon), 1)
#' bgdModel <- zeros(1, 65, 1, "64F")
#' fgdModel <- zeros(1, 65, 1, "64F")
#' grabCut(balloon, mask, c(290, 170, 160, 160), bgdModel, fgdModel, iter = 5, mode = "RECT")
#'
#' @export
grabCut <- function(
  image,
  mask,
  rect = rep(1, 4),
  bgdModel,
  fgdModel,
  iter = 1,
  mode = "EVAL"
) {
  if (
    !isImage(image) | !isImage(mask) | !isImage(bgdModel) | !isImage(fgdModel)
  ) {
    stop(
      "'image', 'mask', 'bgdModel', and 'fgdModel' should all be Image objects."
    )
  }

  if (bitdepth(image) != "8U" | bitdepth(mask) != "8U") {
    stop("'image' and 'mask' must have an 8U bit depth.")
  }

  if (bitdepth(bgdModel) != "64F" | bitdepth(fgdModel) != "64F") {
    stop("'bgdModel' and 'fgdModel' must have an 64F bit depth.")
  }

  if (nchan(image) != 3) {
    stop("'image' must have 3 channels.")
  }

  if (nchan(mask) != 1 | nchan(bgdModel) != 1 | nchan(fgdModel) != 1) {
    stop("''mask', 'bgdModel', and 'fgdModel' must have 1 channel only.")
  }

  `_grabCut`(
    image,
    mask,
    rect,
    bgdModel,
    fgdModel,
    iter,
    switch(
      mode,
      RECT = 0,
      MASK = 1,
      EVAL = 2,
      FREEZE = 3,
      stop("This is not a valid mode.")
    )
  )
}


# Intent: join 2 images of equal depth and channel count on the same device,
# 'image1' on top or on the left, into a new image or a matching 'target' on
# that device. The inputs do not change.
#' @title Concatenate Images
#'
#' @description \code{concatenate} concatenates two images into one, either
#'  vertically (\code{image1} on top) or horizontally (\code{image1} on the
#'  left). GPU images are accepted. \code{image1}, \code{image2} and
#'  \code{target} must be on the same device (CPU or GPU), and the result stays
#'  on it.
#'
#' @param image1,image2 \code{\link{Image}} objects with the same bitdepth and
#'  number of channels, and either the same width (if \code{direction = "vertical"})
#'  or the same height (if \code{direction = "horizontal"}).
#'
#' @param direction A character string indicating the direction of concatenation.
#'  It can be either \code{"vertical"} (the default) or \code{"horizontal"}.
#'
#' @param target The location where the results should be stored. It can take 2
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast and will not replace the
#'    content of \code{image} but will replace that of \code{target}. Note that
#'    \code{target} must have the same bitdepth and number of channels as
#'    \code{image1} and \code{image2}. If \code{direction = "vertical"}, the
#'    height of \code{target} must be the sum of the heights of \code{image1}
#'    and \code{image2}. If \code{direction = "horizontal"}, the width of \code{target}
#'    must be the sum of the widths of \code{image1} and \code{image2}.}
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
#' two_balloons <- concatenate(balloon, balloon)
#'
#' @export
concatenate <- function(
  image1,
  image2,
  direction = "vertical",
  target = "new"
) {
  if (!isImage(image1)) {
    stop("'image1' is not an Image object.")
  }

  if (!isImage(image2)) {
    stop("'image2' is not an Image object.")
  }

  if (bitdepth(image1) != bitdepth(image2)) {
    stop("'image1' and 'image2' must have the same depth.")
  }

  if (nchan(image1) != nchan(image2)) {
    stop("'image1' and 'image2' must have the same number of channels.")
  }

  if (!isString(direction) || !(direction %in% c("vertical", "horizontal"))) {
    stop("'direction' must be \"vertical\" or \"horizontal\".")
  }

  vertical <- direction == "vertical"

  if (vertical && ncol(image1) != ncol(image2)) {
    stop("'image1' and 'image2' must have the same width.")
  }

  if (!vertical && nrow(image1) != nrow(image2)) {
    stop("'image1' and 'image2' must have the same height.")
  }

  devices <- c(
    onGPU(image1),
    onGPU(image2),
    if (isImage(target)) onGPU(target)
  )
  if (length(unique(devices)) > 1) {
    stop(
      "'image1', 'image2' and 'target' must all be on the same device ",
      "(CPU or GPU)."
    )
  }

  join <- if (vertical) `_vconcat` else `_hconcat`
  height <- if (vertical) nrow(image1) + nrow(image2) else nrow(image1)
  width <- if (vertical) ncol(image1) else ncol(image1) + ncol(image2)

  if (isImage(target)) {
    checkTarget(target, height, width, nchan(image1), bitdepth(image1))
    join(image1, image2, target)
  } else if (identical(target, "new")) {
    checkImageSize(
      height,
      width,
      nchan(image1),
      bitdepth(image1),
      "'image1' and 'image2'"
    )
    out <- `_emptyImage`()
    if (onGPU(image1)) {
      `_toGPU`(out)
    }
    join(image1, image2, out)
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}


#' @title Reduces a 2D Image to a 1D Image
#'
#' @description \code{reduce} reduces a 2D \code{\link{Image}} object to a 1D
#'  \code{\link{Image}} object by treating the image rows/columns as a set of 1D
#'  vectors and performing the specified operation on the vectors until a single
#'  row/column is obtained. For example, the function can be used to compute
#'  horizontal and vertical projections of a raster image. It is similar in
#'  spirit to the \code{\link{apply}} function in base R.
#'
#' @param image An \code{\link{Image}} object.
#'
#' @param dim The dimension of the image which the function will be applied over.
#'  1 indicates rows (i.e., the image is reduced to a single column), 2
#'  indicates columns (i.e., the image is reduced to a single row).
#'
#' @param fun The function to be applied. It can take the following values:
#'  \itemize{
#'   \item{"sum"}
#'   \item{"mean"}
#'   \item{"max"}
#'   \item{"min"}
#'  }
#'
#' @param target The location where the results should be stored. It can take 2
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast and will not replace the
#'    content of \code{image} but will replace that of \code{target}.
#'    \code{target} must have the number of channels of \code{image}. It must
#'    have 1 column (\code{dim = 1}) or 1 row (\code{dim = 2}), as the result
#'    does, or an error is thrown. For \code{fun = "max"} or \code{"min"}, its
#'    bit depth must be that of \code{image}. For \code{"sum"} and
#'    \code{"mean"}, it sets the bit depth of the result, and not every depth is
#'    accepted.}
#'  }
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. If \code{target} is an \code{\link{Image}} object, the function
#'  returns nothing and modifies that \code{\link{Image}} object in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}, \code{\link{repeat}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' sum_by_row <- reduce(balloon, 1, "sum")
#'
#' @export
reduce <- function(image, dim, fun = "sum", target = "new") {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (!(dim %in% 1:2)) {
    stop("Invalid 'dim'")
  }

  dim <- abs(2 - dim)

  rtype <- switch(
    fun,
    "sum" = 0,
    "mean" = 1,
    "max" = 2,
    "min" = 3,
    stop("Invalid reduction function.")
  )

  if (isImage(target)) {
    checkTarget(
      target,
      if (dim == 0) 1 else nrow(image),
      if (dim == 0) ncol(image) else 1,
      nchan(image),
      if (rtype %in% 2:3) bitdepth(image) else bitdepth(target)
    )
    `_reduce`(image, dim, rtype, target)
  } else if (target == "new") {
    if (dim == 0) {
      nrow <- 1
      ncol <- ncol(image)
    } else {
      nrow <- nrow(image)
      ncol <- 1
    }

    if (rtype == 2 | rtype == 3) {
      out <- zeros(nrow, ncol, nchan(image), bitdepth(image))
    } else {
      out <- zeros(nrow, ncol, nchan(image), "32F")
    }

    `_reduce`(image, dim, rtype, out)
    out
  } else {
    stop("'target' must be an Image object or \"new\".")
  }
}

#' @title Contrast Limited Adaptive Histogram Equalization
#'
#' @description \code{CLAHE} performs adaptive histogram equalization to enhance
#'  the contrast of an image. Unlike regular histogram equalization
#'  (\code{\link{histEq}}), CLAHE first divides the image into small blocks
#'  called "tiles" and performs histogram equalization on each of these tiles.
#'  To reduce noise amplification contrast limiting is also applied: if any
#'  histogram bin is above the specified contrast limit, those pixels are
#'  clipped and distributed uniformly to other bins before applying histogram
#'  equalization. After equalization, to remove artifacts in tile borders,
#'  bilinear interpolation is applied.
#'
#' @param image A single-channel \code{\link{Image}} object with a bit depth of
#'  8U or 16U.
#'
#' @param clip_limit A numeric value representing the contrast limit above which
#'  pixels are clipped and distributed uniformly to other bins before applying
#'  histogram equalization on the tiles.
#'
#' @param n_tiles A vector with 2 elements representing the number of tiles
#'  along the width and height of the image (default: \code{c(8, 8)}).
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
#' @seealso \code{\link{Image}}, \code{\link{histEq}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' balloon_Lab <- changeColorSpace(balloon, "BGR", "Lab")
#' L <- extractChannel(balloon_Lab, 1)
#' clahe <- CLAHE(L, 1, c(2, 2))
#' insertChannel(balloon_Lab, 1, clahe)
#' balloon_contrast <- changeColorSpace(balloon_Lab, "Lab", "BGR")
#'
#' @export
CLAHE <- function(image, clip_limit = 40, n_tiles = c(8, 8), target = "new") {
  if (!isImage(image)) {
    stop("'image' is not an Image object.")
  }

  if (!(bitdepth(image) %in% c("8U", "16U"))) {
    stop("'image' must be an 8U or 16U Image object.")
  }

  if (nchan(image) != 1) {
    stop("'image' is not a single-channel 'Image' object")
  }

  if (isImage(target)) {
    checkTarget(
      target,
      nrow(image),
      ncol(image),
      nchan(image),
      bitdepth(image)
    )

    `_CLAHE`(image, clip_limit, n_tiles, target)
  } else if (target == "self") {
    `_CLAHE`(image, clip_limit, n_tiles, image)
  } else if (target == "new") {
    out <- cloneImage(image)
    `_CLAHE`(image, clip_limit, n_tiles, out)
    out
  } else {
    stop("'target' must be an Image object, \"self\" or \"new\".")
  }
}
