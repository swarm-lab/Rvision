test_that("findChessboardCorners() and cornerSubPix() return a double matrix of corners", {
  img <- image(system.file(
    "sample_img/checkerboard6x9.png",
    package = "Rvision"
  ))
  pts <- findChessboardCorners(img, 6, 9)
  refined <- cornerSubPix(changeColorSpace(img, "BGR", "GRAY"), pts)

  expect_type(pts, "double")
  expect_equal(dim(pts), c(54, 2))
  expect_equal(dim(refined), c(54, 2))
})

test_that("findChessboardCorners() keeps the corner order of OpenCV", {
  img <- image(system.file(
    "sample_img/checkerboard6x9.png",
    package = "Rvision"
  ))

  # Inner corners of the drawn board. OpenCV starts at the bottom left and goes
  # up, then right.
  expected <- expand.grid(
    y = seq(251.5, 989.5, length.out = 6),
    x = seq(286.6, 1467.8, length.out = 9)
  )

  pts <- findChessboardCorners(img, 6, 9)

  expect_lt(max(abs(pts - cbind(expected$x, expected$y))), 1)
})

test_that("undistort() returns the input image when there is no distortion", {
  img <- sample_image()
  k <- matrix(c(10, 0, 0, 0, 10, 0, 2, 1.5, 1), 3)

  expect_equal(as.array(undistort(img, k, matrix(0, 1, 5))), as.array(img))
})

test_that("undistort() names the valid values of target", {
  img <- zeros(10, 10, 3, "8U")
  k <- matrix(c(10, 0, 0, 0, 10, 0, 2, 1.5, 1), 3)
  expect_snapshot(
    error = TRUE,
    undistort(img, k, matrix(0, 1, 5), target = "x")
  )
})

test_that("undistortPoints() returns the input points when there is no distortion", {
  k <- matrix(c(10, 0, 0, 0, 10, 0, 2, 1.5, 1), 3)
  pts <- cbind(c(1, 2, 3), c(1.5, 2.5, 0.5))

  expect_equal(undistortPoints(pts, k, matrix(0, 1, 5)), pts, tolerance = 1e-6)
})

test_that("getOptimalNewCameraMatrix() returns a camera matrix and a region", {
  k <- matrix(c(10, 0, 0, 0, 10, 0, 2, 1.5, 1), 3)
  out <- getOptimalNewCameraMatrix(k, matrix(0, 1, 5), 3, 4)

  expect_named(out, c("new_camera_matrix", "roi"))
  expect_equal(dim(out$new_camera_matrix), c(3, 3))
  expect_named(out$roi, c("x", "y", "width", "height"))
})

test_that("getOptimalNewCameraMatrix() gives a region with the shape of the image", {
  k <- matrix(c(800, 0, 0, 0, 800, 0, 320, 240, 1), 3)
  out <- getOptimalNewCameraMatrix(k, matrix(0, 1, 5), nrow = 480, ncol = 640)

  expect_equal(out$roi$width, 639)
  expect_equal(out$roi$height, 479)
  expect_equal(out$roi$x, 1)
  expect_equal(out$roi$y, 2)
})

test_that("getOptimalNewCameraMatrix() gives the valid region of undistort()", {
  k <- matrix(c(300, 0, 0, 0, 300, 0, 160, 72, 1), 3)
  dist <- matrix(c(-0.3, 0.1, 0, 0, 0), 1, 5)
  white <- zeros(240, 320, 3, "8U")
  drawRectangle(white, 1, 1, 320, 240, color = "white", thickness = -1)
  new <- getOptimalNewCameraMatrix(k, dist, 240, 320, alpha = 1)
  out <- undistort(white, k, dist, new$new_camera_matrix)
  roi <- new$roi

  is_black <- function(x, y) colSums(pget(out, x, y)) == 0
  inside <- expand.grid(
    x = roi$x + 0:(roi$width - 1),
    y = roi$y + 0:(roi$height - 1)
  )
  expect_equal(sum(is_black(inside$x, inside$y)), 0)
  expect_gt(sum(is_black(1:320, rep(roi$y - 1, 320))), 0)
  expect_gt(sum(is_black(1:320, rep(roi$y + roi$height, 320))), 0)
})

test_that("calibrateCamera() returns the intrinsics and one pose for each view", {
  grid <- expand.grid(x = 0:5, y = 0:8)
  ref <- cbind(grid$x * 25, grid$y * 25, 0)
  k <- matrix(c(800, 0, 0, 0, 800, 0, 320, 240, 1), 3)
  rotx <- function(a) {
    matrix(c(1, 0, 0, 0, cos(a), sin(a), 0, -sin(a), cos(a)), 3)
  }
  roty <- function(a) {
    matrix(c(cos(a), 0, -sin(a), 0, 1, 0, sin(a), 0, cos(a)), 3)
  }
  view <- function(r, t) {
    p <- k %*% (r %*% t(ref) + t)
    t(p[1:2, ] / rep(p[3, ], each = 2))
  }
  img <- list(
    view(rotx(0.2), c(-60, -100, 500)),
    view(roty(0.3), c(-80, -90, 550)),
    view(rotx(-0.25) %*% roty(0.15), c(-70, -110, 520)),
    view(roty(-0.2) %*% rotx(0.1), c(-90, -95, 600))
  )
  out <- calibrateCamera(rep(list(ref), 4), img, nrow = 480, ncol = 640)

  expect_named(
    out,
    c("camera_matrix", "dist_coeffs", "r_vecs", "t_vecs", "new_ref_points")
  )
  expect_equal(dim(out$camera_matrix), c(3, 3))
  expect_equal(dim(out$dist_coeffs), c(1, 5))
  expect_equal(dim(out$r_vecs), c(4, 3))
  expect_equal(dim(out$t_vecs), c(4, 3))
  expect_equal(dim(out$new_ref_points), c(54, 3))
})

test_that("calibrateCamera() recovers the intrinsics of a non-square image", {
  grid <- expand.grid(x = 0:5, y = 0:8)
  ref <- cbind(grid$x * 25, grid$y * 25, 0)
  k <- matrix(c(800, 0, 0, 0, 800, 0, 320, 240, 1), 3)
  rotx <- function(a) {
    matrix(c(1, 0, 0, 0, cos(a), sin(a), 0, -sin(a), cos(a)), 3)
  }
  roty <- function(a) {
    matrix(c(cos(a), 0, -sin(a), 0, 1, 0, sin(a), 0, cos(a)), 3)
  }
  view <- function(r, t) {
    p <- k %*% (r %*% t(ref) + t)
    cbind(p[1, ] / p[3, ] + 1, 480 - p[2, ] / p[3, ])
  }
  img <- list(
    view(rotx(0.2), c(-60, -100, 500)),
    view(roty(0.3), c(-80, -90, 550)),
    view(rotx(-0.25) %*% roty(0.15), c(-70, -110, 520)),
    view(roty(-0.2) %*% rotx(0.1), c(-90, -95, 600))
  )
  out <- calibrateCamera(rep(list(ref), 4), img, nrow = 480, ncol = 640)

  expect_equal(out$camera_matrix, k, tolerance = 1e-3)
})

test_that("calibrateCamera() returns the poses in the order of the views", {
  grid <- expand.grid(x = 0:5, y = 0:8)
  ref <- cbind(grid$x * 25, grid$y * 25, 0)
  k <- matrix(c(800, 0, 0, 0, 800, 0, 320, 240, 1), 3)
  rotx <- function(a) {
    matrix(c(1, 0, 0, 0, cos(a), sin(a), 0, -sin(a), cos(a)), 3)
  }
  roty <- function(a) {
    matrix(c(cos(a), 0, -sin(a), 0, 1, 0, sin(a), 0, cos(a)), 3)
  }
  tt <- list(
    c(-60, -100, 500),
    c(-80, -90, 550),
    c(-70, -110, 520),
    c(-90, -95, 600)
  )
  rr <- list(
    rotx(0.2),
    roty(0.3),
    rotx(-0.25) %*% roty(0.15),
    roty(-0.2) %*% rotx(0.1)
  )
  view <- function(r, t) {
    p <- k %*% (r %*% t(ref) + t)
    cbind(p[1, ] / p[3, ] + 1, 480 - p[2, ] / p[3, ])
  }
  out <- calibrateCamera(
    rep(list(ref), 4),
    Map(view, rr, tt),
    nrow = 480,
    ncol = 640
  )

  expect_equal(out$t_vecs, do.call(rbind, tt), tolerance = 1e-3)
  expect_equal(
    out$r_vecs[1:2, ],
    rbind(c(0.2, 0, 0), c(0, 0.3, 0)),
    tolerance = 1e-3
  )
})

test_that("remap() scales border color and alpha for new and Image targets", {
  map <- zeros(3, 4, 1, "32F")
  map[] <- -100
  for (depth in c("16U", "32F")) {
    maximum <- if (depth == "16U") 65535 else 1
    for (mode in c("new", "image")) {
      img <- zeros(3, 4, 4, depth)
      target <- if (mode == "image") zeros(3, 4, 4, depth) else mode
      out <- remap(
        img,
        map,
        map,
        border_color = "#FFFFFF80",
        target = target,
        scale = TRUE
      )
      if (mode == "image") {
        out <- target
      }
      expect_equal(
        as.numeric(pget(out, 1, 1)),
        c(rep(maximum, 3), 128 / 255 * maximum),
        tolerance = if (depth == "32F") 1e-6 else 0
      )
      expect_equal(as.array(img), array(0, c(3, 4, 4)))
    }
  }

  one <- zeros(3, 4, 1)
  two <- zeros(3, 4, 2)
  expect_no_warning(remap(one, map, map))
  expect_snapshot(invisible(remap(one, map, map, border_color = "red")))
  expect_snapshot(invisible(remap(two, map, map, border_color = "red")))
  expect_no_warning(remap(two, map, map, border_color = "green"))
})

test_that("remap() names the valid values of border_type", {
  img <- zeros(10, 10, 1, "8U")
  map <- zeros(10, 10, 1, "32F")
  expect_snapshot(error = TRUE, remap(img, map, map, border_type = "x"))
})

test_that("remap() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  map <- zeros(10, 10, 1, "32F")
  expect_snapshot(error = TRUE, remap(img, map, map, target = "x"))
})
