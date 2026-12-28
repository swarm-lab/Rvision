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

  expect_equal(
    undistortPoints(pts, k, matrix(0, 1, 5), nrow = 3),
    pts,
    tolerance = 1e-6
  )
})

test_that("undistortPoints() moves points as undistort() moves pixels", {
  k <- matrix(c(300, 0, 0, 0, 300, 0, 160, 72, 1), 3)
  nk <- matrix(c(250, 0, 0, 0, 260, 0, 150, 100, 1), 3)
  dist <- matrix(c(-0.3, 0.1, 0.01, -0.01, 0), 1, 5)
  pts <- rbind(c(60, 40), c(60, 200), c(260, 180))

  moved <- undistortPoints(pts, k, dist, nk, nrow = 240)

  for (i in seq_len(nrow(pts))) {
    img <- zeros(240, 320, 3, "8U")
    drawCircle(img, pts[i, 1], pts[i, 2], 3, "white", -1)
    out <- undistort(img, k, dist, nk)
    # In as.array(), the row index is y
    dot <- colMeans(which(as.array(out)[,, 1] > 127, arr.ind = TRUE))
    expect_lt(max(abs(moved[i, ] - rev(dot))), 0.5)
  }

  expect_equal(
    undistortPoints(pts[1, , drop = FALSE], k, dist, nk, nrow = 240),
    moved[1, , drop = FALSE]
  )
})

test_that("undistortPoints() rejects input that it cannot use", {
  k <- matrix(c(300, 0, 0, 0, 300, 0, 160, 120, 1), 3)
  d <- matrix(0, 1, 5)
  p <- cbind(c(1, 2), c(3, 4))
  f <- undistortPoints

  expect_snapshot(error = TRUE, {
    f(p, k * NA, d, k, 240)
    f(p, k, d, k * 0, 240)
    f(p, k, d * NA, k, 240)
    f(c(1, 2), k, d, k, 240)
    f(p == 1, k, d, k, 240)
    f(cbind(p, 1), k, d, k, 240)
    f(p[0, ], k, d, k, 240)
    f(replace(p, 1, NA), k, d, k, 240)
    f(p, k, d, k, 0)
    f(p, k, d, k, 240.5)
  })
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

test_that("getOptimalNewCameraMatrix() rejects input that it cannot use", {
  k <- matrix(c(300, 0, 0, 0, 300, 0, 160, 120, 1), 3)
  d <- matrix(0, 1, 5)
  f <- getOptimalNewCameraMatrix

  expect_snapshot(error = TRUE, {
    f(NULL, d, 240, 320)
    f(k * NA, d, 240, 320)
    f(k * 0, d, 240, 320)
    f(matrix(1, 2, 3), d, 240, 320)
    f(matrix(as.character(k), 3), d, 240, 320)
    f(k > 0, d, 240, 320)
    f(k, NULL, 240, 320)
    f(k, rep(0, 5), 240, 320)
    f(k, matrix("0", 1, 5), 240, 320)
    f(k, matrix(FALSE, 1, 5), 240, 320)
    f(k, matrix(0, 1, 6), 240, 320)
    f(k, t(d), 240, 320)
    f(k, matrix(0, 5, 5), 240, 320)
    f(k, d * NA, 240, 320)
    f(k, d, 0, 320)
    f(k, d, 240, -320)
    f(k, d, NA, 320)
    f(k, d, 240, c(320, 1))
    f(k, d, 240.7, 320)
    f(k, d, c(240, 1), 320)
    f(k, d, 240, 320.7)
    f(k, d, 240, 320, alpha = "0.5")
    f(k, d, 240, 320, alpha = -1)
    f(k, d, 240, 320, alpha = 2)
    f(k, d, 240, 320, alpha = NA_real_)
    f(k, d, 240, 320, alpha = c(0, 1))
    f(k, d, 240, 320, center_principal_point = NA)
  })
})

test_that("getOptimalNewCameraMatrix() accepts 4, 5, 8, 12 or 14 coefficients", {
  k <- matrix(c(300, 0, 0, 0, 300, 0, 160, 72, 1), 3)
  dist <- c(-0.3, 0.1, 0, 0)
  run <- function(n) {
    d <- matrix(c(dist, numeric(n - 4)), 1)
    getOptimalNewCameraMatrix(k, d, 240, 320, center_principal_point = TRUE)
  }

  for (n in c(4, 8, 12, 14)) {
    expect_equal(run(n), run(5))
  }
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

test_that("initUndistortRectifyMap() gives maps that correct as undistort() does", {
  k <- matrix(c(300, 0, 0, 0, 300, 0, 160, 72, 1), 3)
  nk <- matrix(c(250, 0, 0, 0, 260, 0, 150, 100, 1), 3)
  dist <- matrix(c(-0.3, 0.1, 0.01, -0.01, 0), 1, 5)
  img <- zeros(240, 320, 3, "8U")
  drawCircle(img, 90, 70, 30, "white", -1)

  maps <- initUndistortRectifyMap(k, dist, nk, 240, 320)
  out <- remap(img, maps$map1, maps$map2, "linear")
  diff <- as.integer(as.array(out)) -
    as.integer(as.array(undistort(img, k, dist, nk)))

  # The 2 functions round the map positions differently
  expect_lte(max(abs(diff)), 10)

  small <- initUndistortRectifyMap(k, dist, nrow = 100, ncol = 150)
  expect_equal(dim(small$map1)[1:2], c(100, 150))
  expect_equal(dim(small$map2)[1:2], c(100, 150))
})

test_that("initUndistortRectifyMap() rejects input that it cannot use", {
  # A stand-in, so that a failed check cannot allocate a huge map
  local_mocked_bindings(
    `_initUndistortRectifyMap` = function(...) stop("reached C++")
  )
  k <- matrix(c(300, 0, 0, 0, 300, 0, 160, 120, 1), 3)
  d <- matrix(0, 1, 5)
  f <- initUndistortRectifyMap

  expect_snapshot(error = TRUE, {
    f(k * NA, d, k, 240, 320)
    f(k, d, k * 0, 240, 320)
    f(k, d * NA, k, 240, 320)
    f(k, d, k, 0, 320)
    f(k, d, k, 240, -1)
    f(k, d, k, 240.7, 320)
    f(k, d, k, 240, 320.7)
    f(k, d, k, 1e9, 1e9)
  })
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
    c(
      "camera_matrix",
      "dist_coeffs",
      "r_vecs",
      "t_vecs",
      "new_ref_points",
      "rms"
    )
  )
  expect_equal(dim(out$camera_matrix), c(3, 3))
  expect_equal(dim(out$dist_coeffs), c(1, 5))
  expect_equal(dim(out$r_vecs), c(4, 3))
  expect_equal(dim(out$t_vecs), c(4, 3))
  expect_equal(dim(out$new_ref_points), c(54, 3))

  new <- getOptimalNewCameraMatrix(out$camera_matrix, out$dist_coeffs, 480, 640)
  expect_equal(dim(new$new_camera_matrix), c(3, 3))
  expect_gt(new$roi$width, 0)
  expect_gt(new$roi$height, 0)
})

test_that("calibrateCamera() rejects input that it cannot use", {
  grid <- expand.grid(x = 0:2, y = 0:2)
  ref <- cbind(grid$x, grid$y, 0)
  img <- cbind(grid$x + 1, grid$y + 1)
  run <- function(
    r = list(ref),
    i = list(img),
    nr = 10,
    nc = 10,
    ...
  ) {
    calibrateCamera(r, i, nr, nc, ...)
  }

  expect_snapshot(error = TRUE, {
    run(r = list(), i = list())
    run(r = ref, i = img)
    run(r = "a")
    run(i = "a")
    run(i = list(array(img, c(9, 2, 1))))
    run(fixed_point = TRUE)
    run(i = list(img, img))
    run(r = list(ref[, 1:2]))
    run(r = list(cbind(ref, 1)))
    run(r = list(cbind(ref[, 1:2], 1)))
    run(r = list(replace(ref, 1, NA)))
    run(r = list(ref[0, ]))
    run(i = list(img[, 1, drop = FALSE]))
    run(i = list(replace(img, 1, Inf)))
    run(i = list(as.data.frame(img)))
    run(i = list(img == 1))
    run(i = list(img[-1, ]))
    run(nr = c(10, 10))
    run(nr = 0)
    run(nc = 1.5)
    run(nc = "10")
    run(maxit = 0)
    run(maxit = 1e10)
    run(fixed_point = 1.7)
    run(fixed_point = NA)
    run(eps = NA_real_)
    run(eps = c(1, 2))
  })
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

  # 1e-5: a shift of 1 pixel in the principal point must fail
  expect_equal(out$camera_matrix, k, tolerance = 1e-5)

  # The third column reaches OpenCV, which needs z = 0 without a first guess
  # Called directly, because R rejects a nonzero z before OpenCV sees it
  lifted <- cbind(ref[, 1:2], 1)
  expect_error(
    `_calibrateCameraRO`(
      rep(list(lifted), 4),
      img,
      c(480, 640),
      1,
      0,
      30,
      .Machine$double.eps
    ),
    "non-planar"
  )

  # fixed_point, maxit and eps reach OpenCV
  run <- function(...) {
    calibrateCamera(rep(list(ref), 4), img, nrow = 480, ncol = 640, ...)
  }
  expect_identical(run(fixed_point = -1)$new_ref_points, NaN)
  expect_lt(out$rms, 1e-3)
  expect_lt(run(fixed_point = -1)$rms, 1e-3)

  # Points rounded to whole pixels leave an error of a fraction of a pixel
  noisy <- calibrateCamera(rep(list(ref), 4), lapply(img, round), 480, 640)
  expect_gt(noisy$rms, 0.2)
  expect_lt(noisy$rms, 0.5)
  noisy <- calibrateCamera(rep(list(ref), 4), lapply(img, round), 480, 640, -1)
  expect_gt(noisy$rms, 0.2)
  expect_lt(noisy$rms, 0.5)

  # The releasing method keeps row 1 and row fixed_point as they were
  held <- function(...) {
    out <- calibrateCamera(rep(list(ref), 4), lapply(img, round), 480, 640, ...)
    which(rowSums(abs(out$new_ref_points - ref)) < 1e-4)
  }
  expect_identical(held(), c(1L, 2L))
  expect_identical(held(fixed_point = 6), c(1L, 6L))
  expect_identical(run(fixed_point = 1)$new_ref_points, NaN)
  for (early in list(run(maxit = 1), run(eps = 1e10))) {
    expect_gt(max(abs(early$camera_matrix - out$camera_matrix)), 0.01)
  }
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
