make_disc <- function() {
  img <- zeros(61, 101, 1, "8U")
  drawCircle(img, 51, 31, 15, color = "white", thickness = -1)
  img
}

test_that("warp functions reject fractional and zero output sizes", {
  img <- zeros(3, 5, 1, "8U")
  affine <- matrix(c(1, 0, 0, 1, 0, 0), 2, 3)

  expect_snapshot(
    error = TRUE,
    warpAffine(img, affine, output_size = c(3.5, 4))
  )
  expect_snapshot(error = TRUE, warpAffine(img, affine, output_size = c(0, 4)))
  expect_snapshot(error = TRUE, warpAffine(img, affine, output_size = c(NA, 4)))
  expect_snapshot(error = TRUE, warpAffine(img, affine, output_size = c(-1, 4)))

  expect_snapshot(
    error = TRUE,
    warpPerspective(img, diag(3), output_size = c(3.5, 4))
  )
  expect_snapshot(
    error = TRUE,
    warpPerspective(img, diag(3), output_size = c(0, 4))
  )
  expect_snapshot(
    error = TRUE,
    warpPerspective(img, diag(3), output_size = c(NA, 4))
  )
  expect_snapshot(
    error = TRUE,
    warpPerspective(img, diag(3), output_size = c(-1, 4))
  )
})

test_that("warpPolar() default center is the center of a non-square image", {
  disc <- make_disc()

  expect_equal(
    as.matrix(warpPolar(disc)),
    as.matrix(warpPolar(disc, center = c(51, 31)))
  )
})

test_that("warpPolar() maps a centered disc to constant rows near the center", {
  disc <- make_disc()

  out <- as.matrix(warpPolar(disc))
  deviation <- function(cols) {
    max(abs(sweep(out[, cols], 2, colMeans(out[, cols]))))
  }
  expect_lte(deviation(40:46), 0.1 * 255)
  expect_lte(deviation(54:60), 0.1 * 255)

  expect_gt(sum(as.matrix(warpPolar(disc, mode = "log"))), 0)
})

test_that("warpPolar() output size follows output_size", {
  disc <- make_disc()

  expect_equal(dim(warpPolar(disc)), dim(disc))
  expect_equal(dim(warpPolar(disc, output_size = c(40, 70))), c(40, 70, 1))

  target <- zeros(40, 70, 1, "8U")
  warpPolar(disc, target = target, output_size = c(40, 70))
  expect_gt(sum(as.matrix(target)), 0)
})

test_that("the warp functions require a target of the expected shape", {
  img <- zeros(4, 6, 1, "8U")
  shift <- rbind(c(1, 0, 0), c(0, 1, 0))
  warps <- list(
    function(...) warpAffine(img, shift, ...),
    function(...) warpPerspective(img, diag(3), ...),
    function(...) warpPolar(img, ...)
  )

  for (warp in warps) {
    expect_snapshot(error = TRUE, warp(target = zeros(4, 7, 1, "8U")))
    expect_snapshot(error = TRUE, warp(target = zeros(4, 6, 3, "8U")))
    expect_snapshot(error = TRUE, warp(target = zeros(4, 6, 1, "16U")))

    for (size in list(c(NA, 6), c(-1, 6))) {
      expect_snapshot(
        error = TRUE,
        warp(target = zeros(4, 6, 1, "8U"), output_size = size)
      )
    }

    target <- zeros(5, 7, 1, "8U")
    warp(target = target, output_size = c(5, 7))
    expect_equal(dim(target), c(5, 7, 1))
  }
})

test_that("warpPolar() inverse_map undoes the transformation", {
  disc <- make_disc()

  back <- warpPolar(warpPolar(disc), inverse_map = TRUE)
  diff <- abs(
    as.matrix(back)[21:41, 36:66] - as.matrix(disc)[21:41, 36:66]
  )
  expect_lte(mean(diff) / 255, 0.1)
})

test_that("warpPolar() validates its arguments", {
  disc <- make_disc()

  expect_snapshot(warpPolar(disc, mode = "bad"), error = TRUE)
  expect_snapshot(warpPolar(disc, target = "bad"), error = TRUE)
  expect_snapshot(warpPolar(1), error = TRUE)
})

test_that("rotateScale() default center is the center of a non-square image", {
  disc <- make_disc()

  rotated <- rotateScale(disc, angle = 90)
  expect_lte(mean(abs(as.matrix(rotated) - as.matrix(disc))) / 255, 0.005)

  off_center <- rotateScale(disc, center = c(50, 30), angle = 90)
  expect_gt(mean(abs(as.matrix(off_center) - as.matrix(disc))) / 255, 0.01)
})

test_that("rotateScale() turns clockwise and enlarges with scale above 1", {
  img <- zeros(41, 61, 1)
  img[21, 36] <- 255 # 5 pixels right of (31, 21)
  at <- function(out, x, y) as.vector(pget(out, x, y))
  expect_equal(
    at(rotateScale(img, c(31, 21), 0, 2, interp_mode = "nearest"), 41, 21),
    255
  )
  expect_equal(
    at(rotateScale(img, c(31, 21), 90, 2, interp_mode = "nearest"), 31, 11),
    255
  )
})

test_that("rotateScale() rejects a center, angle or scale it cannot use", {
  img <- zeros(3, 4, 1)
  # classed values in the valid range, as bit64 presents them
  int64 <- function(x) structure(x, class = "integer64")
  for (value in list(
    NULL,
    1,
    c(NA, 1),
    c("1", "1"),
    list(1, 1),
    int64(c(2, 2))
  )) {
    expect_error(rotateScale(img, value), "'center' must be")
  }
  for (value in list(NULL, NA, Inf, c(1, 2), "90", TRUE, int64(2))) {
    expect_error(rotateScale(img, angle = value), "'angle' must be")
  }
  for (value in list(NULL, NA_real_, 0, -1, c(1, 2), "2", TRUE, int64(2))) {
    expect_error(rotateScale(img, scale = value), "'scale' must be")
  }
})

test_that("getAffineTransform() and getPerspectiveTransform() give the known matrices", {
  from <- matrix(c(1, 1, 2, 5, 6, 5, 5, 1), nrow = 4, byrow = TRUE)
  to <- matrix(c(1, 1, 1, 5, 5, 5, 5, 1), nrow = 4, byrow = TRUE)
  affine <- getAffineTransform(from, to, c(1080, 1920))
  persp <- getPerspectiveTransform(from, to, c(1080, 1920))

  expect_type(affine, "double")
  expect_equal(
    affine,
    rbind(c(1, 0.25, -269.75), c(0, 1, 0)),
    tolerance = 1e-6
  )
  expect_equal(
    persp,
    rbind(c(1, 0.25, -269.75), c(0, 1, 0), c(0, 0, 1)),
    tolerance = 1e-6
  )
})

test_that("findHomography() returns a double 3 x 3 matrix", {
  src <- cbind(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1))
  h <- findHomography(src, src + 1, c(10, 10))

  expect_type(h, "double")
  expect_equal(dim(h), c(3, 3))
})

test_that("findTransformECC() does not change the warp_matrix it reads", {
  template <- changeColorSpace(
    image(system.file("sample_img/balloon1.png", package = "Rvision")),
    "BGR",
    "GRAY"
  )
  moving <- changeColorSpace(
    image(system.file("sample_img/balloon2.png", package = "Rvision")),
    "BGR",
    "GRAY"
  )
  w <- diag(1, 2, 3)
  w_before <- w + 0
  out <- findTransformECC(template, moving, warp_matrix = w)

  expect_gt(max(abs(out - w_before)), 1e-6)
  expect_identical(w, w_before)
})

test_that("grabCut() reads rect as the bottom-left corner of the rectangle", {
  img <- zeros(41, 61, 3, "8U")
  drawCircle(img, 30, 25, 8, color = "white", thickness = -1)
  drawRectangle(img, 45, 10, 55, 20, color = "red", thickness = -1)
  expect_equal(bitdepth(img), "8U")

  mask <- zeros(41, 61, 1, "8U")
  grabCut(
    img,
    mask,
    c(10, 20, 30, 15),
    zeros(1, 65, 1, "64F"),
    zeros(1, 65, 1, "64F"),
    iter = 1,
    mode = "RECT"
  )

  pixels <- expand.grid(x = 1:61, y = 1:41)
  marked <- pget(mask, pixels$x, pixels$y)[1, ] != 0
  expect_equal(range(pixels$x[marked]), c(10, 39))
  expect_equal(range(pixels$y[marked]), c(20, 34))
  expect_equal(sum(marked), 30 * 15)
})

test_that("grabCut() stops when 'mask' is not on the device of 'image'", {
  img <- zeros(41, 61, 3, "8U")
  mask <- zeros(41, 61, 1, "8U")
  bgd <- zeros(1, 65, 1, "64F")
  fgd <- zeros(1, 65, 1, "64F")
  rect <- c(10, 20, 30, 15)

  expect_error(
    grabCut(img, on_device(mask, TRUE), rect, bgd, fgd),
    "'image' is on the CPU",
    fixed = TRUE
  )
  expect_error(
    grabCut(on_device(img, TRUE), mask, rect, bgd, fgd),
    "'image' is on the GPU",
    fixed = TRUE
  )
})

test_that("rotate() names the valid values of target", {
  img <- zeros(5, 5, 1, "8U")
  expect_snapshot(error = TRUE, rotate(img, target = "x"))
})

test_that("warpAffine() names the valid values of border_type and target", {
  img <- zeros(5, 5, 1, "8U")
  m <- matrix(0, 2, 3)
  expect_snapshot(error = TRUE, warpAffine(img, m, border_type = "x"))
  expect_snapshot(error = TRUE, warpAffine(img, m, target = "x"))
})

test_that("warpPerspective() names the valid values of border_type and target", {
  img <- zeros(5, 5, 1, "8U")
  m <- matrix(0, 3, 3)
  expect_snapshot(error = TRUE, warpPerspective(img, m, border_type = "x"))
  expect_snapshot(error = TRUE, warpPerspective(img, m, target = "x"))
})

test_that("distanceTransform() names the valid values of target", {
  img <- zeros(5, 5, 1, "8U")
  expect_snapshot(error = TRUE, distanceTransform(img, target = "x"))
})

test_that("LUT() names the valid values of target", {
  img <- zeros(5, 5, 1, "8U")
  expect_snapshot(error = TRUE, LUT(img, 0:255, target = "x"))
})

test_that("histEq() names the valid values of target", {
  gray <- zeros(5, 5, 1, "8U")
  color <- zeros(5, 5, 3, "8U")
  expect_snapshot(error = TRUE, histEq(gray, target = "x"))
  expect_snapshot(error = TRUE, histEq(color, target = "x"))
})

test_that("concatenate() puts 'image1' on top or on the left, CPU and GPU", {
  first <- array(1:6, c(2, 3, 1))
  tall <- array(101:106, c(2, 3, 1))

  for (gpu in c(FALSE, TRUE)) {
    a <- image(first, bitdepth = "8U")
    b <- image(tall, bitdepth = "8U")
    target <- zeros(2, 6, 1)
    if (gpu) {
      toGPU(a)
      toGPU(b)
      toGPU(target)
    }

    v <- concatenate(a, b)
    h <- concatenate(a, b, "horizontal")
    expect_invisible(concatenate(a, b, "horizontal", target))

    expect_identical(c(onGPU(v), onGPU(h), onGPU(target)), rep(gpu, 3))
    if (gpu) {
      fromGPU(v)
      fromGPU(h)
      fromGPU(target)
    }
    # row 1 of the array is the bottom row of the image
    expect_equal(as.array(v)[1:2, , 1], tall[,, 1])
    expect_equal(as.array(v)[3:4, , 1], first[,, 1])
    expect_equal(as.array(h)[, 1:3, 1], first[,, 1])
    expect_equal(as.array(h)[, 4:6, 1], tall[,, 1])
    expect_equal(as.array(target), as.array(h))
  }
})

test_that("concatenate() rejects bad arguments and mixed devices", {
  a <- zeros(2, 3, 1)
  gpu <- zeros(2, 3, 1)
  toGPU(gpu)
  gpu_target <- zeros(4, 3, 1)
  toGPU(gpu_target)

  expect_snapshot(error = TRUE, concatenate(a, a, NA_character_))
  expect_snapshot(error = TRUE, concatenate(a, a, NULL))
  expect_snapshot(error = TRUE, concatenate(a, a, c("vertical", "horizontal")))
  expect_snapshot(error = TRUE, concatenate(a, a, target = NULL))
  expect_snapshot(error = TRUE, concatenate(a, gpu))
  expect_snapshot(error = TRUE, concatenate(a, a, target = gpu_target))
  expect_snapshot(error = TRUE, concatenate(a, a, target = zeros(5, 3, 1)))
})

test_that("rotate() turns the pixels on both devices", {
  a <- as.array(sample_image())
  expected <- list(
    CLOCKWISE = aperm(a[, 4:1, ], c(2, 1, 3)),
    COUNTER = aperm(a[3:1, , ], c(2, 1, 3)),
    "180" = a[3:1, 4:1, ]
  )
  for (gpu in c(FALSE, TRUE)) {
    x <- on_device(sample_image(), gpu)
    for (rotation in names(expected)) {
      out <- rotate(x, rotation)
      expect_identical(onGPU(out), gpu)
      expect_equal(device_array(out), expected[[rotation]], info = rotation)
    }
    expect_equal(device_array(x), a)
  }
})

test_that("rotate() rejects a rotation or target it cannot use", {
  img <- zeros(3, 4, 1)
  for (rotation in list(1, factor("180"), NA, NULL, c("180", "180"), "cw")) {
    expect_error(rotate(img, rotation), "'rotation' must be one of")
  }
  for (target in list(NULL, NA, c("new", "new"), "self")) {
    expect_error(
      rotate(img, target = target),
      "'target' must be an Image object"
    )
  }
})

test_that("warpAffine() keeps the device and uses y-down coordinates", {
  img <- zeros(5, 6, 1)
  img[4, 3] <- 255 # second row from the top of 5
  shift <- matrix(c(1, 0, 0, 1, 2, 1), 2, 3)
  for (gpu in c(FALSE, TRUE)) {
    x <- img + 0
    if (gpu) {
      toGPU(x)
    }
    out <- warpAffine(x, shift, "nearest", inverse_map = FALSE)
    expect_identical(onGPU(out), gpu)
    expect_equal(
      which(device_array(out)[,, 1] == 255, arr.ind = TRUE)[1, ],
      c(row = 3, col = 5)
    )
  }
})

test_that("warpAffine() rejects arguments it cannot use", {
  img <- zeros(3, 4, 1)
  m <- matrix(c(1, 0, 0, 1, 0, 0), 2, 3)
  bad <- list(c(m), NULL, diag(3), m == 1, m * NA, as.data.frame(m))
  for (value in bad) {
    expect_error(warpAffine(img, value), "'warp_matrix' must be")
  }
  for (value in list(NA, NULL, c("linear", "cubic"), "fill_outliers")) {
    expect_error(warpAffine(img, m, interp_mode = value), "'interp_mode' must")
    expect_error(warpAffine(img, m, border_type = value), "'border_type' must")
  }
  for (value in list(NA, 1, c(TRUE, FALSE))) {
    expect_error(warpAffine(img, m, inverse_map = value), "'inverse_map' must")
  }
  for (value in list(NULL, c("red", "blue"))) {
    expect_error(warpAffine(img, m, border_color = value), "'border_color'")
  }
  # classed values in the valid range, as bit64 presents them
  int64 <- structure(c(3, 3), class = "integer64")
  for (value in list(int64, c(2.5, 3), c(0, 3), 3)) {
    expect_error(warpAffine(img, m, output_size = value), "'output_size' must")
  }
  for (value in list(NULL, NA, c("new", "self"))) {
    expect_error(warpAffine(img, m, target = value), "'target' must be")
  }
})

test_that("concatenate() names the valid values of target", {
  a <- zeros(5, 5, 1, "8U")
  expect_snapshot(error = TRUE, concatenate(a, a, "vertical", target = "x"))
  expect_snapshot(error = TRUE, concatenate(a, a, "horizontal", target = "x"))
})

test_that("reduce() names the valid values of target", {
  img <- zeros(5, 5, 1, "8U")
  expect_snapshot(error = TRUE, reduce(img, 1, target = "x"))
})

test_that("CLAHE() names the valid values of target", {
  img <- zeros(5, 5, 1, "8U")
  expect_snapshot(error = TRUE, CLAHE(img, target = "x"))
})

test_that("CLAHE() equalizes 8U and 16U images and keeps the bit depth", {
  m <- matrix(rep(seq(0, 1, length.out = 64), 64), 64, 64, byrow = TRUE)
  max_value <- c("8U" = 255, "16U" = 65535)

  for (d in names(max_value)) {
    img <- changeBitDepth(image(m), d, scale = max_value[[d]])
    out <- CLAHE(img)
    expect_identical(bitdepth(out), d)
    expect_identical(dim(out), dim(img))
    expect_gt(sum(as.array(out) != as.array(img)), 0)
  }
})

test_that("CLAHE() names the valid bit depths", {
  img <- zeros(5, 5, 1, "32F")
  expect_snapshot(error = TRUE, CLAHE(img))
})

test_that("CLAHE() writes to a new GPU image without changing the input", {
  m <- matrix(rep(seq(0, 1, length.out = 64), 64), 64, 64, byrow = TRUE)
  img <- changeBitDepth(image(m), "16U", scale = 65535)
  before <- as.array(img)
  expected <- as.array(CLAHE(img))
  gpu <- on_device(img, TRUE)

  out <- CLAHE(gpu)

  expect_identical(onGPU(out), TRUE)
  expect_equal(device_array(out), expected)
  expect_equal(device_array(gpu), before)
})

test_that("histmatch() onto itself keeps the pixels, for 1 and 3 channels", {
  set.seed(1)
  for (nch in c(1, 3)) {
    img <- zeros(10, 10, nch, "8U")
    pset(
      img,
      rep(1:10, each = 10),
      rep(1:10, 10),
      matrix(sample(0:255, 100 * nch, TRUE), nrow = nch)
    )

    expect_equal(as.array(histmatch(img, img)), as.array(img))
  }
})

test_that("rotate() writes into an Image target", {
  img <- zeros(4, 6, 1, "8U")
  pset(img, 1, 1, matrix(100, 1, 1))

  for (rotation in c("CLOCKWISE", "COUNTER", "180")) {
    expected <- rotate(img, rotation)
    target <- zeros(nrow(expected), ncol(expected), 1, "8U")
    rotate(img, rotation, target)
    expect_identical(as.array(target), as.array(expected))
  }

  expect_error(
    rotate(img, "CLOCKWISE", zeros(4, 6, 1, "8U")),
    "'target' must be"
  )
  expect_error(rotate(img, "180", zeros(6, 4, 1, "8U")), "'target' must be")
})

test_that("warp borders scale color and alpha for all target forms", {
  shift <- matrix(c(1, 0, 0, 1, 100, 0), 2, 3)
  persp <- rbind(c(1, 0, 100), c(0, 1, 0), c(0, 0, 1))
  for (depth in c("16U", "32F")) {
    maximum <- if (depth == "16U") 65535 else 1
    for (warp in list(
      function(img, ...) warpAffine(img, shift, ...),
      function(img, ...) warpPerspective(img, persp, ...)
    )) {
      for (mode in c("new", "self", "image")) {
        img <- zeros(3, 4, 4, depth)
        target <- if (mode == "image") zeros(3, 4, 4, depth) else mode
        out <- warp(
          img,
          border_color = "#FFFFFF80",
          target = target,
          scale = TRUE
        )
        out <- if (mode == "self") {
          img
        } else if (mode == "image") {
          target
        } else {
          out
        }
        expect_equal(
          as.numeric(pget(out, 1, 1)),
          c(rep(maximum, 3), 128 / 255 * maximum),
          tolerance = if (depth == "32F") 1e-6 else 0
        )
      }
    }
  }

  for (warp in list(
    function(img, ...) warpAffine(img, shift, ...),
    function(img, ...) warpPerspective(img, persp, ...)
  )) {
    one <- zeros(3, 4, 1)
    two <- zeros(3, 4, 2)
    expect_no_warning(warp(one))
    expect_snapshot(invisible(warp(one, border_color = "red")))
    expect_snapshot(invisible(warp(two, border_color = "red")))
    expect_no_warning(warp(two, border_color = "green"))
  }
})

test_that("floodFill() scales a float color and reports lost colors", {
  img <- zeros(3, 4, 3, "32F")
  expect_equal(floodFill(img, color = "white", scale = TRUE), 12)
  expect_equal(as.array(img), array(1, c(3, 4, 3)))

  one <- zeros(3, 4, 1)
  expect_no_warning(floodFill(one))
  expect_equal(as.numeric(pget(one, 1, 1)), 255)
  expect_snapshot(invisible(floodFill(one, color = "red")))
  expect_equal(as.numeric(pget(one, 1, 1)), 0)
})

test_that("warp borders are transparent by default and opaque when given", {
  at <- function(img) as.vector(pget(img, 10, 10))
  img <- zeros(20, 20, 4)
  # a shift of 100 pixels leaves only the border
  shift <- matrix(c(1, 0, 0, 1, 100, 0), 2, 3)
  persp <- rbind(c(1, 0, 100), c(0, 1, 0), c(0, 0, 1))
  map <- zeros(20, 20, 1, "32F")
  map[] <- -100

  expect_equal(at(warpAffine(img, shift)), c(0, 0, 0, 0))
  expect_equal(
    at(warpAffine(img, shift, border_color = "black")),
    c(0, 0, 0, 255)
  )
  expect_equal(at(warpPerspective(img, persp)), c(0, 0, 0, 0))
  expect_equal(
    at(warpPerspective(img, persp, border_color = "black")),
    c(0, 0, 0, 255)
  )
  expect_equal(at(remap(img, map, map)), c(0, 0, 0, 0))
  expect_equal(
    at(remap(img, map, map, border_color = "black")),
    c(0, 0, 0, 255)
  )
  expect_equal(at(warpAffine(zeros(20, 20, 3), shift)), c(0, 0, 0))
})

test_that("the transform functions require a target of the result shape", {
  img <- zeros(4, 6, 1, "8U") + 255
  pset(img, 2, 2, "black")
  wrong <- zeros(4, 7, 1, "8U")

  expect_error(rotate(img, target = zeros(4, 6, 1, "8U")), "'target' must be")
  expect_no_error(rotate(img, target = zeros(6, 4, 1, "8U")))
  expect_error(rotate(img, "180", target = wrong), "'target' must be")
  expect_error(CLAHE(img, target = wrong), "'target' must be")
  expect_error(LUT(img, 0:255, target = wrong), "'target' must be")
  expect_error(histmatch(img, img, target = wrong), "'target' must be")
  expect_error(histEq(img, target = wrong), "'target' must be")

  bgra <- zeros(4, 6, 4, "8U")
  expect_error(histEq(bgra, target = zeros(4, 6, 4, "8U")), "'target' must be")
  expect_no_error(histEq(bgra, target = zeros(4, 6, 3, "8U")))

  expect_no_error(distanceTransform(img, "L1", target = zeros(4, 6, 1, "8U")))
  expect_snapshot(
    error = TRUE,
    distanceTransform(img, "L2", target = zeros(4, 6, 1, "8U"))
  )

  expect_error(reduce(img, 1, target = wrong), "'target' must be")
  for (fun in c("max", "min")) {
    expect_error(
      reduce(img, 2, fun, target = zeros(1, 6, 1, "32F")),
      "'target' must be"
    )
  }
  total <- zeros(1, 6, 1, "32F")
  reduce(img, 2, target = total)
  expect_equal(max(as.array(total)), 1020)
})
