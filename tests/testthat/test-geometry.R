test_that("resize() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(
    error = TRUE,
    resize(img, height = 5, width = 5, target = "x")
  )
})

test_that("resize() accepts fractional computed dimensions", {
  img <- zeros(3, 3, 1, "8U")
  pset(img, c(1, 2, 3), c(1, 2, 3), matrix(c(50, 100, 200), nrow = 1))

  cases <- list(
    list(args = list(fx = 0.25, fy = 0.25), dim = c(1, 1, 1)),
    list(args = list(height = 2, fx = 0.5), dim = c(2, 1, 1))
  )

  for (case in cases) {
    result <- do.call(resize, c(list(image = img), case$args))
    target <- zeros(case$dim[1], case$dim[2], 1, "8U")
    do.call(resize, c(list(image = img), case$args, list(target = target)))

    expect_equal(dim(result), case$dim)
    expect_equal(dim(target), case$dim)
    expect_equal(as.array(result), as.array(target))
  }
})

test_that("resize() rejects invalid sizes", {
  img <- zeros(3, 3, 1, "8U")
  target <- zeros(1, 1, 1, "8U")

  expect_snapshot(error = TRUE, resize(img, height = NA, width = 2))
  expect_snapshot(error = TRUE, resize(img, height = 2, width = Inf))
  expect_snapshot(error = TRUE, resize(img, fx = 0, fy = 1))
  expect_snapshot(error = TRUE, resize(img, fx = 1, fy = c(1, 2)))
  expect_snapshot(error = TRUE, resize(img, fx = 0.1, fy = 0.1))
  expect_snapshot(error = TRUE, resize(img, fx = 1e10, fy = 1))
  expect_snapshot(error = TRUE, resize(img, height = 2^30, width = 2^30))
  expect_snapshot(
    error = TRUE,
    resize(img, height = 2^30, width = 2^30, target = target)
  )
})

test_that("flip() mirrors on both devices and leaves the source unchanged", {
  img <- sample_image()
  a <- as.array(img)
  expected <- list(a[3:1, , ], a[, 4:1, ], a[3:1, 4:1, ])
  for (gpu in c(FALSE, TRUE)) {
    x <- on_device(sample_image(), gpu)
    for (i in 1:3) {
      out <- flip(x, c(0, 1, -1)[i])
      expect_identical(onGPU(out), gpu)
      expect_equal(device_array(out), expected[[i]])
    }
    expect_equal(device_array(x), a)
  }
})

test_that("flip() rejects a type or target it cannot use", {
  img <- sample_image()
  int64 <- structure(0, class = "integer64")
  for (type in list(int64, NA, NULL, 0.5, "1", TRUE, c(0, 1), 1e10)) {
    expect_error(flip(img, type), "'type' must be a finite whole number")
  }
  for (target in list(NULL, NA, c("new", "self"))) {
    expect_error(flip(img, target = target), "'target' must be an Image object")
  }
})

test_that("flip() names the Image object it needs", {
  expect_snapshot(error = TRUE, flip("x"))
})

test_that("flip() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, flip(img, target = "x"))
})

test_that("resize() and pyrDown() keep a new image on the device of the source", {
  cpu <- zeros(6, 8, 3, "8U")
  cpu[] <- seq_len(144)
  gpu <- cloneImage(cpu)
  toGPU(gpu)

  calls <- list(
    resize = function(x) resize(x, 3, 5),
    pyrDown = function(x) pyrDown(x)
  )
  for (name in names(calls)) {
    expected <- calls[[name]](cpu)
    out <- calls[[name]](gpu)
    expect_true(onGPU(out), info = name)
    expect_false(onGPU(expected), info = name)
    fromGPU(out)
    # an absolute limit of 1 grey level: a tolerance would be relative
    expect_lte(max(abs(as.array(out) - as.array(expected))), 1)
  }
})

test_that("resize() rejects an interpolation, integer64 or target it cannot use", {
  img <- zeros(4, 6, 1, "8U")
  # an integer64 without the bit64 package: only its class matters here
  big <- structure(2, class = "integer64")

  expect_snapshot(error = TRUE, {
    resize(img, 2, 2, interpolation = 2)
    resize(img, 2, 2, interpolation = "x")
    resize(img, 2, 2, interpolation = c("linear", "cubic"))
    resize(img, big, 2)
    resize(img, fx = big, fy = 1)
    resize(img, 2, 2, target = NULL)
  })
})

test_that("resize() passes each interpolation name to OpenCV in its order", {
  img <- zeros(4, 4, 1, "8U")
  img[] <- seq_len(16) * 10

  # nearest copies source pixels, linear averages them. OpenCV samples from the
  # top row, which is the last row of the R matrix.
  expect_equal(
    c(as.array(resize(img, 2, 2, interpolation = "nearest"))),
    c(20, 40, 100, 120)
  )
  expect_equal(
    c(as.array(resize(img, 2, 2, interpolation = "linear"))),
    c(35, 55, 115, 135)
  )
})

test_that("resize() requires a target of the requested size", {
  img <- zeros(4, 6, 3, "8U")

  expect_error(
    resize(img, fx = 2, fy = 2, target = zeros(4, 6, 3, "8U")),
    "'target'"
  )
  target <- zeros(8, 12, 3, "8U")
  resize(img, fx = 2, fy = 2, target = target)
  expect_equal(dim(target), c(8, 12, 3))
})
