test_that("addWeighted() names the valid values of target", {
  img <- zeros(10, 10, 3, "8U")
  expect_snapshot(error = TRUE, addWeighted(img, img, target = "x"))
})

test_that("pow() names the valid values of target", {
  img <- zeros(10, 10, 1, "32F")
  expect_snapshot(error = TRUE, pow(img, 2, target = "x"))
})

test_that("polarToCart() returns the x and y coordinates", {
  # every mix of CPU and GPU arguments has its own C++ branch
  devices <- expand.grid(rep(list(c(FALSE, TRUE)), 4))

  for (i in seq_len(nrow(devices))) {
    gpu <- unlist(devices[i, ])
    mag <- on_device(zeros(2, 3, 1, "32F") + 2, gpu[1])
    angle <- on_device(zeros(2, 3, 1, "32F") + pi / 2, gpu[2])
    x <- on_device(zeros(2, 3, 1, "32F"), gpu[3])
    y <- on_device(zeros(2, 3, 1, "32F"), gpu[4])
    polarToCart(mag, angle, x, y)

    info <- paste("GPU:", toString(gpu))
    expect_equal(range(device_array(x)), c(0, 0), tolerance = 1e-5, info = info)
    expect_equal(range(device_array(y)), c(2, 2), tolerance = 1e-5, info = info)
  }
})

test_that("pow(), sqrt(), exp() and log() require a target like x", {
  img <- zeros(4, 6, 1, "32F") + 2
  calls <- list(
    function(t) pow(img, 2, target = t),
    function(t) sqrt(img, target = t),
    function(t) exp(img, target = t),
    function(t) log(img, target = t)
  )

  for (f in calls) {
    expect_snapshot(error = TRUE, f(zeros(4, 7, 1, "32F")))
    expect_error(f(zeros(4, 6, 1, "64F")), "'target' must be")
    expect_no_error(f(zeros(4, 6, 1, "32F")))
  }
  expect_snapshot(error = TRUE, log(img, target = zeros(4, 7, 1, "32F")))
  expect_snapshot(error = TRUE, log(img, base = 2))
})

test_that("flip(), not(), inpaint() and undistort() require a target like image", {
  img <- zeros(9, 7, 1, "8U") + 100
  mask <- zeros(9, 7, 1, "8U")
  camera <- diag(3)
  dist <- matrix(0, 1, 5)
  calls <- list(
    function(t) flip(img, target = t),
    function(t) not(img, target = t),
    function(t) inpaint(img, mask, target = t),
    function(t) undistort(img, camera, dist, target = t)
  )

  for (f in calls) {
    expect_error(f(zeros(9, 8, 1, "8U")), "'target' must be")
    expect_no_error(f(zeros(9, 7, 1, "8U")))
  }
})

test_that("log() keeps the base for numbers and arrays", {
  m <- matrix(c(8, 16), 1)

  expect_equal(log(8), base::log(8))
  expect_equal(log(8, 2), 3)
  expect_equal(log(8, base = 2), 3)
  expect_equal(log(c(8, 16), 2), c(3, 4))
  expect_equal(log(m), base::log(m))
  expect_equal(log(m, 2), base::log(m, 2))
  expect_equal(log(m, base = 2), base::log(m, 2))
})

test_that("addWeighted() requires a target of the input shape", {
  img <- zeros(4, 6, 3, "8U") + 10

  expect_error(addWeighted(img, img, target = zeros(2, 2, 3, "8U")), "'target'")
  target <- zeros(4, 6, 3, "16U")
  addWeighted(img, img, target = target)
  expect_equal(range(as.array(target)), c(10, 10))
})

test_that("log() keeps a partial base name and the base of a ts", {
  expect_equal(log(matrix(8), b = 2), matrix(3))
  expect_equal(log(ts(c(2, 4)), 2), base::log(ts(c(2, 4)), 2))
  expect_equal(log(ts(c(2, 4)), base = 2), base::log(ts(c(2, 4)), 2))
})

test_that("add() requires two images of the same size", {
  a <- zeros(4, 6, 3)

  expect_error(add(zeros(1, 1, 1), a), "same rows and columns")
  expect_error(add(a, zeros(4, 5, 3)), "same rows and columns")
  expect_error(add(a, zeros(3, 6, 3)), "same rows and columns")
  expect_error(add(a, zeros(4, 6, 2)), "same rows and columns")
})

test_that("add() applies a 1-channel image to each channel", {
  color <- zeros(4, 6, 3) + c(1, 2, 3)
  gray <- zeros(4, 6, 1) + 10

  for (out in list(add(color, gray), add(gray, color))) {
    expect_equal(out[1, 1, ], c(11, 12, 13))
  }
  add(color, gray, "self")
  expect_equal(color[1, 1, ], c(11, 12, 13))
  expect_error(add(gray, color, "self"), "fewer channels")
  expect_error(add(gray, color, zeros(4, 6, 1)), "'target'")
})

test_that("add() picks a depth that stores both inputs", {
  a <- zeros(2, 2, 1, "8U") + 200
  b <- zeros(2, 2, 1, "16U") + 1000

  for (out in list(add(a, b), add(b, a), a + b)) {
    expect_equal(bitdepth(out), "16U")
    expect_equal(out[1, 1, ], 1200)
  }
  s <- zeros(2, 2, 1, "8S") + 1
  expect_error(add(s, b), "neither bit depth")
  target <- zeros(2, 2, 1, "32S")
  add(s, b, target)
  expect_equal(target[1, 1, ], 1001)
})

test_that("add() rejects a number it cannot apply", {
  img <- zeros(2, 2, 3)

  for (value in list(c(1, 2), 1:4, numeric(0), NA_real_, c(1, NaN, 1))) {
    expect_error(add(img, value), "'e2' must have length 1 or 3")
    expect_error(add(value, img), "'e1' must have length 1 or 3")
  }
  expect_equal(add(img, Inf)[1, 1, ], c(255, 255, 255))
})

test_that("add() gives the depth that stores both inputs for every pair", {
  depths <- c("8U", "8S", "16U", "16S", "32S", "32F", "64F")
  # rows: depth of 'e1', columns: depth of 'e2', NA: an error
  expected <- rbind(
    c("8U", NA, "16U", "16S", "32S", "32F", "64F"),
    c(NA, "8S", NA, "16S", "32S", "32F", "64F"),
    c("16U", NA, "16U", NA, "32S", "32F", "64F"),
    c("16S", "16S", NA, "16S", "32S", "32F", "64F"),
    c("32S", "32S", "32S", "32S", "32S", NA, "64F"),
    c("32F", "32F", "32F", "32F", NA, "32F", "64F"),
    rep("64F", 7)
  )

  for (i in 1:7) {
    for (j in 1:7) {
      a <- zeros(2, 2, 1, depths[i])
      b <- zeros(2, 2, 1, depths[j])
      label <- paste(depths[i], "+", depths[j])
      if (is.na(expected[i, j])) {
        expect_error(add(a, b), "neither bit depth", label = label)
      } else {
        expect_equal(bitdepth(add(a, b)), expected[i, j], label = label)
      }
    }
  }
})

test_that("add() keeps a GPU result on the GPU", {
  color <- on_device(zeros(4, 6, 3) + c(1, 2, 3), TRUE)
  gray <- on_device(zeros(4, 6, 1, "16U") + 10, TRUE)

  for (out in list(add(color, gray), add(gray, color), add(color, 10))) {
    expect_true(onGPU(out))
  }
  expect_equal(device_array(add(color, gray))[1, 1, ], c(11, 12, 13))
})

test_that("the 4 arithmetic functions give the same result for every form", {
  ops <- list(
    list(add, `+`),
    list(subtract, `-`),
    list(multiply, `*`),
    list(divide, `/`)
  )
  image_of <- function(value, nchan = 3) zeros(2, 2, nchan, "32F") + value
  values <- c(12, 24, 36)

  for (op in ops) {
    f <- op[[1]]
    base <- op[[2]]
    cases <- list(
      list(values, c(2, 3, 4)),
      list(values, 2),
      list(2, values),
      list(c(2, 3, 4), values)
    )
    for (case in cases) {
      x <- case[[1]]
      y <- case[[2]]
      images <- c(length(x) == 3 && x[1] == 12, length(y) == 3 && y[1] == 12)
      # the image operand is 'values', the other one stays a number
      make <- function() {
        list(
          if (images[1]) image_of(x) else x,
          if (images[2]) image_of(y) else y
        )
      }
      expected <- base(x, y)

      a <- make()
      expect_equal(f(a[[1]], a[[2]])[1, 1, ], expected, tolerance = 1e-6)
      expect_equal(f(a[[1]], a[[2]], "new")[1, 1, ], expected, tolerance = 1e-6)
      target <- zeros(2, 2, 3, "32F")
      f(a[[1]], a[[2]], target)
      expect_equal(target[1, 1, ], expected, tolerance = 1e-6)
      f(a[[1]], a[[2]], "self")
      expect_equal(a[[which(images)]][1, 1, ], expected, tolerance = 1e-6)
    }

    # 2 images, one with 1 channel, mixed depths
    color <- image_of(values)
    gray <- zeros(2, 2, 1, "8U") + 2
    expect_equal(f(color, gray)[1, 1, ], base(values, 2))
    expect_equal(f(gray, color)[1, 1, ], base(2, values), tolerance = 1e-6)
    target <- zeros(2, 2, 3, "32F")
    f(color, color, target)
    expect_equal(target[1, 1, ], base(values, values))
    f(color, gray, "self")
    expect_equal(color[1, 1, ], base(values, 2))

    expect_error(f(color, zeros(2, 3, 3)), "same rows and columns")
    expect_error(f(color, c(1, 2)), "'e2' must have length 1 or 3")
    expect_error(f(NA_real_, color), "'e1' must have length 1 or 3")
  }
})

test_that("absdiff() follows the depth and channel rules", {
  a <- zeros(2, 2, 3, "8U") + 200
  b <- zeros(2, 2, 1, "16U") + 1000

  out <- absdiff(a, b)
  expect_equal(bitdepth(out), "16U")
  expect_equal(out[1, 1, ], c(800, 800, 800))
  expect_equal(absdiff(b, a)[1, 1, ], c(800, 800, 800))

  absdiff(a, b, "self")
  expect_equal(bitdepth(a), "8U")
  expect_equal(a[1, 1, ], c(255, 255, 255))

  # the target depth is used for the calculation
  low <- zeros(2, 2, 1, "16S") - 30000
  high <- zeros(2, 2, 1, "16S") + 30000
  wide <- zeros(2, 2, 1, "32S")
  absdiff(low, high, wide)
  expect_equal(wide[1, 1, ], 60000)

  signed <- zeros(2, 2, 1, "8S") - 5
  expect_equal(bitdepth(absdiff(b, a)), "16U")

  # neither 32S nor 32F holds both, so the calculation needs 64F
  large <- zeros(2, 2, 1, "32S") + 16777217
  wide <- zeros(2, 2, 1, "64F")
  absdiff(large, zeros(2, 2, 1, "32F"), wide)
  expect_equal(wide[1, 1, ], 16777217, tolerance = 0)

  expect_error(absdiff(signed, b), "neither bit depth")
  wide <- zeros(2, 2, 1, "64F")
  absdiff(signed, b, wide)
  expect_equal(wide[1, 1, ], 1005)

  expect_error(absdiff(b, zeros(2, 3, 1, "16U")), "same rows and columns")
  expect_error(absdiff(b, NA_real_), "'e2' must have length 1")
  expect_error(absdiff(b, 1, zeros(2, 2, 1, "32F")), "'target'")
})

test_that("absdiff() works with mixed depths on the GPU", {
  a <- on_device(zeros(2, 2, 3, "8U") + 200, TRUE)
  b <- on_device(zeros(2, 2, 1, "16U") + 1000, TRUE)

  out <- absdiff(a, b)
  expect_true(onGPU(out))
  expect_equal(device_array(out)[1, 1, ], c(800, 800, 800))
  absdiff(a, b, "self")
  expect_true(onGPU(a))
  expect_equal(device_array(a)[1, 1, ], c(255, 255, 255))
})

test_that("addWeighted() follows the depth and channel rules", {
  a <- zeros(2, 2, 3, "8U") + 10
  b <- zeros(2, 2, 1, "16U") + 30

  out <- addWeighted(a, b)
  expect_equal(bitdepth(out), "16U")
  expect_equal(out[1, 1, ], c(20, 20, 20))
  expect_equal(addWeighted(b, a, c(3, 1))[1, 1, ], c(25, 25, 25))
  addWeighted(a, b, target = "self")
  expect_equal(a[1, 1, ], c(20, 20, 20))

  expect_error(addWeighted(a, zeros(2, 3, 3)), "same rows and columns")
  expect_error(addWeighted(zeros(2, 2, 1, "8S"), b), "neither bit depth")
})

test_that("compare() keeps the order when the number is first", {
  x <- zeros(1, 1, 3) + c(100, 200, 250)
  expected <- list(
    ">" = c(255, 0, 0),
    "<" = c(0, 0, 255),
    ">=" = c(255, 255, 0),
    "<=" = c(0, 255, 255),
    "==" = c(0, 255, 0),
    "!=" = c(255, 0, 255)
  )

  for (op in names(expected)) {
    want <- expected[[op]]
    expect_equal(compare(200, x, op)[1, 1, ], want, label = op)
    expect_equal(match.fun(op)(200, x)[1, 1, ], want, label = op)
    target <- zeros(1, 1, 3)
    compare(200, x, op, target)
    expect_equal(target[1, 1, ], want, label = op)
    y <- cloneImage(x)
    compare(200, y, op, "self")
    expect_equal(y[1, 1, ], want, label = op)
    mirrored <- compare(x, 200, chartr("<>", "><", op))
    expect_equal(mirrored[1, 1, ], want, label = op)
  }
  expect_error(compare(1, x, "=>"), "Invalid comparison")
})

test_that("compare() compares the true values of 2 images", {
  low <- zeros(2, 2, 1, "8S") - 100
  high <- zeros(2, 2, 3, "16U") + 60000

  out <- compare(low, high, "<")
  expect_equal(bitdepth(out), "8U")
  expect_equal(out[1, 1, ], c(255, 255, 255))
  expect_equal(compare(high, low, "<")[1, 1, ], c(0, 0, 0))
  # 32S and 32F need 64F to differ
  large <- zeros(2, 2, 1, "32S") + 16777217
  near <- zeros(2, 2, 1, "32F") + 16777216
  expect_equal(compare(large, near, ">")[1, 1, 1], 255)

  compare(high, low, ">", "self")
  expect_equal(bitdepth(high), "8U")
  expect_equal(high[1, 1, ], c(255, 255, 255))

  expect_error(compare(low, zeros(2, 3, 1), "<"), "same rows and columns")
  expect_error(compare(low, high, "<", "self"), "'target' must not be")
  expect_error(compare(low, NA_real_, "<"), "'e2' must have length 1")
})

test_that("compare() keeps a GPU result on the GPU", {
  a <- on_device(zeros(2, 2, 3, "8U") + 200, TRUE)
  b <- on_device(zeros(2, 2, 1, "16U") + 1000, TRUE)

  out <- compare(a, b, "<")
  expect_true(onGPU(out))
  expect_equal(device_array(out)[1, 1, ], c(255, 255, 255))
  expect_true(onGPU(compare(5, a, "<")))
})

test_that("bitMin() and bitMax() follow the depth and channel rules", {
  a <- zeros(2, 2, 3, "8U") + 200
  b <- zeros(2, 2, 1, "16U") + 1000

  for (case in list(list(bitMin, 200), list(bitMax, 1000))) {
    f <- case[[1]]
    want <- rep(case[[2]], 3)
    out <- f(a, b)
    expect_equal(bitdepth(out), "16U")
    expect_equal(out[1, 1, ], want)
    expect_equal(f(b, a)[1, 1, ], want)
    expect_equal(bitdepth(f(b, a)), "16U")
    x <- cloneImage(a)
    f(x, b, "self")
    expect_equal(bitdepth(x), "8U")
    expect_equal(x[1, 1, ], pmin(want, 255))

    signed <- zeros(2, 2, 1, "8S") - 5
    expect_error(f(signed, b), "neither bit depth")
    expect_error(f(b, zeros(2, 3, 1, "16U")), "same rows and columns")
    expect_error(f(b, NA_real_), "'e2' must have length 1")
    expect_error(f(a, c(1, 2)), "'e2' must have length 1 or 3")
    expect_error(f(b, 1, zeros(2, 2, 1, "8U")), "'target'")

    gpu <- f(on_device(a, TRUE), on_device(b, TRUE))
    expect_true(onGPU(gpu))
    expect_equal(device_array(gpu)[1, 1, ], want)
  }

  expect_equal(bitMin(a, c(1, Inf, -Inf))[1, 1, ], c(1, 200, 0))
  expect_equal(bitMax(a, c(1, Inf, -Inf))[1, 1, ], c(200, 255, 200))
})

test_that("absdiff(), bitMin() and bitMax() give the same result in every form", {
  ops <- list(
    list(absdiff, function(a, b) abs(a - b)),
    list(bitMin, pmin),
    list(bitMax, pmax)
  )
  values <- c(10, 20, 30)
  others <- c(25, 5, 40)
  image_of <- function(value) zeros(2, 2, 3) + value

  for (op in ops) {
    f <- op[[1]]
    want <- op[[2]](values, others)
    # 2 images, image then number, number then image
    for (form in list(c(TRUE, TRUE), c(TRUE, FALSE), c(FALSE, TRUE))) {
      make <- function() {
        list(
          if (form[1]) image_of(values) else values,
          if (form[2]) image_of(others) else others
        )
      }

      a <- make()
      expect_equal(f(a[[1]], a[[2]])[1, 1, ], want)
      expect_equal(f(a[[1]], a[[2]], "new")[1, 1, ], want)
      target <- zeros(2, 2, 3)
      f(a[[1]], a[[2]], target)
      expect_equal(target[1, 1, ], want)
      f(a[[1]], a[[2]], "self")
      expect_equal(a[[which(form)[1]]][1, 1, ], want)
    }
  }
})

test_that("bitAnd() and bitOr() give the same result in every form", {
  ops <- list(list(bitAnd, bitwAnd), list(bitOr, bitwOr))
  values <- c(12, 10, 6)
  others <- c(10, 6, 3)
  image_of <- function(value) zeros(2, 2, 3) + value

  for (op in ops) {
    f <- op[[1]]
    want <- op[[2]](values, others)
    # 2 images, image then number, number then image
    for (form in list(c(TRUE, TRUE), c(TRUE, FALSE), c(FALSE, TRUE))) {
      make <- function() {
        list(
          if (form[1]) image_of(values) else values,
          if (form[2]) image_of(others) else others
        )
      }

      a <- make()
      expect_equal(f(a[[1]], a[[2]])[1, 1, ], want)
      expect_equal(f(a[[1]], a[[2]], "new")[1, 1, ], want)
      target <- zeros(2, 2, 3)
      f(a[[1]], a[[2]], target)
      expect_equal(target[1, 1, ], want)
      f(a[[1]], a[[2]], "self")
      expect_equal(a[[which(form)[1]]][1, 1, ], want)
    }

    color <- image_of(values)
    gray <- zeros(2, 2, 1) + 10
    expect_equal(f(color, gray)[1, 1, ], op[[2]](values, 10))
    expect_equal(f(gray, color)[1, 1, ], op[[2]](10, values))
    expect_error(f(color, gray + 0, zeros(2, 2, 1)), "'target'")
    expect_error(f(gray, color, "self"), "'target' must not be")

    deep <- zeros(2, 2, 3, "16U")
    expect_error(f(color, deep), "same bit depth")
    expect_error(f(color, deep, zeros(2, 2, 3, "16U")), "same bit depth")
    expect_error(f(color, color, deep), "'target'")
    expect_error(f(color, zeros(2, 3, 3)), "same rows and columns")
    expect_error(f(color, NA_real_), "'e2' must have length 1 or 3")
    expect_error(f(c(1, 2), color), "'e1' must have length 1 or 3")

    gpu <- f(on_device(color, TRUE), on_device(gray, TRUE))
    expect_true(onGPU(gpu))
    expect_equal(device_array(gpu)[1, 1, ], op[[2]](values, 10))
  }
})
