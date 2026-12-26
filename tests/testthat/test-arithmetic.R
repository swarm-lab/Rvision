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
