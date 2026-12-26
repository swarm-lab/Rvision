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
