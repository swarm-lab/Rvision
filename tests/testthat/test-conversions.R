new_blue <- function() {
  img <- zeros(4, 5, 3, "8U")
  pset(img, 1, 1, matrix(c(255, 0, 0), nrow = 3))
  img
}

test_that("changeColorSpace() converts into a new image", {
  img <- new_blue()
  gray <- changeColorSpace(img, "BGR", "GRAY")

  expect_equal(nchan(gray), 1)
  expect_equal(nchan(img), 3)
  expect_equal(as.numeric(pget(gray, 1, 1)), 29)
})

test_that("changeColorSpace() uses 'from' to read the channel order", {
  img <- new_blue()
  gray <- changeColorSpace(img, "RGB", "GRAY")

  expect_equal(as.numeric(pget(gray, 1, 1)), 76)
})

test_that("changeColorSpace() converts in place with target = 'self'", {
  img <- new_blue()
  changeColorSpace(img, "BGR", "GRAY", target = "self")

  expect_equal(nchan(img), 1)
  expect_equal(as.numeric(pget(img, 1, 1)), 29)
})

test_that("changeColorSpace() converts into an existing Image target", {
  img <- new_blue()
  target <- zeros(4, 5, 1, "8U")
  changeColorSpace(img, "BGR", "GRAY", target = target)

  expect_equal(nchan(img), 3)
  expect_equal(as.numeric(pget(target, 1, 1)), 29)
})

test_that("changeColorSpace() names the argument that is not valid", {
  img <- new_blue()
  gray <- zeros(4, 5, 1, "8U")

  expect_snapshot(changeColorSpace(img, to = "GRAY"), error = TRUE)
  expect_snapshot(changeColorSpace(img, "GRAY", gray), error = TRUE)
  expect_snapshot(changeColorSpace(img, c("BGR", "RGB"), "GRAY"), error = TRUE)
  expect_snapshot(changeColorSpace(1, "BGR", "GRAY"), error = TRUE)
  expect_snapshot(
    changeColorSpace(img, "BGR", "GRAY", target = "bad"),
    error = TRUE
  )
})

test_that("changeColorSpace() reports a conversion that does not exist", {
  img <- new_blue()

  expect_snapshot(changeColorSpace(img, "BGR", "BGR"), error = TRUE)
})

test_that("changeColorSpace() keeps a new image on the device of the source", {
  img <- new_blue()
  expect_false(onGPU(changeColorSpace(img, "BGR", "GRAY")))

  gpu <- new_blue()
  toGPU(gpu)
  out <- changeColorSpace(gpu, "BGR", "GRAY")
  expect_true(onGPU(out))
  fromGPU(out)
  expect_identical(
    as.array(out),
    as.array(changeColorSpace(img, "BGR", "GRAY"))
  )
})

test_that("changeColorSpace() rejects a NULL target", {
  expect_snapshot(
    changeColorSpace(new_blue(), "BGR", "GRAY", target = NULL),
    error = TRUE
  )
})

test_that("changeBitDepth() names the argument that is not valid", {
  img <- new_blue()

  expect_snapshot(changeBitDepth(1, "8U"), error = TRUE)
  expect_snapshot(changeBitDepth(img, "8U", target = "bad"), error = TRUE)
})

test_that("changeColorSpace() and changeBitDepth() require a target of the result", {
  img <- zeros(4, 6, 3, "8U")

  expect_snapshot(
    error = TRUE,
    changeColorSpace(img, "BGR", "GRAY", target = zeros(4, 6, 3, "8U"))
  )
  expect_snapshot(
    error = TRUE,
    changeColorSpace(img, "BGR", "YUV_I420", target = zeros(4, 6, 1, "8U"))
  )
  expect_snapshot(
    error = TRUE,
    changeColorSpace(
      zeros(5, 6, 3, "8U"),
      "BGR",
      "YUV_I420",
      target = zeros(6, 6, 1, "8U")
    )
  )
  expect_error(changeColorSpace(
    zeros(4, 5, 3, "8U"),
    "BGR",
    "YUV_I420",
    target = zeros(6, 5, 1, "8U")
  ))
  expect_snapshot(
    error = TRUE,
    changeBitDepth(img, "16U", target = zeros(4, 6, 3, "8U"))
  )

  yuv <- zeros(6, 6, 1, "8U")
  changeColorSpace(img, "BGR", "YUV_I420", target = yuv)
  bgr <- zeros(4, 6, 3, "8U")
  changeColorSpace(yuv, "YUV", "BGR_I420", target = bgr)
  expect_equal(dim(bgr), c(4, 6, 3))

  deep <- zeros(4, 6, 3, "16U")
  changeBitDepth(img, "16U", target = deep)
  expect_equal(bitdepth(deep), "16U")
})
