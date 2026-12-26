test_that("getStructuringElement() puts the height in the rows", {
  expect_equal(dim(getStructuringElement("rectangle", 1, 2)), c(3, 5))
  expect_equal(dim(getStructuringElement("ellipse", 2, 3)), c(5, 7))
})

test_that("getStructuringElement() draws a cross", {
  expect_equal(
    getStructuringElement("cross", 2, 1),
    matrix(c(0, 0, 1, 0, 0, 1, 1, 1, 1, 1, 0, 0, 1, 0, 0), nrow = 5)
  )
})

test_that("getGaborKernel() puts the height in the rows", {
  k <- getGaborKernel(5, 3, theta = 0)

  expect_equal(dim(k), c(3, 5))
  expect_equal(k[2, 3], 1)
  expect_equal(k, k[, 5:1])
  expect_equal(k, k[3:1, ])
})

test_that("filters name the Image object they need", {
  expect_snapshot(error = TRUE, filter2D(1, matrix(1, 3, 3)))
  expect_snapshot(error = TRUE, sepFilter2D(1, 1, 1))
  expect_snapshot(error = TRUE, gaussianBlur(1))
  expect_snapshot(error = TRUE, boxFilter(1))
  expect_snapshot(error = TRUE, blur(1))
  expect_snapshot(error = TRUE, medianBlur(1))
  expect_snapshot(error = TRUE, sqrBoxFilter(1))
  expect_snapshot(error = TRUE, scharr(1))
  expect_snapshot(error = TRUE, sobel(1))
  expect_snapshot(error = TRUE, laplacian(1))
  expect_snapshot(error = TRUE, spatialGradient(1))
  expect_snapshot(error = TRUE, adaptiveThreshold(1))
  expect_snapshot(error = TRUE, threshold(1))
  expect_snapshot(error = TRUE, autothreshold(1))
  expect_snapshot(error = TRUE, invert(1))
  expect_snapshot(error = TRUE, pyrDown(1))
  expect_snapshot(error = TRUE, pyrUp(1))
})

test_that("filters name the valid values of target", {
  img <- zeros(5, 5, 1, "8U")
  k <- matrix(1, 3, 3)

  expect_snapshot(error = TRUE, filter2D(img, k, target = "x"))
  expect_snapshot(error = TRUE, sepFilter2D(img, 1, 1, target = "x"))
  expect_snapshot(error = TRUE, gaussianBlur(img, target = "x"))
  expect_snapshot(error = TRUE, boxFilter(img, target = "x"))
  expect_snapshot(error = TRUE, blur(img, target = "x"))
  expect_snapshot(error = TRUE, medianBlur(img, 3, target = "x"))
  expect_snapshot(error = TRUE, sqrBoxFilter(img, target = "x"))
  expect_snapshot(error = TRUE, scharr(img, target = "x"))
  expect_snapshot(error = TRUE, sobel(img, target = "x"))
  expect_snapshot(error = TRUE, laplacian(img, target = "x"))
  expect_snapshot(error = TRUE, bilateralFilter(img, target = "x"))
  expect_snapshot(error = TRUE, adaptiveThreshold(img, target = "x"))
  expect_snapshot(error = TRUE, threshold(img, target = "x"))
  expect_snapshot(error = TRUE, invert(img, target = "x"))
  expect_snapshot(error = TRUE, pyrDown(img, target = "x"))
  expect_snapshot(error = TRUE, pyrUp(img, target = "x"))
})

test_that("pyrDown() accepts the fractional sizes that it passes to resize()", {
  expect_equal(dim(pyrDown(zeros(4, 5, 1))), c(2, 3, 1))
  expect_equal(dim(pyrDown(zeros(1, 1, 1))), c(1, 1, 1))
})

test_that("the filter functions require a target of the result shape", {
  img <- zeros(9, 7, 1, "8U") + 1
  wrong <- zeros(9, 8, 1, "8U")
  same <- list(
    blur,
    boxFilter,
    gaussianBlur,
    medianBlur,
    bilateralFilter,
    scharr,
    sobel,
    laplacian,
    threshold = function(x, ...) threshold(x, 0, ...),
    invert,
    adaptiveThreshold,
    filter2D = function(x, ...) filter2D(x, diag(3), ...),
    sepFilter2D = function(x, ...) sepFilter2D(x, c(1, 1, 1), c(1, 1, 1), ...)
  )

  for (f in same) {
    expect_error(f(img, target = wrong), "'target' must be")
    expect_no_error(f(img, target = zeros(9, 7, 1, "8U")))
  }

  expect_error(sqrBoxFilter(img, target = zeros(9, 7, 1, "8U")), "'target'")
  expect_no_error(sqrBoxFilter(img, target = zeros(9, 7, 1, "32F")))
  expect_error(pyrDown(img, target = zeros(4, 4, 1, "8U")), "'target' must be")
  expect_no_error(pyrDown(img, target = zeros(5, 4, 1, "8U")))
  expect_error(pyrUp(img, target = zeros(17, 14, 1, "8U")), "'target' must be")
  expect_no_error(pyrUp(img, target = zeros(18, 14, 1, "8U")))
})

test_that("pyrUp() returns the size given by output_size", {
  img <- zeros(5, 7, 1, "8U") + 100
  small <- pyrDown(img)

  big <- pyrUp(small, output_size = c(5, 7))
  expect_equal(dim(big), c(5, 7, 1))

  target <- zeros(5, 7, 1, "8U")
  pyrUp(small, target, output_size = c(5, 7))
  expect_equal(as.array(target), as.array(big))

  expect_snapshot(error = TRUE, pyrUp(small, output_size = c(4, 8)))
  expect_error(pyrUp(small, output_size = c(NA, 8)), "'output_size' must")
  expect_error(pyrUp(small, output_size = c(6.5, 8)), "'output_size' must")
  expect_error(pyrUp(small, target), "'target' must be")
})

test_that("pyrUp() rejects 3 columns from a 1-column image", {
  expect_error(pyrUp(zeros(1, 1, 1), output_size = c(3, 3)), "'output_size'")
})
