test_that("createHanningWindow() creates a window of size (width, height)", {
  expect_equal(dim(createHanningWindow(c(10, 20))), c(20, 10, 1))
})

test_that("createHanningWindow() rejects fractional new window sizes", {
  expect_snapshot(error = TRUE, createHanningWindow(c(3.5, 4.5)))
})

test_that("createHanningWindow() requires win_size and bitdepth to match target", {
  target <- zeros(10, 20, 1, "32F")

  expect_error(createHanningWindow(c(3.5, 4.5), target = target), "'win_size'")
  expect_error(createHanningWindow(c(10, 20), target = target), "'target'")
  expect_error(
    createHanningWindow(target = target, bitdepth = "64F"),
    "'target'"
  )
  createHanningWindow(c(20, 10), target = target, bitdepth = "32F")
  expect_gt(max(target), 0)
})

test_that("createHanningWindow() keeps the dimensions of target", {
  target <- zeros(10, 20, 1, "32F")
  createHanningWindow(target = target)

  expect_equal(dim(target), c(10, 20, 1))
})

test_that("createHanningWindow() and phaseCorrelate() stop on a GPU image", {
  img <- zeros(8, 8, 1, "32F")
  toGPU(img)
  cpu <- zeros(8, 8, 1, "32F")
  expect_error(createHanningWindow(c(8, 8), target = img), "fromGPU")
  expect_error(phaseCorrelate(img, cpu), "fromGPU")
})

test_that("createHanningWindow() and phaseCorrelate() name the fix for an image on the GPU", {
  img <- zeros(8, 8, 1, "32F")
  toGPU(img)
  cpu <- zeros(8, 8, 1, "32F")
  expect_snapshot(error = TRUE, createHanningWindow(c(8, 8), target = img))
  expect_snapshot(error = TRUE, phaseCorrelate(img, cpu))
})

test_that("createHanningWindow() names the valid values of target", {
  expect_snapshot(error = TRUE, createHanningWindow(c(8, 8), target = "x"))
})

test_that("phaseCorrelate() applies the window", {
  file <- system.file("sample_img/dots.jpg", package = "Rvision")
  dots <- changeBitDepth(changeColorSpace(image(file), "BGR", "GRAY"), "32F")
  shifted <- warpAffine(dots, rbind(c(1, 0, 10), c(0, 1, 10)))
  w <- createHanningWindow(dim(dots)[2:1])
  w1 <- ones(dim(dots)[1], dim(dots)[2], 1, "32F")

  plain <- phaseCorrelate(dots, shifted)
  windowed <- phaseCorrelate(dots, shifted, w)

  expect_lt(max(abs(windowed[2:3] - c(-10, -10))), 0.1)
  expect_false(identical(windowed[1], plain[1]))
  expect_equal(phaseCorrelate(dots, shifted, w1), plain)
})
