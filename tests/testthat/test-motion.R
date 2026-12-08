test_that("createHanningWindow() creates a window of size (width, height)", {
  expect_equal(dim(createHanningWindow(c(10, 20))), c(20, 10, 1))
})

test_that("createHanningWindow() keeps the dimensions of target", {
  target <- zeros(10, 20, 1, "32F")
  createHanningWindow(target = target)

  expect_equal(dim(target), c(10, 20, 1))
})

test_that("createHanningWindow() and phaseCorrelate() stop on a GPU image", {
  img <- zeros(8, 8, 1, "32F")
  img$toGPU()
  cpu <- zeros(8, 8, 1, "32F")
  expect_error(createHanningWindow(c(8, 8), target = img), "fromGPU")
  expect_error(phaseCorrelate(img, cpu), "fromGPU")
})

test_that("createHanningWindow() and phaseCorrelate() name the fix for an image on the GPU", {
  img <- zeros(8, 8, 1, "32F")
  img$toGPU()
  cpu <- zeros(8, 8, 1, "32F")
  expect_snapshot(error = TRUE, createHanningWindow(c(8, 8), target = img))
  expect_snapshot(error = TRUE, phaseCorrelate(img, cpu))
})
