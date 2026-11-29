test_that("createHanningWindow() creates a window of size (width, height)", {
  expect_equal(dim(createHanningWindow(c(10, 20))), c(20, 10, 1))
})

test_that("createHanningWindow() keeps the dimensions of target", {
  target <- zeros(10, 20, 1, "32F")
  createHanningWindow(target = target)

  expect_equal(dim(target), c(10, 20, 1))
})
