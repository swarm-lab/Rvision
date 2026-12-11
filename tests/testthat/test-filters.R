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
