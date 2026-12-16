test_that("imhist() counts the pixels of each value", {
  img <- zeros(2, 3, 1, "8U")
  pset(img, 1:3, c(1, 1, 1), matrix(c(0, 10, 10), nrow = 1))
  h <- imhist(img, nbins = 256, range = c(0, 256))

  expect_equal(colnames(h), c("value", "C1"))
  expect_equal(dim(h), c(256, 2))
  expect_equal(unname(h[1, "C1"]), 4)
  expect_equal(unname(h[11, "C1"]), 2)
  expect_equal(sum(h[, "C1"]), 6)
})

test_that("min(), max() and mean() on an Image name the Image object they need", {
  expect_snapshot(error = TRUE, min.Rcpp_Image(1))
  expect_snapshot(error = TRUE, max.Rcpp_Image(1))
  expect_snapshot(error = TRUE, mean.Rcpp_Image(1))
})

test_that("mean() on a list names the valid values of target", {
  img <- zeros(5, 5, 1, "8U")
  expect_snapshot(error = TRUE, mean(list(img), target = "x"))
})

test_that("minMaxLoc(), countNonZero() and imhist() name the Image object", {
  expect_snapshot(error = TRUE, minMaxLoc(1))
  expect_snapshot(error = TRUE, countNonZero(1))
  expect_snapshot(error = TRUE, imhist(1))
})
