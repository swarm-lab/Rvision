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

test_that("imhist() labels each bin with its lower edge", {
  img <- zeros(2, 3, 1, "8U")
  pset(img, 1:3, c(1, 1, 1), matrix(c(0, 10, 10), nrow = 1))

  h <- imhist(img)
  expect_equal(dim(h), c(256, 2))
  expect_equal(unname(h[, "value"]), 0:255)

  h4 <- imhist(img, nbins = 4, range = c(0, 8))
  expect_equal(unname(h4[, "value"]), c(0, 2, 4, 6))
  expect_equal(unname(h4[, "C1"]), c(4, 0, 0, 0))

  img16 <- zeros(2, 3, 1, "16U")
  pset(img16, 1:3, c(1, 1, 1), matrix(c(0, 1000, 65535), nrow = 1))
  h16 <- imhist(img16, nbins = 65536, range = c(0, 65536))
  expect_equal(unname(h16[, "value"]), 0:65535)
  expect_equal(unname(h16[c(1, 1001, 65536), "C1"]), c(4, 1, 1))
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

test_that("imhist() names the depths it accepts", {
  expect_snapshot(error = TRUE, imhist(zeros(2, 2, 1, "8S")))
})

test_that("mean() of images replaces the content of target", {
  a <- zeros(4, 6, 1, "32F") + 10
  b <- zeros(4, 6, 1, "32F") + 20
  target <- zeros(4, 6, 1, "32F") + 100

  mean(list(a, b), target = target)
  expect_equal(range(as.array(target)), c(15, 15))
  mean(list(a, b), target = target)
  expect_equal(range(as.array(target)), c(15, 15))
  mean(list(a, b), target = a)
  expect_equal(range(as.array(a)), c(15, 15))

  expect_error(mean(list(a, b), target = zeros(2, 2, 1, "32F")), "'target'")
  expect_error(mean(list(a, b), target = zeros(4, 6, 1, "8U")), "'target'")
})

test_that("sum() and mean() of an image give one value for each channel", {
  for (nch in 1:4) {
    a <- array(seq_len(3 * 5 * nch)^2, c(3, 5, nch))
    img <- image(a)

    mask <- zeros(3, 5, 1) + 255
    expect_equal(unname(sum(img)), apply(a, 3, sum))
    expect_equal(unname(mean(img)), apply(a, 3, mean))
    expect_equal(unname(mean(img, mask = mask)), apply(a, 3, mean))
  }

  img <- image(array(0, c(3, 5, 3)))
  expect_named(sum(img), c("B", "G", "R"))
  expect_named(mean(img), c("B", "G", "R"))
})
