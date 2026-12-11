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
