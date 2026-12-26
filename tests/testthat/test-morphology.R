dilated_pixels <- function(kernel) {
  img <- zeros(9, 9, 1, "8U")
  pset(img, 5, 5, matrix(255, nrow = 1))
  out <- morph(img, "dilate", kernel = kernel)
  unname(which(as.array(out)[,, 1] > 0, arr.ind = TRUE))
}

test_that("morph() applies a custom kernel in one orientation for every numeric type", {
  kernel <- matrix(c(1, 0, 0, 1, 1, 0, 0, 0, 1, 0, 0, 0, 0, 1, 1), nrow = 3)
  expected <- rbind(c(5, 3), c(6, 3), c(6, 5), c(4, 6), c(5, 6), c(4, 7))

  expect_equal(dilated_pixels(kernel), expected)
  expect_equal(dilated_pixels(`storage.mode<-`(kernel, "integer")), expected)
  expect_equal(dilated_pixels(kernel == 1), expected)
})

test_that("morph() names the valid values of target (default kernel)", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, morph(img, "erode", target = "x"))
})

test_that("morph() names the valid values of target (custom kernel)", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(
    error = TRUE,
    morph(img, "erode", kernel = matrix(1, 3, 3), target = "x")
  )
})

test_that("morph() requires a target of the shape of the image", {
  img <- zeros(9, 7, 1, "8U")
  calls <- list(
    function(t) morph(img, "erode", target = t),
    function(t) morph(img, "erode", kernel = matrix(1, 3, 3), target = t)
  )

  for (f in calls) {
    expect_error(f(zeros(9, 8, 1, "8U")), "'target' must be")
    expect_no_error(f(zeros(9, 7, 1, "8U")))
  }
})
