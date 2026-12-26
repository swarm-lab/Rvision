test_that("anisotropicDiffusion() names the valid values of target", {
  img <- zeros(10, 10, 3, "8U")
  expect_snapshot(error = TRUE, anisotropicDiffusion(img, target = "x"))
})

test_that("edgePreservingFilter() names the valid values of target", {
  img <- zeros(10, 10, 3, "8U")
  expect_snapshot(error = TRUE, edgePreservingFilter(img, target = "x"))
})

test_that("niBlackThreshold() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, niBlackThreshold(img, target = "x"))
})

test_that("thinning() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, thinning(img, target = "x"))
})

test_that("the ximgproc functions require a target of the shape of the image", {
  gray <- zeros(16, 14, 1, "8U")
  color <- zeros(16, 14, 3, "8U")
  calls <- list(
    list(color, anisotropicDiffusion),
    list(color, edgePreservingFilter),
    list(gray, niBlackThreshold),
    list(gray, thinning)
  )

  for (x in calls) {
    img <- x[[1]]
    f <- x[[2]]
    expect_error(
      f(img, target = zeros(16, 15, nchan(img), "8U")),
      "'target' must be"
    )
    expect_no_error(f(img, target = zeros(16, 14, nchan(img), "8U")))
  }
})
