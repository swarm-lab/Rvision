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
