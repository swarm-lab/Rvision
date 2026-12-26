test_that("farneback() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, farneback(img, img, target = "x"))
})

test_that("plotOF() rejects an image on the GPU", {
  of <- toGPU(zeros(4, 4, 2, "32F"))
  expect_snapshot(error = TRUE, plotOF(of))
})

test_that("farneback() requires a 32F 2-channel target", {
  img <- zeros(32, 48, 1, "8U")

  expect_error(
    farneback(img, img, target = zeros(32, 48, 1, "32F")),
    "'target'"
  )
  expect_no_error(farneback(img, img, target = zeros(32, 48, 2, "32F")))
})
