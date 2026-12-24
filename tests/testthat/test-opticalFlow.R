test_that("farneback() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, farneback(img, img, target = "x"))
})

test_that("plotOF() rejects an image on the GPU", {
  of <- toGPU(zeros(4, 4, 2, "32F"))
  expect_snapshot(error = TRUE, plotOF(of))
})
