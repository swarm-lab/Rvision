test_that("farneback() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, farneback(img, img, target = "x"))
})
