test_that("canny() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, canny(img, 50, 50, target = "x"))
})
