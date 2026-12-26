test_that("canny() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, canny(img, 50, 50, target = "x"))
})

test_that("canny() requires an 8U single-channel target", {
  img <- zeros(4, 6, 3, "8U")

  expect_error(canny(img, 1, 2, target = zeros(4, 6, 3, "8U")), "'target'")
  expect_no_error(canny(img, 1, 2, target = zeros(4, 6, 1, "8U")))
})
