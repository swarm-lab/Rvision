test_that("addWeighted() names the valid values of target", {
  img <- zeros(10, 10, 3, "8U")
  expect_snapshot(error = TRUE, addWeighted(img, img, target = "x"))
})

test_that("pow() names the valid values of target", {
  img <- zeros(10, 10, 1, "32F")
  expect_snapshot(error = TRUE, pow(img, 2, target = "x"))
})
