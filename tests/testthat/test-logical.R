test_that("not() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, not(img, target = "x"))
})
