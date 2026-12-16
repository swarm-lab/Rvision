test_that("resize() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(
    error = TRUE,
    resize(img, height = 5, width = 5, target = "x")
  )
})

test_that("flip() names the Image object it needs", {
  expect_snapshot(error = TRUE, flip("x"))
})

test_that("flip() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, flip(img, target = "x"))
})
