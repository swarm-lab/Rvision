test_that("matchTemplate() names the Image object it needs", {
  expect_snapshot(error = TRUE, matchTemplate("x", "y", "CCORR"))
})

test_that("matchTemplate() names the template it needs to be an Image", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, matchTemplate(img, "y", "CCORR"))
})

test_that("matchTemplate() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  tpl <- zeros(5, 5, 1, "8U")
  expect_snapshot(error = TRUE, matchTemplate(img, tpl, "CCORR", target = "x"))
})

test_that("inRange() names the valid values of target", {
  img <- zeros(10, 10, 3, "8U")
  expect_snapshot(error = TRUE, inRange(img, target = "x"))
})

test_that("inRange() requires an 8U single-channel target", {
  img <- zeros(4, 6, 3, "8U")

  expect_error(inRange(img, target = zeros(4, 6, 3, "8U")), "'target'")
  expect_no_error(inRange(img, target = zeros(4, 6, 1, "8U")))
})
