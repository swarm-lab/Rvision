test_that("arithmetic and bitwise operators name the valid values of target", {
  img <- zeros(5, 5, 1, "8U")

  expect_snapshot(error = TRUE, add(img, img, "x"))
  expect_snapshot(error = TRUE, subtract(img, img, "x"))
  expect_snapshot(error = TRUE, multiply(img, img, "x"))
  expect_snapshot(error = TRUE, divide(img, img, "x"))
  expect_snapshot(error = TRUE, absdiff(img, img, "x"))
  expect_snapshot(error = TRUE, bitMin(img, img, "x"))
  expect_snapshot(error = TRUE, bitMax(img, img, "x"))
  expect_snapshot(error = TRUE, bitAnd(img, img, "x"))
  expect_snapshot(error = TRUE, bitOr(img, img, "x"))
  expect_snapshot(error = TRUE, bitNot(img, "x"))
})

test_that("compare() names the valid values of target", {
  img <- zeros(5, 5, 1, "8U")
  expect_snapshot(error = TRUE, compare(img, img, "==", "x"))
})

test_that("exp(), log() and sqrt() name the valid values of target", {
  img <- zeros(5, 5, 1, "32F")
  expect_snapshot(error = TRUE, exp(img, target = "x"))
  expect_snapshot(error = TRUE, log(img, target = "x"))
  expect_snapshot(error = TRUE, sqrt(img, target = "x"))
})

test_that("sum() on a list names the valid values of target", {
  img <- zeros(5, 5, 1, "8U")
  expect_snapshot(error = TRUE, sum(list(img), target = "x"))
})
