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

test_that("a number can come first when 'target' is an Image", {
  img <- zeros(2, 2, 1, "8U")
  pset(img, c(1, 2), c(1, 2), matrix(c(3, 9), 1, 2))

  for (op in list(absdiff, bitMin, bitMax, bitAnd, bitOr)) {
    target <- zeros(2, 2, 1, "8U")
    op(5, img, target)
    expect_identical(as.array(target), as.array(op(img, 5)))
  }
})

test_that("bitMin() and bitMax() reject two different bit depths", {
  a <- zeros(2, 2, 1, "8U")
  b <- zeros(2, 2, 1, "16U")

  for (op in list(bitMin, bitMax)) {
    expect_error(op(a, b), "bit depth")
    expect_error(op(a, b, target = "new"), "bit depth")
    expect_error(op(a, b, zeros(2, 2, 1, "8U")), "bit depth")
  }
})
