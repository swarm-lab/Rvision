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

test_that("the operator functions require a target of the result shape", {
  img <- zeros(4, 6, 3, "8U")
  wrong <- zeros(4, 5, 3, "8U")
  binary <- list(add, subtract, multiply, divide, absdiff)
  binary <- c(binary, list(bitAnd, bitOr, bitMin, bitMax))

  for (f in binary) {
    expect_error(f(img, img, wrong), "'target' must be")
    expect_error(f(img, 1, wrong), "'target' must be")
    expect_error(f(1, img, wrong), "'target' must be")
  }
  expect_error(compare(img, img, "==", wrong), "'target' must be")
  expect_error(compare(img, 1, "==", wrong), "'target' must be")
  expect_error(compare(1, img, "==", wrong), "'target' must be")
  expect_error(bitNot(img, wrong), "'target' must be")
  expect_snapshot(error = TRUE, add(img, img, wrong))
  expect_snapshot(error = TRUE, compare(img, 1, "==", zeros(4, 6, 3, "16U")))
  expect_snapshot(error = TRUE, absdiff(img, 1, zeros(4, 6, 3, "16U")))

  deep <- zeros(4, 6, 3, "16U")
  add(changeBitDepth(img, "8U") + 200, 100, deep)
  expect_equal(range(as.array(deep)), c(300, 300))

  mask <- zeros(4, 6, 3, "8U")
  compare(changeBitDepth(img, "16U"), 0, "==", mask)
  expect_equal(range(as.array(mask)), c(255, 255))
})

test_that("sum() of images replaces the content of target", {
  a <- zeros(4, 6, 1, "32F") + 10
  b <- zeros(4, 6, 1, "32F") + 20
  target <- zeros(4, 6, 1, "32F") + 100

  sum(list(a, b), target = target)
  expect_equal(range(as.array(target)), c(30, 30))
  sum(list(a, b), target = target)
  expect_equal(range(as.array(target)), c(30, 30))
  sum(list(a, b), target = a)
  expect_equal(range(as.array(a)), c(30, 30))

  expect_error(sum(list(a, b), target = zeros(2, 2, 1, "32F")), "'target'")
})

test_that("sum() of images keeps a GPU target on the GPU", {
  x <- zeros(4, 6, 1, "32F") + 1
  target <- zeros(4, 6, 1, "32F")
  toGPU(target)
  sum(list(x, x), target = target)
  expect_true(onGPU(target))
  mean(list(x, x), target = target)
  expect_true(onGPU(target))
})

test_that("a small e1 does not let the operators resize target", {
  e1 <- zeros(1, 1, 1, "8U")
  e2 <- zeros(10, 12, 1, "8U")

  expect_error(add(e1, e2, target = zeros(1, 1, 1, "8U")), "'target'")
  expect_error(compare(e1, e2, target = zeros(1, 1, 1, "8U")), "'target'")
  target <- zeros(10, 12, 1, "8U")
  add(e1, e2 + 5, target = target)
  expect_equal(range(as.array(target)), c(5, 5))
})

test_that("checkImageSize() counts the bytes of every channel and depth", {
  limit <- min(mem.maxVSize() * 2^20, 2^53)
  n <- floor(limit / 16) # 2 channels of 8 bytes each

  expect_no_error(checkImageSize(n, 1, 2, "64F", "'n'"))
  expect_error(checkImageSize(n + 1, 1, 2, "64F", "'n'"), "memory limit")
})

test_that("checkImageSize() allows at most 2^53 bytes without a memory limit", {
  old <- mem.maxVSize()
  withr::defer(mem.maxVSize(old))
  mem.maxVSize(Inf)

  expect_no_error(checkImageSize(2^53, 1, 1, "8U", "'n'"))
  expect_error(checkImageSize(2^53, 2, 1, "8U", "'n'"), "memory limit")
})

test_that("isWhole() is TRUE only for one whole number that fits in an integer", {
  yes <- list(1L, 0, -3, .Machine$integer.max, -.Machine$integer.max)
  no <- list(
    2^31,
    -2^31,
    1.5,
    1 + 1e-10,
    NA_real_,
    NA_integer_,
    NaN,
    Inf,
    TRUE,
    "1",
    NULL,
    numeric(0),
    c(1, 2),
    factor(1),
    structure(1, class = "integer64")
  )

  for (x in yes) {
    expect_true(!!isWhole(x))
  }
  for (x in no) {
    expect_false(!!isWhole(x))
  }
})
