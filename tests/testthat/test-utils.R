test_that("col2bgr() keeps unscaled values, names and empty colors", {
  color <- c(first = "#12345680", second = "white")
  expected <- grDevices::col2rgb(color, alpha = TRUE)[c(3:1, 4), , drop = FALSE]
  expect_identical(col2bgr(color, alpha = TRUE), expected)
  expect_identical(col2bgr(color, alpha = TRUE, scale = FALSE), expected)
  expect_identical(dim(col2bgr(character())), c(3L, 0L))
})

test_that("col2bgr() scales every depth, including alpha", {
  maxima <- c(
    "8U" = 255,
    "8S" = 127,
    "16U" = 65535,
    "16S" = 32767,
    "32S" = 2147483647,
    "32F" = 1,
    "64F" = 1
  )
  for (depth in names(maxima)) {
    img <- zeros(1, 1, 4, depth)
    color <- c(black = "#00000000", mixed = "#4080C080", white = "white")
    expected <- matrix(c(0, 0, 0, 0, 192, 128, 64, 128, 255, 255, 255, 255), 4)
    dimnames(expected) <- list(c("blue", "green", "red", "alpha"), names(color))
    expect_equal(
      col2bgr(color, alpha = TRUE, scale = TRUE, image = img),
      expected / 255 * maxima[[depth]],
      info = depth
    )
  }
})

test_that("col2bgr() warns only for the specified color-loss cases", {
  one <- zeros(1, 1, 1)
  two <- zeros(1, 1, 2)
  expect_snapshot(invisible(col2bgr(c("red", "blue"), image = one)))
  expect_snapshot(invisible(col2bgr("red", image = two)))
  expect_no_warning(col2bgr(c("black", "white", "gray50"), image = one))
  expect_no_warning(col2bgr(c("black", "white", "blue", "green"), image = two))
  expect_no_warning(col2bgr(character(), image = one))
  for (n in 3:4) {
    expect_no_warning(col2bgr("red", image = zeros(1, 1, n)))
  }
})

test_that("col2bgr() rejects an invalid 'alpha'", {
  for (alpha in list(NA, NULL, c(TRUE, FALSE), 1, "yes")) {
    expect_error(col2bgr("white", alpha = alpha), "'alpha' must be TRUE or FALSE")
  }
})

test_that("col2bgr() rejects invalid scaling arguments", {
  for (scale in list(NA, NULL, c(TRUE, FALSE), 1, "yes")) {
    expect_snapshot(error = TRUE, col2bgr("white", scale = scale))
  }
  expect_snapshot(error = TRUE, col2bgr("white", scale = TRUE))
  expect_snapshot(error = TRUE, col2bgr("white", image = 1))
})

test_that("color functions scale to the bit depth by default", {
  white <- function(img) as.numeric(pget(img, 1, 1))[1]
  img <- zeros(3, 4, 3, "16U")
  map <- zeros(3, 4, 1, "32F")
  map[] <- -100
  shift <- matrix(c(1, 0, 0, 1, 100, 0), 2, 3)
  persp <- rbind(c(1, 0, 100), c(0, 1, 0), c(0, 0, 1))

  expect_identical(
    col2bgr("white", image = img),
    col2bgr("white", scale = TRUE, image = img)
  )
  expect_equal(white(border(img, 1, border_color = "white")), 65535)
  expect_equal(white(warpAffine(img, shift, border_color = "white")), 65535)
  expect_equal(
    white(warpPerspective(img, persp, border_color = "white")),
    65535
  )
  expect_equal(white(remap(img, map, map, border_color = "white")), 65535)
  float <- zeros(3, 4, 3, "32F")
  floodFill(float)
  expect_equal(white(float), 1)
})
