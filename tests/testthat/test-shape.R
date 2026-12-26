test_that("fitEllipse() finds the center and axes of a known ellipse", {
  t <- seq(0, 2 * pi, length.out = 50)[-50]
  x <- 10 + 3 * cos(t)
  y <- 20 + 2 * sin(t)

  for (method in c("original", "ams", "direct")) {
    fit <- fitEllipse(x, y, method)

    expect_equal(fit$center, c(10, 20), tolerance = 1e-5, info = method)
    expect_equal(
      sort(c(fit$width, fit$height)),
      c(4, 6),
      tolerance = 1e-5,
      info = method
    )
    expect_equal(fit$angle %% 180, 90, tolerance = 1e-5, info = method)
  }
})

test_that("minAreaRect() finds the center and sides of a known rectangle", {
  rect <- minAreaRect(c(0, 4, 4, 0), c(0, 0, 2, 2))

  expect_equal(rect$center, c(2, 1))
  expect_equal(sort(c(rect$width, rect$height)), c(2, 4))
})

test_that("convexHull() returns the corner indices and skips an inner point", {
  hull <- convexHull(c(0, 2, 2, 0, 1), c(0, 0, 2, 2, 1))

  expect_setequal(hull, 1:4)
})

test_that("the shape functions accept integer coordinates", {
  x <- c(5L, 4L, 0L, -4L, -5L, -4L, 0L, 4L)
  y <- c(0L, 2L, 3L, 2L, 0L, -2L, -3L, -2L)

  for (method in c("original", "ams", "direct")) {
    expect_equal(
      fitEllipse(x, y, method),
      fitEllipse(x + 0, y + 0, method),
      info = method
    )
  }
  expect_equal(
    minAreaRect(c(0L, 4L, 4L, 0L), c(0L, 0L, 2L, 2L)),
    minAreaRect(c(0, 4, 4, 0), c(0, 0, 2, 2))
  )
  expect_equal(
    convexHull(c(0L, 2L, 2L, 0L, 1L), c(0L, 0L, 2L, 2L, 1L)),
    convexHull(c(0, 2, 2, 0, 1), c(0, 0, 2, 2, 1))
  )
})

test_that("connectedComponents() names the bottom-left corner of each rectangle", {
  img <- zeros(41, 61, 1, "8U")
  x <- rep(18:22, each = 5)
  y <- rep(28:32, times = 5)
  pset(img, x, y, matrix(255, 1, length(x)))

  stats <- connectedComponents(img)$stats

  expect_equal(stats[, "label"], c(0, 1))
  expect_equal(stats[, "left"], c(1, 18))
  expect_equal(stats[, "bottom"], c(1, 28))
  expect_equal(stats[, "width"], c(61, 5))
  expect_equal(stats[, "height"], c(41, 5))
})

test_that("connectedComponents() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, connectedComponents(img, target = "x"))
})

test_that("minAreaRect() and fitEllipse() return the angle of the width axis", {
  th <- 30 * pi / 180
  rot <- matrix(c(cos(th), sin(th), -sin(th), cos(th)), 2)
  v <- rot %*% rbind(c(4, 4, -4, -4), c(1.5, -1.5, -1.5, 1.5))
  rect <- minAreaRect(20 + v[1, ], 30 + v[2, ])

  expect_equal(c(rect$height, rect$width), c(8, 3), tolerance = 1e-4)
  expect_equal(rect$angle %% 180, 120, tolerance = 1e-4)

  t <- seq(0, 2 * pi, length.out = 73)[-73]
  e <- rot %*% rbind(8 * cos(t), 3 * sin(t))

  for (method in c("original", "ams", "direct")) {
    ell <- fitEllipse(20 + e[1, ], 30 + e[2, ], method)

    expect_equal(
      c(ell$height, ell$width),
      c(16, 6),
      tolerance = 1e-4,
      info = method
    )
    expect_equal(ell$angle %% 180, 120, tolerance = 1e-4, info = method)
  }
})

test_that("connectedComponents() requires a target of the image size", {
  img <- zeros(4, 6, 1, "8U")

  expect_error(
    connectedComponents(img, target = zeros(2, 2, 1, "32S")),
    "'target'"
  )
  expect_no_error(connectedComponents(img, target = zeros(4, 6, 1, "16U")))
})
