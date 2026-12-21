test_that("resize() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(
    error = TRUE,
    resize(img, height = 5, width = 5, target = "x")
  )
})

test_that("resize() accepts fractional computed dimensions", {
  img <- zeros(3, 3, 1, "8U")
  pset(img, c(1, 2, 3), c(1, 2, 3), matrix(c(50, 100, 200), nrow = 1))

  cases <- list(
    list(args = list(fx = 0.25, fy = 0.25), dim = c(1, 1, 1)),
    list(args = list(height = 2, fx = 0.5), dim = c(2, 1, 1))
  )

  for (case in cases) {
    result <- do.call(resize, c(list(image = img), case$args))
    target <- zeros(1, 1, 1, "8U")
    do.call(resize, c(list(image = img), case$args, list(target = target)))

    expect_equal(dim(result), case$dim)
    expect_equal(dim(target), case$dim)
    expect_equal(as.array(result), as.array(target))
  }
})

test_that("flip() names the Image object it needs", {
  expect_snapshot(error = TRUE, flip("x"))
})

test_that("flip() names the valid values of target", {
  img <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, flip(img, target = "x"))
})
