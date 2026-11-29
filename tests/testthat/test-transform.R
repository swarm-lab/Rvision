make_disc <- function() {
  img <- zeros(61, 101, 1, "8U", "GRAY")
  drawCircle(img, 51, 31, 15, color = "white", thickness = -1)
  img
}

test_that("warpPolar() default center is the center of a non-square image", {
  disc <- make_disc()

  expect_equal(
    as.matrix(warpPolar(disc)),
    as.matrix(warpPolar(disc, center = c(51, 31)))
  )
})

test_that("warpPolar() maps a centered disc to constant rows near the center", {
  disc <- make_disc()

  out <- as.matrix(warpPolar(disc))[,, 1]
  deviation <- function(cols) {
    max(abs(sweep(out[, cols], 2, colMeans(out[, cols]))))
  }
  expect_lte(deviation(40:46), 0.1 * 255)
  expect_lte(deviation(54:60), 0.1 * 255)

  expect_gt(sum(as.matrix(warpPolar(disc, mode = "log"))), 0)
})

test_that("warpPolar() output size follows target", {
  disc <- make_disc()

  expect_equal(dim(warpPolar(disc)), dim(disc))

  target <- zeros(40, 70, 1, "8U", "GRAY")
  warpPolar(disc, target = target)
  expect_gt(sum(as.matrix(target)), 0)
})

test_that("warpPolar() inverse_map undoes the transformation", {
  disc <- make_disc()

  back <- warpPolar(warpPolar(disc), inverse_map = TRUE)
  diff <- abs(
    as.matrix(back)[21:41, 36:66, 1] - as.matrix(disc)[21:41, 36:66, 1]
  )
  expect_lte(mean(diff) / 255, 0.1)
})

test_that("warpPolar() validates its arguments", {
  disc <- make_disc()

  expect_snapshot(warpPolar(disc, mode = "bad"), error = TRUE)
  expect_snapshot(warpPolar(disc, target = "bad"), error = TRUE)
  expect_snapshot(warpPolar(1), error = TRUE)
})

test_that("rotateScale() default center is the center of a non-square image", {
  disc <- make_disc()

  rotated <- rotateScale(disc, angle = 90)
  expect_lte(mean(abs(as.matrix(rotated) - as.matrix(disc))) / 255, 0.005)

  off_center <- rotateScale(disc, center = c(50, 30), angle = 90)
  expect_gt(mean(abs(as.matrix(off_center) - as.matrix(disc))) / 255, 0.01)
})
