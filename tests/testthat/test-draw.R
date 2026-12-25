test_that("drawArrow() draws a red arrow on the CPU and on the GPU", {
  for (gpu in c(FALSE, TRUE)) {
    img <- on_device(zeros(20, 30, 3, "8U"), gpu)
    drawArrow(img, 2, 2, 25, 15)
    arr <- device_array(img)
    expect_gt(sum(arr[,, 3]), 0, label = paste("red, GPU:", gpu))
    expect_equal(
      sum(arr[,, 1:2]),
      0,
      label = paste("blue and green, GPU:", gpu)
    )
  }
})

test_that("fillPoly() rejects a color with more than 4 values", {
  img <- zeros(5, 5, 3, "8U")
  poly <- data.frame(x = c(1, 1, 4, 4), y = c(1, 4, 4, 1))

  expect_snapshot(fillPoly(img, poly, color = c("red", "blue")), error = TRUE)
})

test_that("inpaint() names the valid values of target", {
  img <- zeros(10, 10, 3, "8U")
  mask <- zeros(10, 10, 1, "8U")
  expect_snapshot(error = TRUE, inpaint(img, mask, target = "x"))
})

test_that("drawText() puts the edge of the text on row y, for every thickness", {
  for (gpu in c(FALSE, TRUE)) {
    for (thickness in 1:3) {
      for (bl_orig in c(TRUE, FALSE)) {
        img <- on_device(zeros(60, 100, 3, "8U"), gpu)
        drawText(img, "A", 20, 30, thickness = thickness, bl_orig = bl_orig)
        rows <- which(device_array(img)[,, 3] > 0, arr.ind = TRUE)[, 1]
        edge <- if (bl_orig) min(rows) else max(rows)
        expect_equal(
          edge,
          30,
          label = paste(
            "edge row, GPU:",
            gpu,
            "thickness:",
            thickness,
            "bl_orig:",
            bl_orig
          )
        )
      }
    }
  }
})

test_that("a drawn color is opaque on a 4-channel image", {
  img <- zeros(20, 20, 4)
  drawCircle(img, 10, 10, 5, color = "white", thickness = -1)
  expect_equal(as.vector(pget(img, 10, 10)), c(255, 255, 255, 255))

  img <- zeros(20, 20, 4)
  square <- matrix(c(1, 1, 20, 1, 20, 20, 1, 20), ncol = 2, byrow = TRUE)
  fillPoly(img, square, color = "white")
  expect_equal(as.vector(pget(img, 10, 10)), c(255, 255, 255, 255))

  img <- zeros(20, 20, 3)
  drawCircle(img, 10, 10, 5, color = "white", thickness = -1)
  expect_equal(as.vector(pget(img, 10, 10)), c(255, 255, 255))
})
