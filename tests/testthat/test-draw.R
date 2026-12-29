color_drawers <- list(
  drawRectangle = function(img, ...) drawRectangle(img, 3, 3, 15, 15, ...),
  drawRotatedRectangle = function(img, ...) {
    drawRotatedRectangle(img, 10, 10, 8, 6, 0, ...)
  },
  drawCircle = function(img, ...) drawCircle(img, 10, 10, 4, ...),
  drawEllipse = function(img, ...) drawEllipse(img, 10, 10, 5, 3, 0, ...),
  drawLine = function(img, ...) drawLine(img, 3, 3, 15, 15, ...),
  drawArrow = function(img, ...) drawArrow(img, 3, 3, 15, 15, ...),
  drawPolyline = function(img, ...) {
    drawPolyline(
      img,
      matrix(c(3, 3, 15, 3, 15, 15), ncol = 2, byrow = TRUE),
      ...
    )
  },
  fillPoly = function(img, ...) {
    fillPoly(img, matrix(c(3, 3, 15, 3, 15, 15), ncol = 2, byrow = TRUE), ...)
  },
  fillConvexPoly = function(img, ...) {
    fillConvexPoly(
      img,
      matrix(c(3, 3, 15, 3, 15, 15), ncol = 2, byrow = TRUE),
      ...
    )
  },
  setTo = function(img, ...) setTo(img, target = "self", ...)
)

for (name in names(color_drawers)) {
  test_that(paste(name, "scales color and alpha on both devices"), {
    draw <- color_drawers[[name]]
    for (depth in c("16U", "32F")) {
      maximum <- if (depth == "16U") 65535 else 1
      for (gpu in c(FALSE, TRUE)) {
        img <- on_device(zeros(20, 20, 4, depth), gpu)
        draw(img, color = "#FFFFFF80", scale = TRUE)
        arr <- device_array(img)
        painted <- arr[,, 1] > 0
        expect_gt(sum(painted), 0)
        for (channel in 1:3) {
          expect_equal(unique(arr[,, channel][painted]), maximum)
        }
        expect_equal(
          unique(arr[,, 4][painted]),
          128 / 255 * maximum,
          tolerance = if (depth == "32F") 1e-6 else 0
        )
      }
    }
  })

  test_that(paste(name, "warns for lost colors, the default included"), {
    draw <- color_drawers[[name]]
    for (channels in 1:2) {
      img <- zeros(20, 20, channels)
      # the fill functions default to white, the others to red
      if (name %in% c("fillPoly", "fillConvexPoly")) {
        expect_no_warning(draw(img))
      } else {
        expect_warning(draw(img), "not gray")
      }
      expect_snapshot(draw(img, color = "red"))
      expect_no_warning(draw(img, color = "white"))
      if (channels == 2) {
        expect_no_warning(draw(img, color = "blue"))
      }
    }
    img <- zeros(20, 20, 3, "16U")
    draw(img, color = "white", scale = FALSE)
    expect_equal(max(as.array(img)), 255)
    draw(img, color = "white")
    expect_equal(max(as.array(img)), 65535)

    img <- zeros(20, 20, 4, "32F")
    expect_no_warning(draw(img, scale = TRUE))
    arr <- as.array(img)
    expect_equal(max(arr), 1)
    expect_equal(unique(arr[,, 4][arr[,, 3] > 0]), 1)
  })
}

test_that("drawText() keeps 8U scaling unchanged and blends each color channel", {
  for (gpu in c(FALSE, TRUE)) {
    mask <- on_device(zeros(20, 20, 1), gpu)
    drawText(mask, "A", 2, 2, font_scale = 0.5, color = "white")
    coverage <- device_array(mask)[,, 1]
    expect_gt(sum(coverage), 0)

    for (channels in c(1, 3, 4)) {
      color <- if (channels == 1) "#80808080" else "#4080C080"
      values <- if (channels == 1) 128 else c(192, 128, 64)
      img <- on_device(zeros(20, 20, channels), gpu)
      unscaled <- on_device(zeros(20, 20, channels), gpu)
      drawText(img, "A", 2, 2, font_scale = 0.5, color = color, scale = TRUE)
      drawText(unscaled, "A", 2, 2, font_scale = 0.5, color = color)
      arr <- device_array(img)

      expect_identical(arr, device_array(unscaled))
      for (channel in seq_along(values)) {
        expect_equal(
          arr[,, channel],
          floor((coverage * values[channel] + 127) / 255)
        )
      }
      if (channels == 4) {
        expect_equal(arr[,, 4], coverage)
      }
    }
  }
})

test_that("drawText warns for lost colors, the default included", {
  draw <- function(img, ...) drawText(img, "A", 2, 2, font_scale = 0.5, ...)
  img <- zeros(20, 20, 1)
  expect_warning(draw(img), "not gray")
  expect_snapshot(draw(img, color = "red"))
  expect_equal(max(as.array(img)), 0)
  expect_no_warning(draw(img, color = "white", scale = TRUE))
  expect_equal(max(as.array(img)), 255)
})

test_that("setTo() scales a new image without changing its source", {
  img <- zeros(2, 3, 3, "32F")
  out <- setTo(img, color = "white", scale = TRUE)
  expect_equal(as.array(out), array(1, c(2, 3, 3)))
  expect_equal(as.array(img), array(0, c(2, 3, 3)))
})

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

test_that("getTextSize() stops on input that it cannot measure", {
  expect_snapshot(error = TRUE, {
    getTextSize(NA_character_)
    getTextSize(c("a", "b"))
    getTextSize("a", font_face = "arial")
    getTextSize("a", font_face = c("plain", "simplex"))
    getTextSize("a", font_scale = 0)
    getTextSize("a", font_scale = NA_real_)
    getTextSize("a", font_scale = Inf)
    getTextSize("a", font_scale = c(1, 2))
    getTextSize("a", font_scale = TRUE)
    getTextSize("a", italic = NA)
    getTextSize("a", thickness = 0)
    getTextSize("a", thickness = 1.9)
  })
  expect_equal(getTextSize(""), c(0, 0))
})

test_that("polygon drawing puts x and y in place and rounds fractions", {
  filled <- matrix(0, 7, 9)
  filled[2:4, 2:6] <- 255
  outline <- filled
  outline[3, 3:5] <- 0
  draw <- function(f, pts, ...) {
    img <- zeros(7, 9, 1, "8U")
    f(img, pts, color = "white", ...)
    unname(as.matrix(img))
  }
  pts <- cbind(c(2, 6, 6, 2), c(2, 2, 4, 4))

  # 0.4 rounds down and 0.6 rounds up, to the same rectangle.
  for (p in list(pts, pts + 0.4, pts - 0.4)) {
    expect_equal(draw(fillPoly, p), filled)
    expect_equal(draw(fillConvexPoly, p), filled)
    expect_equal(draw(drawPolyline, p, closed = TRUE), outline)
  }
})
