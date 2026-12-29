test_that("tile() repeats the image along both axes", {
  img <- zeros(4, 5, 3, "8U")
  tiled <- tile(img, 2, 3)

  expect_equal(dim(tiled), c(8, 15, 3))
})

test_that("plot() restores par(mar) when drawing fails", {
  withr::local_pdf(withr::local_tempfile(fileext = ".pdf"))
  img <- zeros(10, 10, 1, "8U")
  local_mocked_bindings(rasterImage = function(...) stop("boom"))
  old <- par("mar")

  expect_error(suppressMessages(plot(img)), "boom")
  expect_equal(par("mar"), old)
})

plot_values <- function(img, ...) {
  withr::local_pdf(withr::local_tempfile(fileext = ".pdf"))
  shown <- NULL
  testthat::with_mocked_bindings(
    suppressMessages(plot(img, ...)),
    rasterImage = function(image, ...) shown <<- image,
    .package = "Rvision"
  )
  shown
}

test_that("plot() keeps the dimensions of a 1-row colour image", {
  expect_equal(dim(plot_values(zeros(1, 5, 3, "8U"))), c(1, 5, 3))
})

test_that("plot() draws a 2-channel image in blue and green", {
  img <- zeros(1, 2, 2, "8U")
  pset(img, 1:2, c(1, 1), matrix(c(51, 102, 153, 204), 2, 2))
  shown <- plot_values(img)

  expect_equal(shown[1, , 1], c(0, 0))
  expect_equal(shown[1, , 2], c(102, 204) / 255)
  expect_equal(shown[1, , 3], c(51, 153) / 255)

  # the added red channel does not change the automatic range
  img <- zeros(1, 2, 2, "32F")
  pset(img, 1:2, c(1, 1), matrix(c(10, 20, 30, 40), 2, 2))
  shown <- plot_values(img)

  expect_equal(shown[1, , 1], c(0, 0))
  expect_equal(shown[1, , 2], c(1 / 3, 1))
  expect_equal(shown[1, , 3], c(0, 2 / 3))
})

test_that("plot() places whole pixels for any xlim and ylim", {
  withr::local_pdf(withr::local_tempfile(fileext = ".pdf"))
  shown <- NULL
  local_mocked_bindings(
    rasterImage = function(image, ...) shown <<- list(image = image, ...)
  )
  img <- zeros(4, 5, 1, "8U")
  edges <- function() {
    c(shown$xleft, shown$xright, shown$ybottom, shown$ytop)
  }

  suppressMessages(plot(img, xlim = c(1.5, 3.2), ylim = c(1.5, 3.2)))
  expect_equal(dim(shown$image), c(4, 4, 3))
  expect_equal(edges(), c(0.5, 4.5, 0.5, 4.5))

  suppressMessages(plot(img, xlim = c(0, 100)))
  expect_equal(dim(shown$image), c(4, 5, 3))
  expect_equal(edges(), c(0.5, 5.5, 0.5, 4.5))

  suppressMessages(plot(img, xlim = c(3, 3)))
  expect_equal(dim(shown$image), c(4, 1, 3))
})

test_that("plot() names 'xlim' and 'ylim' when it rejects them", {
  img <- zeros(4, 5, 1, "8U")
  expect_snapshot(error = TRUE, {
    plot(img, xlim = "a")
    plot(img, xlim = c(1, 2, 3))
    plot(img, xlim = c(NA, 1))
    plot(img, xlim = c(4, 2))
    plot(img, xlim = c(10, 20))
    plot(img, ylim = c(3, 1))
    plot(img, ylim = c(10, 20))
  })
})

test_that("plot() scales an integer image by the range of its type", {
  img <- zeros(1, 3, 1, "16U")
  pset(img, 1:3, c(1, 1, 1), matrix(c(1000, 2000, 3000), nrow = 1))

  expect_equal(plot_values(img)[1, , 1], c(1000, 2000, 3000) / 65535)
})

test_that("plot() does not apply 'range' to alpha", {
  img <- image(
    array(rep(c(100, 150, 200, 255), each = 2), c(1, 2, 4)),
    bitdepth = "8U"
  )
  shown <- plot_values(img, range = c(0, 1000))
  expect_equal(shown[1, 1, ], c(0.2, 0.15, 0.1, 1))

  img <- image(
    array(rep(c(0, 0.2, 0.2, 0.5), each = 2), c(1, 2, 4)),
    bitdepth = "64F"
  )
  expect_equal(plot_values(img)[1, 1, ], c(1, 1, 0, 0.5))
})

test_that("plot() takes the float range from the whole image", {
  img <- image(array(c(0, 0.25, 0.5, 10), c(1, 4, 1)), bitdepth = "64F")

  expect_equal(plot_values(img, xlim = c(1, 3))[1, , 1], c(0, 0.025, 0.05))
})

test_that("plot() accepts every view that shows part of the image", {
  img <- zeros(4, 4, 1, "8U")

  expect_equal(dim(plot_values(img, xlim = c(4.6, 9))), c(4, 1, 3))
  expect_equal(dim(plot_values(img, ylim = c(-3, 0.4))), c(1, 4, 3))
  expect_equal(dim(plot_values(img, ylim = c(4.6, 9))), c(1, 4, 3))
  expect_error(plot_values(img, xlim = c(5, 9)), "overlap the columns")
  expect_error(plot_values(img, ylim = c(-3, 0)), "overlap the rows")
})

test_that("plot() rejects integer64 'range', 'xlim' and 'ylim'", {
  img <- zeros(4, 4, 1, "8U")
  x <- structure(c(1, 2), class = "integer64")

  expect_error(plot_values(img, range = x), "'range' must be")
  expect_error(plot_values(img, xlim = x), "'xlim' must be")
  expect_error(plot_values(img, ylim = x), "'ylim' must be")
})

test_that("plot() draws y = 1 at the bottom", {
  img <- zeros(2, 1, 1, "8U")
  pset(img, 1, 1, matrix(255))

  expect_equal(plot_values(img)[, 1, 1], c(0, 1))
})

test_that("plot() scales signed images by the range of their type", {
  expect_equal(plot_values(zeros(1, 1, 1, "8S"))[1, 1, 1], 128 / 255)
  expect_equal(
    plot_values(zeros(1, 1, 1, "32S"))[1, 1, 1],
    2147483648 / 4294967295
  )
})

test_that("plot() ignores Inf in the float range", {
  img <- image(matrix(c(0, 1, Inf), 1), bitdepth = "64F")

  expect_equal(plot_values(img)[1, , 1], c(0, 1, 1))
})

test_that("plot() draws a GPU image", {
  img <- zeros(2, 2, 3, "8U")
  toGPU(img)

  expect_equal(dim(plot_values(img)), c(2, 2, 3))
  expect_true(onGPU(img))
})

test_that("plot() rejects bad 'xlim' and 'ylim' values", {
  img <- zeros(4, 4, 1, "8U")

  expect_error(plot_values(img, xlim = c(-3, 0)), "overlap the columns")
  expect_error(plot_values(img, xlim = c(TRUE, TRUE)), "'xlim' must be")
  expect_error(plot_values(img, ylim = c(TRUE, TRUE)), "'ylim' must be")
  expect_error(plot_values(img, ylim = c(NA, 1)), "'ylim' must be")
  expect_error(plot_values(img, ylim = c(1, 2, 3)), "'ylim' must be")
  expect_error(plot_values(img, ylim = c(5, 9)), "overlap the rows")
})

test_that("plot() draws a constant integer image without an error", {
  img <- zeros(1, 3, 1, "16S")
  pset(img, 1:3, c(1, 1, 1), matrix(-5, nrow = 1, ncol = 3))

  expect_equal(plot_values(img)[1, , 1], rep((-5 + 32768) / 65535, 3))
})

test_that("plot() scales a float image by the range of its pixels", {
  img <- zeros(1, 3, 1, "32F")
  pset(img, 1:3, c(1, 1, 1), matrix(c(-1, 0, 3), nrow = 1))

  expect_equal(plot_values(img)[1, , 1], c(0, 0.25, 1))
})

test_that("plot() draws a constant float image in black", {
  img <- zeros(1, 3, 1, "32F")
  pset(img, 1:3, c(1, 1, 1), matrix(7, nrow = 1, ncol = 3))

  expect_equal(plot_values(img)[1, , 1], c(0, 0, 0))
})

test_that("plot() draws a NaN pixel in black and ignores it in the range", {
  img <- zeros(1, 3, 1, "32F")
  pset(img, 1:3, c(1, 1, 1), matrix(c(NaN, 0, 4), nrow = 1))

  expect_equal(plot_values(img)[1, , 1], c(0, 0, 1))
})

test_that("plot() clips the pixels outside a manual range", {
  img <- zeros(1, 3, 1, "8U")
  pset(img, 1:3, c(1, 1, 1), matrix(c(10, 100, 250), nrow = 1))

  expect_equal(
    plot_values(img, range = c(50, 200))[1, , 1],
    c(0, 50 / 150, 1)
  )
})

test_that("plot() reports the range of an integer image", {
  withr::local_pdf(withr::local_tempfile(fileext = ".pdf"))

  expect_message(plot(zeros(1, 3, 1, "16U")), "Plot range: 0 to 65535.")
})

test_that("plot() reports the range of a float image", {
  withr::local_pdf(withr::local_tempfile(fileext = ".pdf"))
  img <- zeros(1, 3, 1, "32F")
  pset(img, 1:3, c(1, 1, 1), matrix(c(-1, 0, 3), nrow = 1))

  expect_message(plot(img), "Plot range: -1 to 3.")
})

test_that("plot() says when a float image has no variation", {
  withr::local_pdf(withr::local_tempfile(fileext = ".pdf"))
  img <- zeros(1, 3, 1, "32F")
  pset(img, 1:3, c(1, 1, 1), matrix(7, nrow = 1, ncol = 3))

  expect_message(plot(img), "no variation")
})

test_that("plot() prints no message for a manual range", {
  withr::local_pdf(withr::local_tempfile(fileext = ".pdf"))

  expect_no_message(plot(zeros(1, 3, 1, "8U"), range = c(0, 100)))
})

test_that("plot() names 'range' when it rejects it", {
  img <- zeros(2, 2, 1, "8U")

  expect_snapshot(plot(img, range = "x"), error = TRUE)
  expect_snapshot(plot(img, range = c(1, 2, 3)), error = TRUE)
  expect_snapshot(plot(img, range = c(5, 1)), error = TRUE)
  expect_snapshot(plot(img, range = c(1, 1)), error = TRUE)
  expect_snapshot(plot(img, range = c(NA, 1)), error = TRUE)
})

test_that("readMulti() reports a file that is not an image", {
  file <- withr::local_tempfile(lines = "not an image")

  expect_snapshot(readMulti(file), error = TRUE)
})

test_that("zeros() rejects a factor for 'bitdepth'", {
  expect_error(
    zeros(2, 2, bitdepth = factor("8U")),
    "'bitdepth' must be one of"
  )
})

test_that("image() rejects a factor for 'bitdepth'", {
  expect_error(
    image(matrix(1, 2, 2), bitdepth = factor("8U")),
    "'bitdepth' must be NULL or one of"
  )
})

test_that("image() expands ~ in a file path", {
  file <- "~/no-such-rvision-file.png"

  expect_error(image(file), path.expand(file), fixed = TRUE)
})

test_that("image() and readMulti() reject a file of unsupported depth", {
  # A 1 x 1 unsigned 32-bit TIFF: OpenCV reads it, and cannot write it
  file <- withr::local_tempfile(fileext = ".tiff")
  con <- file(file, "wb")
  int <- function(x, size = 2L) writeBin(as.integer(x), con, size, "little")
  writeBin(charToRaw("II"), con)
  int(42)
  int(12, 4L) # offset of the tag table
  int(0, 4L) # the pixel
  # width, height, bits, compression, photometric, offset, channels, rows,
  # bytes, sample format
  tags <- c(256, 257, 258, 259, 262, 273, 277, 278, 279, 339)
  values <- c(1, 1, 32, 1, 1, 8, 1, 1, 4, 1)
  int(length(tags))
  for (i in seq_along(tags)) {
    int(c(tags[i], 4)) # type 4: 32-bit value
    int(c(1, values[i]), 4L)
  }
  int(0, 4L)
  close(con)

  expect_error(image(file), "'...' must be a file with depth", fixed = TRUE)
  expect_error(readMulti(file), "'x' must be a file with depth", fixed = TRUE)
})

test_that("readMulti() keeps all four channels of each page", {
  file <- withr::local_tempfile(fileext = ".tif")
  page <- zeros(2, 3, 4, "8U")
  pset(
    page,
    c(1, 3),
    c(1, 2),
    matrix(c(10, 20, 30, 40, 50, 60, 70, 80), nrow = 4)
  )
  writeMulti(file, list(page, page))
  pages <- readMulti(file)

  expect_length(pages, 2)
  expect_equal(nchan(pages[[1]]), 4)
  expect_equal(as.array(pages[[1]]), as.array(page))
  expect_equal(as.array(pages[[2]]), as.array(page))
  expect_equal(as.array(pages[[1]]), as.array(image(file)))
})

test_that("pset() rounds and saturates values to the bit depth", {
  img <- zeros(2, 2, 1, "8U")
  x <- c(1, 2, 1)
  y <- c(1, 2, 2)
  pset(img, x, y, matrix(c(300, -5, 1.7), nrow = 1))

  expect_equal(as.numeric(pget(img, x, y)), c(255, 0, 2))
})

test_that("pset() rounds and saturates values for 3-channel and 16U images", {
  bgr <- zeros(2, 2, 3, "8U")
  pset(bgr, 1, 1, matrix(c(300, -5, 1.7), nrow = 3))
  expect_equal(as.numeric(pget(bgr, 1, 1)), c(255, 0, 2))

  gray16 <- zeros(2, 2, 1, "16U")
  pset(gray16, c(1, 2), c(1, 2), matrix(c(70000, -5), nrow = 1))
  expect_equal(as.numeric(pget(gray16, c(1, 2), c(1, 2))), c(65535, 0))
})

test_that("pset() scales R colors for every depth and keeps raw matrices", {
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
    img <- zeros(1, 3, 4, depth)
    pset(
      img,
      1:3,
      rep(1, 3),
      c("#00000000", "#80808080", "white"),
      scale = TRUE
    )
    expected <- rep(
      c(0, 128 / 255 * maxima[[depth]], maxima[[depth]]),
      each = 4
    )
    if (!(depth %in% c("32F", "64F"))) {
      expected <- round(expected)
    }
    expect_equal(
      as.numeric(pget(img, 1:3, rep(1, 3))),
      expected,
      tolerance = if (depth == "32F") 1e-6 else 0,
      info = depth
    )

    pset(img, 1, 1, "white", scale = FALSE)
    raw_white <- if (depth %in% c("8S")) 127 else 255
    expect_equal(as.numeric(pget(img, 1, 1)), rep(raw_white, 4), info = depth)
    pset(img, 1, 1, "white")
    expect_equal(
      as.numeric(pget(img, 1, 1)),
      rep(maxima[[depth]], 4),
      info = depth
    )

    values <- matrix(rep(c(0, 1, 12), each = 4), 4)
    expect_no_warning(pset(img, 1:3, rep(1, 3), values, scale = TRUE))
    expect_equal(as.numeric(pget(img, 1:3, rep(1, 3))), as.numeric(values))
  }

  img <- zeros(1, 1, 1, "32F")
  expect_no_warning(pset(img, 1, 1, matrix(TRUE), scale = TRUE))
  expect_equal(as.numeric(pget(img, 1, 1)), 1)
  img[] <- 255
  expect_equal(as.numeric(pget(img, 1, 1)), 255)
})

test_that("pset() reports color loss without changing the channel rule", {
  one <- zeros(1, 1, 1)
  two <- zeros(1, 1, 2)
  expect_snapshot(pset(one, 1, 1, "red"))
  expect_snapshot(pset(two, 1, 1, "red", scale = TRUE))
  expect_equal(as.numeric(pget(one, 1, 1)), 0)
  expect_equal(as.numeric(pget(two, 1, 1)), c(0, 0))
  expect_no_warning(pset(one, 1, 1, "white"))
  expect_no_warning(pset(two, 1, 1, "blue"))
  expect_equal(as.numeric(pget(two, 1, 1)), c(255, 0))

  expect_snapshot(error = TRUE, pset(one, 1, 1, "white", scale = NA))
  expect_snapshot(error = TRUE, pset(one, 1, 1, matrix(1), scale = NA))
})

test_that("border() scales color and alpha for every target and device", {
  for (depth in c("16U", "32F")) {
    maximum <- if (depth == "16U") 65535 else 1
    for (gpu in c(FALSE, TRUE)) {
      for (mode in c("new", "self", "image")) {
        img <- on_device(zeros(2, 3, 4, depth), gpu)
        target <- if (mode == "image") {
          on_device(zeros(4, 5, 4, depth), gpu)
        } else {
          mode
        }
        out <- border(
          img,
          1,
          border_color = "#FFFFFF80",
          target = target,
          scale = TRUE
        )
        out <- if (mode == "self") {
          img
        } else if (mode == "image") {
          target
        } else {
          out
        }
        expect_identical(onGPU(out), gpu)
        arr <- device_array(out)
        expect_equal(
          as.numeric(arr[1, 1, ]),
          c(rep(maximum, 3), 128 / 255 * maximum),
          tolerance = if (depth == "32F") 1e-6 else 0
        )
        expect_equal(as.numeric(arr[2, 2, ]), rep(0, 4))
      }
    }
  }

  one <- zeros(2, 3, 1)
  two <- zeros(2, 3, 2)
  expect_no_warning(border(one, 1))
  expect_snapshot(invisible(border(one, 1, border_color = "red")))
  expect_snapshot(invisible(border(two, 1, border_color = "red")))
  expect_no_warning(border(two, 1, border_color = "green"))
})

test_that("pset() writes the same pixels as the equivalent color matrix", {
  x <- c(1, 2, 3, 1)
  y <- c(1, 2, 3, 2)

  same_pixels <- function(color, nchan = 3) {
    reference <- col2bgr(rep_len(color, length(x)), alpha = nchan == 4)
    img <- zeros(3, 3, nchan, "8U")
    img_ref <- zeros(3, 3, nchan, "8U")
    pset(img, x, y, color)
    pset(img_ref, x, y, reference)
    expect_equal(pget(img, x, y), pget(img_ref, x, y))
  }

  same_pixels("red")
  same_pixels("#FF8000")
  same_pixels(1:4)
  same_pixels(factor(c("red", "blue", "red", "green")))
  same_pixels(NA)
  same_pixels(c(a = "red", b = "blue", c = "green", d = "black"))
  same_pixels(c("red", "blue", "red", "blue"))

  same_pixels("#FF800080", 4)
  same_pixels(NA, 4)
  same_pixels(c("#FF000080", "#0000FF40", "#FF000080", "#0000FF40"), 4)
})

test_that("pget() names its rows by channel and rejects non-numeric input", {
  rows <- list("I", c("I1", "I2"), c("B", "G", "R"), c("B", "G", "R", "A"))
  for (n in 1:4) {
    expect_identical(rownames(pget(zeros(2, 2, n), 1, 1)), rows[[n]])
  }

  img <- zeros(2, 2)
  for (bad in list("1", TRUE, factor(1), NULL)) {
    expect_error(pget(img, bad, 1), "'x' and 'y' must be numeric")
    expect_error(pget(img, 1, bad), "'x' and 'y' must be numeric")
  }
})

test_that("pset() rejects non-numeric coordinates and NA in an integer image", {
  img <- zeros(2, 2, 1, "8U")
  for (bad in list("1", TRUE, factor(1), NULL)) {
    expect_error(pset(img, bad, 1, "white"), "'x' and 'y' must be numeric")
    expect_error(pset(img, 1, bad, "white"), "'x' and 'y' must be numeric")
  }

  for (na in list(NA, NA_real_, NaN)) {
    expect_error(pset(img, 1, 1, matrix(na)), "'color' must not contain NA")
  }
  expect_identical(as.matrix(img), matrix(0, 2, 2))

  float <- zeros(1, 1, 1, "32F")
  pset(float, 1, 1, matrix(NA))
  expect_true(is.nan(as.matrix(float)))
})

test_that("pset() rejects a color matrix of the wrong shape", {
  img <- zeros(2, 2, 3, "8U")

  expect_error(pset(img, 1, 1, matrix(1, 2, 1)), "number of rows of 'color'")
  expect_error(pset(img, 1, 1, matrix(1, 3, 2)), "number of columns of 'color'")
})

test_that("pset() rejects a number of colors that does not divide the points", {
  img <- zeros(1, 4, 3, "8U")

  for (bad in list(c("red", "blue", "green"), character(0), NULL)) {
    expect_error(pset(img, 1:2, c(1, 1), bad), "must divide")
  }
  expect_identical(sum(as.array(img)), 0)

  pset(img, 1:4, rep(1, 4), c("red", "blue"))
  expect_identical(as.array(img)[1, , 3], c(255, 0, 255, 0))
})

test_that("pget() and pset() reject NA and fractional coordinates", {
  img <- zeros(3, 3, 1, "8U")

  expect_snapshot(pget(img, NA, 1), error = TRUE)
  expect_snapshot(pget(img, 1, NA), error = TRUE)
  expect_snapshot(pget(img, 1.5, 1), error = TRUE)
  expect_snapshot(pget(img, 1, 1.5), error = TRUE)
  expect_snapshot(pset(img, NA, 1, "white"), error = TRUE)
  expect_snapshot(pset(img, 1, NA, "white"), error = TRUE)
  expect_snapshot(pset(img, 1.5, 1, "white"), error = TRUE)
  expect_snapshot(pset(img, 1, 1.5, "white"), error = TRUE)
})

test_that("pset() leaves the image unchanged when it rejects coordinates", {
  img <- zeros(3, 3, 1, "8U")

  expect_snapshot(
    pset(img, c(1, 1.5), c(1, 1), matrix(c(200, 100), nrow = 1)),
    error = TRUE
  )
  expect_equal(as.array(img), as.array(zeros(3, 3, 1, "8U")))
})

test_that("pget() and pset() accept whole-valued doubles", {
  img <- zeros(3, 3, 1, "8U")
  x <- c(2, 3)
  y <- c(1, 2)
  pset(img, x, y, matrix(c(200, 100), nrow = 1))

  expect_equal(as.numeric(pget(img, x, y)), c(200, 100))
})

test_that("zeros() and ones() reject NA and negative sizes", {
  expect_snapshot(zeros(NA, 3), error = TRUE)
  expect_snapshot(zeros(3, NA), error = TRUE)
  expect_snapshot(zeros(-1, 3), error = TRUE)
  expect_snapshot(zeros(3, -1), error = TRUE)
  expect_snapshot(ones(NA, 3), error = TRUE)
  expect_snapshot(ones(3, NA), error = TRUE)
  expect_snapshot(ones(-1, 3), error = TRUE)
  expect_snapshot(ones(3, -1), error = TRUE)
})

test_that("zeros() and ones() require single positive whole dimensions", {
  expect_snapshot(error = TRUE, zeros(0, 3))
  expect_snapshot(error = TRUE, zeros(3, 0))
  expect_snapshot(error = TRUE, zeros(1.5, 3))
  expect_snapshot(error = TRUE, zeros(3, 1.5))
  expect_snapshot(error = TRUE, zeros(Inf, 3))
  expect_snapshot(error = TRUE, zeros(.Machine$integer.max + 1, 3))
  expect_snapshot(error = TRUE, zeros(numeric(), 3))
  expect_snapshot(error = TRUE, zeros(c(1, 2), 3))
  expect_snapshot(error = TRUE, zeros("2", 3))
  expect_snapshot(error = TRUE, zeros(1 + 1i, 3))

  expect_snapshot(error = TRUE, ones(0, 3))
  expect_snapshot(error = TRUE, ones(3, 0))
  expect_snapshot(error = TRUE, ones(1.5, 3))
  expect_snapshot(error = TRUE, ones(3, 1.5))
  expect_snapshot(error = TRUE, ones(Inf, 3))
  expect_snapshot(error = TRUE, ones(.Machine$integer.max + 1, 3))
  expect_snapshot(error = TRUE, ones(numeric(), 3))
  expect_snapshot(error = TRUE, ones(c(1, 2), 3))
  expect_snapshot(error = TRUE, ones("2", 3))
  expect_snapshot(error = TRUE, ones(1 + 1i, 3))

  expect_equal(dim(zeros(2, 3, 1)), c(2, 3, 1))
  expect_equal(dim(ones(2, 3, 1)), c(2, 3, 1))
})

test_that("border() rejects NA and negative sizes", {
  img <- zeros(5, 5, 1, "8U")

  expect_snapshot(border(img, NA, 1, 1, 1), error = TRUE)
  expect_snapshot(border(img, 1, NA, 1, 1), error = TRUE)
  expect_snapshot(border(img, 1, 1, NA, 1), error = TRUE)
  expect_snapshot(border(img, 1, 1, 1, NA), error = TRUE)
  expect_snapshot(border(img, -1, 1, 1, 1), error = TRUE)
  expect_snapshot(border(img, 1, -1, 1, 1), error = TRUE)
  expect_snapshot(border(img, 1, 1, -1, 1), error = TRUE)
  expect_snapshot(border(img, 1, 1, 1, -1), error = TRUE)
})

test_that("border() rejects sizes that are not whole numbers", {
  img <- zeros(3, 3, 1, "8U")
  int64 <- structure(0, class = "integer64")

  for (side in list(int64, "1", factor(1), TRUE, NULL, c(1, 2))) {
    expect_error(border(img, side), "finite whole numbers")
    expect_error(border(img, 1, right = side), "finite whole numbers")
  }
})

test_that("border() fills 'reflect', 'reflect_101' and 'wrap' from the image", {
  img <- sample_image()
  a <- as.array(img)
  expected <- list(
    reflect = a[c(2, 1, 1:3, 3, 2), c(2, 1, 1:4, 4, 3), ],
    reflect_101 = a[c(3, 2, 1:3, 2, 1), c(3, 2, 1:4, 3, 2), ],
    wrap = a[c(2, 3, 1:3, 1, 2), c(3, 4, 1:4, 1, 2), ]
  )
  for (type in names(expected)) {
    expect_equal(
      as.array(border(img, 2, border_type = type)),
      expected[[type]],
      info = type
    )
  }
})

test_that("subImage() rejects NA coordinates and NA or negative sizes", {
  img <- zeros(5, 5, 1, "8U")

  expect_snapshot(subImage(img, NA, 1, 2, 2), error = TRUE)
  expect_snapshot(subImage(img, 1, NA, 2, 2), error = TRUE)
  expect_snapshot(subImage(img, 1, 1, NA, 2), error = TRUE)
  expect_snapshot(subImage(img, 1, 1, 2, NA), error = TRUE)
  expect_snapshot(subImage(img, 1, 1, -1, 2), error = TRUE)
  expect_snapshot(subImage(img, 1, 1, 2, -1), error = TRUE)
})

test_that("subImage() rejects coordinates that are not finite whole numbers", {
  img <- zeros(5, 5, 1, "8U")
  target <- zeros(2, 2, 1, "8U")

  expect_snapshot(error = TRUE, subImage(img, 1.9, 1, 2, 2))
  expect_snapshot(error = TRUE, subImage(img, 1, 1.9, 2, 2))
  expect_snapshot(error = TRUE, subImage(img, Inf, 1, 2, 2))
  expect_snapshot(error = TRUE, subImage(img, 1.9, 1, target = target))
})

test_that("border() requires whole sides and representable dimensions", {
  img <- zeros(3, 3, 1, "8U")

  expect_equal(dim(border(img, 0)), dim(img))
  expect_snapshot(error = TRUE, border(img, 1.5))
  expect_snapshot(error = TRUE, border(img, Inf))
  expect_snapshot(error = TRUE, border(img, .Machine$integer.max + 1))
  expect_snapshot(error = TRUE, border(img, .Machine$integer.max, 0, 0, 0))
})

test_that("insertChannel() names 'insert' when its dimensions differ from 'image'", {
  img <- zeros(3, 4, 3, "8U")

  expect_snapshot(error = TRUE, insertChannel(img, 1, zeros(2, 2, 1, "8U")))
  expect_snapshot(error = TRUE, insertChannel(img, 1, zeros(3, 5, 1, "8U")))
})

test_that("pget() and pset() accept zero-length coordinates without a warning", {
  img <- zeros(3, 4, 3, "8U")

  expect_silent(out <- pget(img, integer(0), integer(0)))
  expect_equal(dim(out), c(3L, 0L))
  expect_silent(pset(img, integer(0), integer(0), "red"))
  expect_equal(sum(as.array(img)), 0)
})

test_that("zeros() and ones() name 'nchan' and 'bitdepth' when they are not valid", {
  expect_snapshot(error = TRUE, zeros(2, 2, 5))
  expect_snapshot(error = TRUE, zeros(2, 2, c(1, 3)))
  expect_snapshot(error = TRUE, zeros(2, 2, 3, "8u"))
  expect_snapshot(error = TRUE, ones(2, 2, 0))
  expect_snapshot(error = TRUE, ones(2, 2, 3, c("8U", "16U")))
})

test_that("subImage() names its arguments when one is not a single value", {
  img <- zeros(3, 4, 1, "8U")

  expect_snapshot(error = TRUE, subImage(img, c(1, 2), 1, 2, 2))
  expect_snapshot(error = TRUE, subImage(img, 1, c(1, 2), 2, 2))
  expect_snapshot(error = TRUE, subImage(img, 1, 1, c(1, 2), 2))
  expect_snapshot(error = TRUE, subImage(img, 1, 1, 2, c(1, 2)))
  expect_snapshot(error = TRUE, subImage(img, numeric(0), 1, 2, 2))
})

test_that("subImage() requires positive whole dimensions", {
  img <- zeros(3, 3, 1, "8U")
  source <- ones(3, 3, 1, "8U")
  target <- zeros(2, 2, 1, "8U")

  expect_snapshot(error = TRUE, subImage(img, 1, 1, 0, 2))
  expect_snapshot(error = TRUE, subImage(img, 1, 1, 2, 0))
  expect_snapshot(error = TRUE, subImage(img, 1, 1, 1.5, 2))
  expect_snapshot(error = TRUE, subImage(img, 1, 1, 2, Inf))
  expect_snapshot(
    error = TRUE,
    subImage(img, 1, 1, .Machine$integer.max + 1, 2)
  )

  subImage(source, 1, 1, target = target)
  expect_equal(as.array(target), array(1L, c(2, 2, 1)))
})

test_that("functions that take an Image name 'x' in their error", {
  expect_snapshot(plot(`_emptyImage`()), error = TRUE)
  expect_snapshot(write.Image(1, "x.png"), error = TRUE)
  expect_snapshot(bitdepth(1), error = TRUE)
  expect_snapshot(cloneImage(1), error = TRUE)
  expect_snapshot(splitChannels(1), error = TRUE)
  expect_snapshot(
    {
      empty <- `_emptyImage`()
      empty[1, 1] <- 1
    },
    error = TRUE
  )
})

test_that("functions that take an Image name 'image' in their error", {
  expect_snapshot(extractChannel(1, 1), error = TRUE)
  expect_snapshot(insertChannel(1, 1, 1), error = TRUE)
  expect_snapshot(pget(1, 1, 1), error = TRUE)
  expect_snapshot(pset(1, 1, 1, "red"), error = TRUE)
  expect_snapshot(subImage(1, 1, 1, 1, 1), error = TRUE)
  expect_snapshot(randu(1), error = TRUE)
  expect_snapshot(randn(1), error = TRUE)
})

test_that("randu() and randn() reject invalid values", {
  img <- zeros(2, 2, 3)
  expect_snapshot(randu(img, NA_real_, 10), error = TRUE)
  expect_snapshot(randu(img, 0, "a"), error = TRUE)
  expect_snapshot(randu(img, numeric(0), 10), error = TRUE)
  expect_snapshot(randu(img, 10, 10), error = TRUE)
  expect_snapshot(randn(img, Inf, 1), error = TRUE)
  expect_snapshot(randn(img, numeric(0), 1), error = TRUE)
  expect_snapshot(randn(img, 0, -1), error = TRUE)

  randn(img, 5, 0)
  expect_true(all(as.array(img) == 5))
  randu(img, c(1, 2, 3), c(2, 3, 4))
  expect_identical(as.vector(img[1, 1, ]), c(1, 2, 3))
})

test_that("functions with a 'target' argument name it in their error", {
  img <- zeros(2, 2, 1, "8U")
  expect_snapshot(cloneImage(img, target = "bad"), error = TRUE)
  expect_snapshot(mergeChannels(list(img), target = "bad"), error = TRUE)
  expect_snapshot(extractChannel(img, 1, target = "bad"), error = TRUE)
  expect_snapshot(subImage(img, 1, 1, 1, 1, target = "bad"), error = TRUE)
  expect_snapshot(tile(img, target = "bad"), error = TRUE)
  expect_snapshot(border(img, 1, target = "bad"), error = TRUE)
})

test_that("extractChannel() and insertChannel() name 'channel' and 'insert'", {
  img <- zeros(2, 2, 1, "8U")
  expect_snapshot(extractChannel(img, 5), error = TRUE)
  expect_snapshot(insertChannel(img, 5, img), error = TRUE)
  expect_snapshot(insertChannel(img, 1, "bad"), error = TRUE)
  expect_snapshot(extractChannel(img, c(1, 2)), error = TRUE)
  expect_snapshot(extractChannel(img, integer(0)), error = TRUE)
  expect_snapshot(insertChannel(img, c(1, 2), img), error = TRUE)
})

test_that("an empty Image is created on the CPU", {
  expect_identical(onGPU(`_emptyImage`()), FALSE)
})

test_that("writeMulti() rejects images on the GPU", {
  file <- withr::local_tempfile(fileext = ".tif")
  img <- zeros(10, 10, 1, "8U")
  toGPU(img)

  expect_snapshot(writeMulti(file, list(img)), error = TRUE)
})

test_that("readHIS() reads a HIS file", {
  img <- readHIS(system.file("sample_img/sample.his", package = "Rvision"))

  expect_equal(dim(img), c(2, 3, 1))
  expect_equal(sum(as.matrix(img)), 210)
})

test_that("readHIS() starts at the pixel data given by ImageHeaderSize", {
  write_his <- function(header_size) {
    path <- withr::local_tempfile(
      fileext = ".his",
      .local_envir = parent.frame()
    )
    header <- integer(34)
    header[c(1, 2, 6, 9, 10)] <- c(28672L, 68L, header_size, 4L, 4L)
    con <- file(path, "wb")
    writeBin(header, con, size = 2, endian = "little")
    writeBin(integer(header_size / 2), con, size = 2, endian = "little")
    writeBin(1:16, con, size = 2, endian = "little")
    close(con)
    path
  }
  expected <- matrix(1:16, 4, 4, byrow = TRUE)

  expect_equal(as.array(readHIS(write_his(32L)))[,, 1], expected)
  expect_equal(as.array(readHIS(write_his(40L)))[,, 1], expected)
})

test_that("readHIS() reports a file with less pixel data than its header says", {
  path <- withr::local_tempfile(fileext = ".his")
  header <- integer(34)
  header[c(1, 2, 6, 9, 10)] <- c(28672L, 68L, 32L, 4L, 4L)
  con <- file(path, "wb")
  writeBin(header, con, size = 2, endian = "little")
  writeBin(integer(16), con, size = 2, endian = "little")
  writeBin(1:15, con, size = 2, endian = "little")
  close(con)

  expect_snapshot(readHIS(path), error = TRUE)
})

test_that("readHIS() reports a file that does not exist", {
  file <- withr::local_tempfile(fileext = ".his")

  expect_snapshot(readHIS(file), error = TRUE)
})

test_that("Rvision does not mask base merge() and split()", {
  expect_equal(merge(data.frame(a = 1), data.frame(a = 1)), data.frame(a = 1))
  expect_equal(split(1:4, c(1, 1, 2, 2)), list(`1` = 1:2, `2` = 3:4))
})

test_that("splitChannels() returns named single-channel images", {
  img <- zeros(4, 5, 3, "8U")
  channels <- splitChannels(img)

  expect_named(channels, c("B", "G", "R"))
  expect_equal(unname(vapply(channels, nchan, numeric(1))), c(1, 1, 1))
})

test_that("splitChannels() copies each channel in order and keeps the device", {
  names_by_nchan <- list(
    "I",
    c("I1", "I2"),
    c("B", "G", "R"),
    c("B", "G", "R", "A")
  )

  for (gpu in c(FALSE, TRUE)) {
    for (n in 1:4) {
      values <- array(seq_len(6 * n), c(2, 3, n))
      img <- image(values, bitdepth = "8U")
      if (gpu) {
        toGPU(img)
      }

      channels <- splitChannels(img)

      expect_named(channels, names_by_nchan[[n]])
      for (i in seq_len(n)) {
        expect_identical(onGPU(channels[[i]]), gpu)
        if (gpu) {
          fromGPU(channels[[i]])
        }
        expect_equal(as.array(channels[[i]])[,, 1], values[,, i])
        channels[[i]][] <- 0
      }

      if (gpu) {
        fromGPU(img)
      }
      expect_equal(as.array(img), values)
    }
  }
})

test_that("mergeChannels() undoes splitChannels()", {
  img <- zeros(2, 2, 3, "8U")
  pset(img, 1, 1, matrix(c(10, 20, 30), nrow = 3))
  pset(img, 2, 2, matrix(c(40, 50, 60), nrow = 3))

  expect_equal(
    as.array(mergeChannels(splitChannels(img))),
    as.array(img)
  )
})

test_that("mergeChannels() writes multi-channel inputs into 'target'", {
  values <- array(1:24, c(2, 3, 4))

  for (gpu in c(FALSE, TRUE)) {
    first <- image(values[,, 1:2], bitdepth = "8U")
    second <- image(values[,, 3:4], bitdepth = "8U")
    target <- zeros(2, 3, 4)
    if (gpu) {
      toGPU(first)
      toGPU(second)
      toGPU(target)
    }

    expect_invisible(mergeChannels(list(first, second), target))

    expect_identical(onGPU(target), gpu)
    if (gpu) {
      fromGPU(target)
    }
    expect_equal(as.array(target), values)
  }
})

test_that("mergeChannels() rejects images on different devices", {
  cpu <- zeros(2, 2, 1)
  gpu <- zeros(2, 2, 1)
  toGPU(gpu)
  cpu_target <- zeros(2, 2, 2)
  gpu_target <- zeros(2, 2, 2)
  toGPU(gpu_target)

  expect_snapshot(mergeChannels(list(cpu, gpu)), error = TRUE)
  expect_snapshot(mergeChannels(list(gpu, cpu)), error = TRUE)
  expect_snapshot(mergeChannels(list(cpu, cpu), gpu_target), error = TRUE)
  expect_snapshot(mergeChannels(list(gpu, gpu), cpu_target), error = TRUE)
})

test_that("mergeChannels() accepts a plain list of images", {
  img <- zeros(2, 2, 3, "8U")
  pset(img, 1, 1, matrix(c(10, 20, 30), nrow = 3))

  processed <- lapply(splitChannels(img), identity)

  expect_equal(as.array(mergeChannels(processed)), as.array(img))
})

test_that("mergeChannels() follows the order of the list", {
  img <- zeros(2, 2, 3, "8U")
  pset(img, 1, 1, matrix(c(10, 20, 30), nrow = 3))

  swapped <- mergeChannels(splitChannels(img)[c(3, 2, 1)])

  expect_equal(as.numeric(pget(swapped, 1, 1)), c(30, 20, 10))
})

test_that("mergeChannels() keeps the images on the GPU", {
  img <- on_device(sample_image(), TRUE)

  merged <- mergeChannels(splitChannels(img))

  expect_identical(onGPU(merged), TRUE)
  expect_equal(device_array(merged), as.array(sample_image()))
})

test_that("subImage(), border(), tile() and extractChannel() keep a GPU image on the GPU", {
  calls <- list(
    subImage = function(x) subImage(x, 2, 1, 3, 2),
    border = function(x) border(x, 1, 2, 1, 2),
    tile = function(x) tile(x, 2, 3),
    extractChannel = function(x) extractChannel(x, 2)
  )

  for (n in names(calls)) {
    cpu <- calls[[n]](sample_image())
    gpu <- calls[[n]](on_device(sample_image(), TRUE))

    expect_identical(onGPU(cpu), FALSE, info = n)
    expect_identical(onGPU(gpu), TRUE, info = n)
    expect_equal(device_array(gpu), as.array(cpu), info = n)
  }
})

test_that("as.matrix() keeps the full precision of 64F and 32S images", {
  img64 <- zeros(1, 1, 1, "64F")
  pset(img64, 1, 1, matrix(0.1))
  expect_identical(as.numeric(as.matrix(img64)), 0.1)

  img32 <- zeros(1, 1, 1, "32S")
  pset(img32, 1, 1, matrix(16777217))
  expect_identical(as.numeric(as.matrix(img32)), 16777217)
})

oracle_value <- function(depth, v) {
  switch(
    depth,
    "8U" = v,
    "8S" = v - 100,
    "16U" = v * 300,
    "16S" = v * 300 - 30000,
    "32S" = v * 1e7 - 1e9,
    "32F" = v / 4 - 20,
    "64F" = v / 10 - 7
  )
}

for (depth in c("8U", "8S", "16U", "16S", "32S", "32F", "64F")) {
  for (nch in 1:4) {
    test_that(
      paste(
        "as.array() returns the pixels written with pset():",
        depth,
        nch,
        "channel(s)"
      ),
      {
        nr <- 5
        nc <- 7
        grid <- expand.grid(y = seq_len(nr), x = seq_len(nc))
        expected <- array(0, dim = c(nr, nc, nch))
        color <- matrix(0, nrow = nch, ncol = nrow(grid))
        for (k in seq_len(nch)) {
          values <- oracle_value(
            depth,
            (grid$y * 7 + grid$x * 3 + k * 11) %% 200
          )
          expected[cbind(grid$y, grid$x, k)] <- values
          color[k, ] <- values
        }
        img <- zeros(nr, nc, nch, depth)
        pset(img, grid$x, grid$y, color)

        expect_identical(as.array(img), expected)
      }
    )
  }
}

test_that("as.matrix() gives a matrix for 1 channel and rejects more", {
  img <- zeros(5, 7, 1, "8U")
  pset(img, c(1, 7), c(1, 5), matrix(c(10, 40), nrow = 1))

  expect_identical(as.matrix(img), as.array(img)[,, 1])
  expect_identical(dim(as.matrix(zeros(1, 7, 1))), c(1L, 7L))
  expect_error(as.matrix(zeros(2, 2, 3)), "'x' must have 1 channel")
})

test_that("[<- sets a pixel counted down the columns for x[5]", {
  img <- zeros(3, 4, 1, "8U")
  img[5] <- 1

  expected <- matrix(0, 3, 4)
  expected[2, 2] <- 1
  expect_equal(as.array(img)[,, 1], expected)
})

test_that("[<- sets a single pixel for x[2]", {
  img <- zeros(3, 4, 1, "8U")
  img[2] <- 1

  expected <- matrix(0, 3, 4)
  expected[2, 1] <- 1
  expect_equal(as.array(img)[,, 1], expected)
})

test_that("[<- accepts a logical single index", {
  img <- zeros(3, 4, 1, "8U")
  img[c(TRUE, FALSE)] <- 1

  expected <- matrix(0, 3, 4)
  expected[cbind(c(1, 3, 2, 1, 3, 2), c(1, 1, 2, 3, 3, 4))] <- 1
  expect_equal(as.array(img)[,, 1], expected)
})

test_that("[<- keeps the two-index and empty forms working", {
  img <- zeros(3, 4, 1, "8U")
  img[1, 2] <- 1
  expected <- matrix(0, 3, 4)
  expected[1, 2] <- 1
  expect_equal(as.array(img)[,, 1], expected)

  img <- zeros(3, 4, 1, "8U")
  img[2, ] <- 1
  expected <- matrix(0, 3, 4)
  expected[2, ] <- 1
  expect_equal(as.array(img)[,, 1], expected)

  img <- zeros(3, 4, 1, "8U")
  img[, 2] <- 1
  expected <- matrix(0, 3, 4)
  expected[, 2] <- 1
  expect_equal(as.array(img)[,, 1], expected)

  img <- zeros(3, 4, 1, "8U")
  img[] <- 1
  expect_equal(as.array(img)[,, 1], matrix(1, 3, 4))
})

test_that("write.Image() and writeMulti() refuse to overwrite a file", {
  img <- zeros(2, 2, 1, "8U")
  png <- withr::local_tempfile(fileext = ".png", lines = "existing")
  tif <- withr::local_tempfile(fileext = ".tif", lines = "existing")

  expect_snapshot(write.Image(img, png), error = TRUE)
  expect_snapshot(writeMulti(tif, list(img)), error = TRUE)
})

test_that("write.Image() keeps links and permissions, and warns on lost alpha", {
  skip_on_os("windows")
  img <- zeros(4, 4, 4)
  target <- withr::local_tempfile(fileext = ".png", lines = "existing")
  link <- withr::local_tempfile(fileext = ".png")
  jpg <- withr::local_tempfile(fileext = ".jpg")
  Sys.chmod(target, "600", use_umask = FALSE)
  file.symlink(target, link)

  suppressMessages(write.Image(img, link, overwrite = TRUE))
  expect_true(nzchar(Sys.readlink(link)))
  expect_identical(dim(image(target)), c(4L, 4L, 4L))
  expect_identical(as.character(file.mode(target)), "600")

  expect_warning(suppressMessages(write.Image(img, jpg)), "4th channel")
  expect_snapshot(write.Image(img, jpg, overwrite = NA), error = TRUE)
  expect_snapshot(write.Image(img, jpg, overwrite = 1), error = TRUE)

  # Called directly: not every OpenCV build can write all of these formats
  for (f in c("a.jpg", "a.JPEG", "a.jpe", "a.sr", "a.ras", "a.gif")) {
    expect_warning(warnChannelLoss(f, 4), "4th channel")
    expect_no_warning(warnChannelLoss(f, 3))
  }
  for (f in c("a.png", "a.tif", "a.webp")) {
    expect_no_warning(warnChannelLoss(f, 4))
  }
})

test_that("write.Image() and writeMulti() warn when the depth is lost", {
  img <- zeros(4, 4, 3, "64F")
  img16 <- zeros(4, 4, 3, "16U")
  png <- withr::local_tempfile(fileext = ".PNG")
  hdr <- withr::local_tempfile(fileext = ".hdr")
  tif <- withr::local_tempfile(fileext = ".tif")
  multi <- withr::local_tempfile(fileext = ".png")
  pic <- withr::local_tempfile(fileext = ".pic")
  pfm <- withr::local_tempfile(fileext = ".pfm")

  for (f in c(hdr, pic)) {
    for (depth in c("8U", "32F")) {
      expect_warning(
        suppressMessages(
          write.Image(zeros(4, 4, 3, depth), f, overwrite = TRUE)
        ),
        "cannot hold"
      )
    }
  }
  unlink(hdr)

  expect_snapshot(write.Image(img, png))
  expect_snapshot(write.Image(img, hdr))
  expect_snapshot(writeMulti(multi, list(img16, img16)))
  expect_no_warning(suppressMessages({
    write.Image(img, tif)
    write.Image(zeros(4, 4, 3, "32F"), pfm)
    writeMulti(multi, list(img16), overwrite = TRUE)
    writeMulti(tif, list(img, img), overwrite = TRUE)
  }))
})

test_that("warnDepthLoss() knows the depths that each format keeps", {
  # Called directly: not every OpenCV build can write all of these formats
  silent <- c(
    a.tiff = "64F",
    a.TIF = "64F",
    a.pgm = "16U",
    a.ppm = "16U",
    a.pnm = "16U",
    a.jp2 = "16U",
    a.jxl = "32F",
    a.exr = "32F",
    a.jpg = "8U"
  )
  for (f in names(silent)) {
    expect_no_warning(warnDepthLoss(f, silent[[f]]))
  }

  lost <- c(a.jxl = "32S", a.pfm = "64F", a.exr = "8U", a.jpg = "16U")
  for (f in names(lost)) {
    expect_warning(warnDepthLoss(f, lost[[f]]), "cannot hold")
  }
})

test_that("write.Image() and writeMulti() write .pam files that can be read back", {
  f <- withr::local_tempfile(fileext = ".pam")
  for (depth in c("8U", "16U")) {
    for (n in c(1, 3, 4)) {
      img <- zeros(3, 4, n, depth)
      pset(
        img,
        rep(1:4, each = 3),
        rep(1:3, 4),
        matrix(as.numeric(seq_len(12 * n)), nrow = n)
      )
      expect_no_warning(suppressMessages(write.Image(img, f, overwrite = TRUE)))
      expect_identical(as.array(image(f)), as.array(img))
      expect_no_warning(suppressMessages(writeMulti(
        f,
        list(img),
        overwrite = TRUE
      )))
      expect_identical(as.array(image(f)), as.array(img))
    }
  }
})

test_that("write.Image() writes a GPU image and leaves it on the GPU", {
  file <- withr::local_tempfile(fileext = ".png")
  img <- zeros(2, 3, 3, "8U")
  pset(img, 2, 1, matrix(c(10, 20, 30)))
  pixels <- as.array(img)
  toGPU(img)

  write.Image(img, file)

  expect_true(onGPU(img))
  expect_identical(as.array(image(file)), pixels)
})

test_that("write.Image() keeps the old file when writing fails", {
  dir <- withr::local_tempdir()
  file <- file.path(dir, "a.jpg")
  writeLines("old", file)

  # More rows than the JPEG format holds
  expect_error(
    write.Image(zeros(70000, 1), file, overwrite = TRUE),
    "could not be saved"
  )
  expect_identical(readLines(file), "old")
  expect_identical(list.files(dir), "a.jpg")
})

test_that("write.Image() and writeMulti() say why a file was not saved", {
  img <- zeros(4, 4, 3, "8U")
  no_folder <- file.path(withr::local_tempfile(), "a.png")
  bad_ext <- withr::local_tempfile(fileext = ".xyz")
  expect_snapshot(write.Image(img, no_folder), error = TRUE)
  expect_snapshot(writeMulti(no_folder, list(img)), error = TRUE)
  expect_snapshot(write.Image(img, bad_ext), error = TRUE)
  expect_snapshot(writeMulti(bad_ext, list(img)), error = TRUE)
})

test_that("readMulti() and writeMulti() name the argument they reject", {
  missing_file <- withr::local_tempfile(fileext = ".tif")
  new_file <- withr::local_tempfile(fileext = ".tif")

  expect_snapshot(readMulti(missing_file), error = TRUE)
  expect_snapshot(writeMulti(new_file, list(1)), error = TRUE)
})

test_that("mergeChannels() names 'x' when it rejects its input", {
  gray <- zeros(4, 5, 1, "8U")

  expect_snapshot(mergeChannels(1), error = TRUE)
  expect_snapshot(mergeChannels(list(gray, 1)), error = TRUE)
  expect_snapshot(
    mergeChannels(list(gray, zeros(3, 5, 1, "8U"))),
    error = TRUE
  )
  expect_snapshot(mergeChannels(rep(list(gray), 5)), error = TRUE)
  expect_snapshot(
    mergeChannels(list(gray, zeros(4, 5, 1, "16U"))),
    error = TRUE
  )
  expect_snapshot(
    mergeChannels(list(zeros(4, 5, 3, "8U"), zeros(4, 5, 3, "8U"))),
    error = TRUE
  )
})

test_that("pget() and pset() reject coordinates outside the image", {
  img <- zeros(3, 3, 1, "8U")

  expect_snapshot(pget(img, 4, 1), error = TRUE)
  expect_snapshot(pget(img, 1, 0), error = TRUE)
  expect_snapshot(pset(img, 4, 1, "white"), error = TRUE)
  expect_snapshot(pset(img, 1, 0, "white"), error = TRUE)
})

test_that("[<- rejects an NA or a matrix with several columns as the single index", {
  img <- zeros(3, 4, 1, "8U")

  expect_snapshot(img[NA_integer_] <- 1, error = TRUE)
  expect_snapshot(img[cbind(1, 2)] <- 1, error = TRUE)
})

test_that("[<- accepts a logical matrix or a one-column matrix as the single index", {
  img <- zeros(3, 4, 1, "8U")
  img[matrix(c(TRUE, rep(FALSE, 11)), 3, 4)] <- 1
  expect_equal(sum(as.array(img)), 1)

  img <- zeros(3, 4, 1, "8U")
  img[matrix(c(2, 5))] <- 1
  expect_equal(sum(as.array(img)), 2)
})

test_that("[<- rejects indices outside the image", {
  img <- zeros(3, 4, 1, "8U")

  expect_snapshot(img[13] <- 1, error = TRUE)
  expect_snapshot(img[0] <- 1, error = TRUE)
  expect_snapshot(img[4, 1] <- 1, error = TRUE)
  expect_snapshot(img[1, 5] <- 1, error = TRUE)
})

test_that("border() rejects an unknown border type", {
  img <- zeros(5, 5, 1, "8U")

  expect_snapshot(border(img, 1, 1, 1, 1, border_type = "nope"), error = TRUE)
  expect_snapshot(
    border(img, 1, 1, 1, 1, border_type = "transparent"),
    error = TRUE
  )
})

test_that("border() rejects a border_color that is not a single color", {
  img <- zeros(5, 5, 3, "8U")

  expect_snapshot(border(img, 1, border_color = c("red", "blue")), error = TRUE)
  expect_snapshot(border(img, 1, border_color = character(0)), error = TRUE)
})

test_that("subImage() rejects a region outside the image", {
  img <- zeros(5, 5, 1, "8U")

  expect_snapshot(subImage(img, 4, 1, 3, 2), error = TRUE)
  expect_snapshot(subImage(img, 1, 4, 2, 3), error = TRUE)
  expect_snapshot(subImage(img, 0, 1, 2, 2), error = TRUE)
})

test_that("pget() reads back what pset() wrote for every depth and channel count", {
  for (depth in c("8U", "8S", "16U", "16S", "32S", "32F", "64F")) {
    for (nchan in 1:4) {
      img <- zeros(3, 4, nchan, depth)
      color <- matrix(seq_len(2 * nchan) * 10, nrow = nchan)
      pset(img, c(1, 4), c(1, 3), color)

      expect_equal(
        pget(img, c(1, 4), c(1, 3)),
        color,
        ignore_attr = TRUE,
        info = paste(depth, nchan)
      )
    }
  }
})

test_that("pset() keeps negative and fractional values where the depth allows", {
  values <- c(
    "8S" = -5,
    "16S" = -300,
    "32S" = -70000,
    "32F" = -1.5,
    "64F" = 2.25
  )

  for (depth in names(values)) {
    img <- zeros(2, 2, 1, depth)
    pset(img, 1, 1, matrix(values[[depth]], nrow = 1))

    expect_equal(as.numeric(pget(img, 1, 1)), values[[depth]], info = depth)
  }
})

test_that("pset() puts pixel (x, y) at row y and column x of the R array", {
  img <- zeros(3, 4, 2, "16U")
  pset(img, c(2, 4), c(3, 1), matrix(c(7, 8, 9, 10), nrow = 2))

  arr <- as.array(img)
  expect_equal(arr[3, 2, ], c(7, 8))
  expect_equal(arr[1, 4, ], c(9, 10))
  expect_equal(sum(arr), 34)
})

test_that("extractChannel() gives the same channel on every device pair", {
  expected <- as.array(sample_image())[,, 2]

  for (src_gpu in c(FALSE, TRUE)) {
    for (dst_gpu in c(FALSE, TRUE)) {
      src <- on_device(sample_image(), src_gpu)
      dst <- on_device(zeros(3, 4, 1, "8U"), dst_gpu)
      extractChannel(src, 2, target = dst)

      expect_equal(
        device_array(dst)[,, 1],
        expected,
        info = paste("src GPU:", src_gpu, "dst GPU:", dst_gpu)
      )
    }
  }
})

test_that("insertChannel() writes the same channel on every device pair", {
  expected <- as.array(sample_image())
  expected[,, 2] <- 100

  for (img_gpu in c(FALSE, TRUE)) {
    for (ins_gpu in c(FALSE, TRUE)) {
      img <- on_device(sample_image(), img_gpu)
      ins <- zeros(3, 4, 1, "8U")
      pset(ins, rep(1:4, each = 3), rep(1:3, 4), matrix(rep(100, 12), nrow = 1))
      ins <- on_device(ins, ins_gpu)
      insertChannel(img, 2, ins)

      expect_equal(
        device_array(img),
        expected,
        info = paste("image GPU:", img_gpu, "insert GPU:", ins_gpu)
      )
    }
  }
})

test_that("changeBitDepth() keeps the values on every device pair", {
  expected <- as.array(sample_image())

  for (src_gpu in c(FALSE, TRUE)) {
    for (dst_gpu in c(FALSE, TRUE)) {
      src <- on_device(sample_image(), src_gpu)
      dst <- on_device(zeros(3, 4, 3, "16U"), dst_gpu)
      changeBitDepth(src, "16U", target = dst)

      expect_equal(
        device_array(dst),
        expected,
        info = paste("src GPU:", src_gpu, "dst GPU:", dst_gpu)
      )
    }
  }
})

test_that("changeColorSpace() gives the CPU result on every device pair", {
  expected <- as.array(changeColorSpace(sample_image(), "BGR", "GRAY"))[,, 1]

  for (src_gpu in c(FALSE, TRUE)) {
    for (dst_gpu in c(FALSE, TRUE)) {
      src <- on_device(sample_image(), src_gpu)
      dst <- on_device(zeros(3, 4, 1, "8U"), dst_gpu)
      changeColorSpace(src, "BGR", "GRAY", target = dst)

      expect_equal(
        device_array(dst)[,, 1],
        expected,
        info = paste("src GPU:", src_gpu, "dst GPU:", dst_gpu)
      )
    }
  }
})

test_that("subImage() crops the same region on every device pair", {
  expected <- as.array(sample_image())[1:2, 2:4, ]

  for (src_gpu in c(FALSE, TRUE)) {
    for (dst_gpu in c(FALSE, TRUE)) {
      src <- on_device(sample_image(), src_gpu)
      dst <- on_device(zeros(2, 3, 3, "8U"), dst_gpu)
      subImage(src, 2, 1, 3, 2, target = dst)

      expect_equal(
        device_array(dst),
        expected,
        info = paste("src GPU:", src_gpu, "dst GPU:", dst_gpu)
      )
    }
  }
})

test_that("border() pads the same way on every device pair", {
  expected <- array(0, c(6, 7, 3))
  expected[3:5, 2:5, ] <- as.array(sample_image())

  for (src_gpu in c(FALSE, TRUE)) {
    for (dst_gpu in c(FALSE, TRUE)) {
      src <- on_device(sample_image(), src_gpu)
      dst <- on_device(zeros(6, 7, 3, "8U"), dst_gpu)
      border(src, 1, 2, 1, 2, target = dst)

      expect_equal(
        device_array(dst),
        expected,
        info = paste("src GPU:", src_gpu, "dst GPU:", dst_gpu)
      )
    }
  }
})

test_that("tile() repeats the image the same way on every device pair", {
  expected <- as.array(sample_image())[rep(1:3, 2), rep(1:4, 3), ]

  for (src_gpu in c(FALSE, TRUE)) {
    for (dst_gpu in c(FALSE, TRUE)) {
      src <- on_device(sample_image(), src_gpu)
      dst <- on_device(zeros(6, 12, 3, "8U"), dst_gpu)
      tile(src, 2, 3, target = dst)

      expect_equal(
        device_array(dst),
        expected,
        info = paste("src GPU:", src_gpu, "dst GPU:", dst_gpu)
      )
    }
  }
})

test_that("changeColorSpace(), changeBitDepth() and border() work in place", {
  gray <- as.array(changeColorSpace(sample_image(), "BGR", "GRAY"))[,, 1]
  padded <- array(0, c(6, 7, 3))
  padded[3:5, 2:5, ] <- as.array(sample_image())

  for (gpu in c(FALSE, TRUE)) {
    img <- on_device(sample_image(), gpu)
    changeColorSpace(img, "BGR", "GRAY", target = "self")
    expect_equal(device_array(img)[,, 1], gray, info = paste("GPU:", gpu))

    img <- on_device(sample_image(), gpu)
    changeBitDepth(img, "16U", target = "self")
    expect_equal(bitdepth(img), "16U", info = paste("GPU:", gpu))
    expect_equal(
      device_array(img),
      as.array(sample_image()),
      info = paste("GPU:", gpu)
    )
  }

  for (gpu in c(FALSE, TRUE)) {
    img <- on_device(sample_image(), gpu)
    border(img, 1, 2, 1, 2, target = "self")
    expect_equal(device_array(img), padded, info = paste("GPU:", gpu))

    img <- on_device(sample_image(), gpu)
    border(img, 0, target = img)
    expect_equal(
      device_array(img),
      as.array(sample_image()),
      info = paste("GPU:", gpu)
    )
    expect_error(border(img, 1, target = img), "'target' must be")
  }
})

test_that("onGPU() reports the image device and checks its argument", {
  img <- zeros(2, 2, 1, "8U")
  expect_error(img$GPU)
  expect_identical(onGPU(img), FALSE)
  toGPU(img)
  expect_identical(onGPU(img), TRUE)
  expect_snapshot(error = TRUE, onGPU("a"))
})

test_that("toGPU() and fromGPU() keep the pixels", {
  img <- sample_image()
  toGPU(img)
  fromGPU(img)
  expect_equal(device_array(img), as.array(sample_image()))
})

test_that("toGPU() and fromGPU() return the image and check their argument", {
  img <- sample_image()
  expect_identical(toGPU(img), img)
  expect_identical(fromGPU(img), img)
  expect_snapshot(error = TRUE, toGPU("a"))
  expect_snapshot(error = TRUE, fromGPU("a"))
})

test_that("cloneImage() of a GPU image keeps it on the GPU with the same pixels", {
  img <- on_device(sample_image(), TRUE)
  copy <- cloneImage(img)
  expect_identical(onGPU(copy), TRUE)
  expect_equal(device_array(copy), as.array(sample_image()))
})

test_that("cloneImage() keeps the depth and channels and does not share memory", {
  for (cfg in list(c(3, "8U"), c(3, "16U"), c(4, "64F"))) {
    nch <- as.integer(cfg[1])
    img <- zeros(3, 4, nch, cfg[2])
    copy <- cloneImage(img)
    expect_identical(bitdepth(copy), cfg[2])
    expect_equal(nchan(copy), nch)
    expect_equal(dim(copy), dim(img))
    pset(copy, 1, 1, "white")
    expect_gt(sum(as.array(copy)), 0)
    expect_equal(sum(as.array(img)), 0)
  }
})

test_that("pset() and [<- reject a character color", {
  img <- zeros(2, 2, 1)
  expect_snapshot(error = TRUE, pset(img, 1, 1, matrix("a", 1, 1)))
  expect_snapshot(error = TRUE, img[1] <- "a")
})

test_that("pixel access on a GPU image gives an error that names fromGPU()", {
  img <- on_device(sample_image(), TRUE)
  expect_error(img[1] <- 255, "fromGPU")
})

test_that("pget(), pset() and [<- name the fix for an image on the GPU", {
  img <- on_device(sample_image(), TRUE)
  expect_snapshot(error = TRUE, pget(img, 1, 1))
  expect_snapshot(error = TRUE, pset(img, 1, 1, "red"))
  expect_snapshot(error = TRUE, img[1] <- 255)
})

test_that("image() does not change the matrix or array it reads", {
  m <- matrix(1:4, 2, 2)
  image(m)
  expect_identical(m, matrix(1:4, 2, 2))

  d <- matrix(c(1, 2, 3, 4), 2, 2)
  image(d)
  expect_identical(d, matrix(c(1, 2, 3, 4), 2, 2))

  a <- array(1:8, c(2, 2, 2))
  image(a)
  expect_identical(a, array(1:8, c(2, 2, 2)))

  f <- array(c(1, 2, 3, 4, 5, 6, 7, 8), c(2, 2, 2))
  image(f)
  expect_identical(f, array(c(1, 2, 3, 4, 5, 6, 7, 8), c(2, 2, 2)))
})

test_that("image() builds a 32S image from an integer matrix", {
  m <- matrix(1:6, 2)
  img <- image(m)

  expect_equal(dim(img), c(2, 3, 1))
  expect_equal(bitdepth(img), "32S")
  expect_equal(as.array(img)[,, 1], m)
})

test_that("image() builds a 64F image from a double matrix", {
  m <- matrix(c(0.5, 1.5, 2.5, 3.5, 4.5, 5.5), 2)
  img <- image(m)

  expect_equal(dim(img), c(2, 3, 1))
  expect_equal(bitdepth(img), "64F")
  expect_equal(as.array(img)[,, 1], m)
})

test_that("image() builds a 32S image from an integer array", {
  a <- array(1:18, c(2, 3, 3))
  img <- image(a)

  expect_equal(dim(img), c(2, 3, 3))
  expect_equal(bitdepth(img), "32S")
  expect_equal(as.array(img), a)
})

test_that("image() keeps the full precision of a double array", {
  a <- array(0.1 * (1:18), c(2, 3, 3))
  img <- image(a)

  expect_equal(bitdepth(img), "64F")
  expect_identical(as.array(img), a)
})

test_that("image() rounds and clips to the requested bit depth", {
  m <- matrix(c(-1, 2.6, 254.4, 300), 1)
  img <- image(m, bitdepth = "8U")

  expect_equal(bitdepth(img), "8U")
  expect_equal(c(as.array(img)), c(0, 3, 254, 255))
  expect_equal(bitdepth(image(array(1:4, c(2, 2, 1)), bitdepth = "32F")), "32F")
})

test_that("image() keeps NA as NaN in float images and rejects it otherwise", {
  for (m in list(matrix(c(NA_integer_, 1L), 1), matrix(c(NA_real_, 1), 1))) {
    for (depth in c("32F", "64F")) {
      expect_equal(c(as.array(image(m, bitdepth = depth))), c(NaN, 1))
    }
    expect_error(image(m, bitdepth = "8U"), "must not contain NA")
  }
  expect_error(image(matrix(NA_integer_)), "must not contain NA")
  expect_error(image(matrix(NaN), bitdepth = "32S"), "must not contain NA")
})

test_that("image() rejects an unknown bit depth and a depth for a file", {
  expect_error(image(diag(2), bitdepth = "9U"), "'bitdepth' must be")
  expect_error(image("a.png", bitdepth = "8U"), "'bitdepth' must be NULL")
  expect_error(image(), "image\\(\\) needs a file path")
  expect_error(image(bitdepth = "8U"), "image\\(\\) needs a file path")
})

test_that("image() puts row 1 of an array at the bottom of the image", {
  a <- array(1:18, c(2, 3, 3))
  f <- withr::local_tempfile(fileext = ".ppm")
  write.Image(changeBitDepth(image(a), "8U"), f)

  # A PPM file stores the top row first, pixel by pixel, as red, green, blue.
  stored <- tail(as.integer(readBin(f, "raw", 100)), 18)

  expect_equal(stored, c(aperm(a[2:1, , 3:1], c(3, 2, 1))))
})

test_that("image() keeps the values of an array with 1, 2 or 4 channels", {
  for (nch in c(1, 2, 4)) {
    a <- array(seq_len(3 * 5 * nch), c(3, 5, nch))
    expect_equal(as.array(image(a)), a)
  }
})

test_that("image() rejects a logical matrix", {
  expect_error(image(matrix(TRUE, 2, 2)), "'...' must be one string")
})

test_that("image() rejects a numeric argument without 2 or 3 dimensions", {
  expect_snapshot(error = TRUE, image(1:6))
  expect_snapshot(error = TRUE, image(array(1:6, 6)))
  expect_snapshot(error = TRUE, image(array(1L, c(2, 2, 2, 2))))
})

test_that("image() names the problem when the matrix or array is empty", {
  expect_snapshot(error = TRUE, image(matrix(numeric(0), 0, 0)))
  expect_snapshot(error = TRUE, image(array(1L, c(0, 2, 3))))
  expect_snapshot(error = TRUE, image(array(1L, c(2, 2, 0))))
})

test_that("image() names the path of a file that it cannot open", {
  expect_snapshot(error = TRUE, image("missing.png"))
  expect_snapshot(error = TRUE, image(""))
})

test_that("the file functions require one string as the path", {
  img <- zeros(2, 2, 3, "8U")

  for (path in list(NULL, NA_character_, c("a.png", "b.png"))) {
    expect_snapshot(error = TRUE, write.Image(img, path))
    expect_snapshot(error = TRUE, readMulti(path))
    expect_snapshot(error = TRUE, writeMulti(path, list(img)))
    expect_snapshot(error = TRUE, readHIS(path))
  }
})

test_that("border() and `[<-` name the argument that is not valid", {
  img <- zeros(2, 2, 3, "8U")

  expect_snapshot(
    error = TRUE,
    border(img, 1, border_type = c("constant", "wrap"))
  )
  expect_snapshot(error = TRUE, border(img, 1, border_type = NULL))
  expect_snapshot(error = TRUE, border(img, c(1, 2)))
  expect_snapshot(error = TRUE, img[c(1, NA), 1] <- 1L)
  expect_snapshot(error = TRUE, img[1, NA_integer_] <- 1L)
})

test_that("extractChannel() rejects an integer64 channel", {
  img <- zeros(2, 2, 3)
  # an integer64 without the bit64 package: only its class matters here
  big <- structure(2, class = "integer64")

  expect_error(extractChannel(img, big), "'channel' must be an integer")
})

test_that("extractChannel(), zeros() and ones() require a number", {
  img <- zeros(2, 2, 3, "8U")

  expect_snapshot(error = TRUE, extractChannel(img, "2"))
  expect_snapshot(error = TRUE, extractChannel(img, TRUE))
  expect_snapshot(error = TRUE, zeros(2, 2, TRUE))
  expect_snapshot(error = TRUE, ones(2, 2, "3"))
})

test_that("insertChannel() rejects an integer64 channel", {
  img <- zeros(2, 2, 3)
  # an integer64 without the bit64 package: only its class matters here
  big <- structure(2, class = "integer64")

  expect_error(
    insertChannel(img, big, zeros(2, 2, 1)),
    "'channel' must be an integer"
  )
})

test_that("insertChannel() requires a numeric channel", {
  img <- zeros(2, 2, 3, "8U")
  insert <- zeros(2, 2, 1, "8U")

  expect_snapshot(error = TRUE, insertChannel(img, "2", insert))
  expect_snapshot(error = TRUE, insertChannel(img, TRUE, insert))
})

test_that("Image functions name the argument in the required form", {
  img <- zeros(2, 2, 3, "8U")
  two <- zeros(2, 2, 2, "8U")
  deep <- zeros(2, 2, 1, "16U")

  expect_snapshot(error = TRUE, extractChannel(img, 1, target = two))
  expect_snapshot(error = TRUE, extractChannel(img, 1, target = deep))
  expect_snapshot(error = TRUE, insertChannel(img, 1, two))
  expect_snapshot(error = TRUE, insertChannel(img, 1, deep))
  expect_snapshot(error = TRUE, pget(img, 1:2, 1))
  expect_snapshot(error = TRUE, pset(img, 1:2, 1, "red"))
  expect_snapshot(error = TRUE, border(1, 1))
  expect_snapshot(error = TRUE, tile(1))
})

test_that("Image functions require a target of the expected shape", {
  img <- zeros(4, 6, 3, "8U")
  wrong <- zeros(2, 2, 3, "8U")

  expect_snapshot(error = TRUE, cloneImage(img, target = wrong))
  expect_snapshot(
    error = TRUE,
    extractChannel(img, 1, target = zeros(2, 2, 1, "8U"))
  )
  expect_snapshot(error = TRUE, border(img, 1, target = wrong))
  expect_snapshot(error = TRUE, tile(img, 2, 2, target = wrong))
  expect_snapshot(error = TRUE, subImage(img, 1, 1, 3, 3, target = wrong))

  target <- zeros(2, 2, 3, "8U")
  subImage(img, 1, 1, target = target)
  expect_equal(dim(target), c(2, 2, 3))
})

test_that("tile() names 'ny' and 'nx' when they are not single positive whole numbers", {
  img <- zeros(3, 4, 1, "8U")

  expect_snapshot(error = TRUE, tile(img, NA))
  expect_snapshot(error = TRUE, tile(img, 2, Inf))
  expect_snapshot(error = TRUE, tile(img, c(1, 2)))
  expect_snapshot(error = TRUE, tile(img, 1.5))
  expect_snapshot(error = TRUE, tile(img, 0))
})

test_that("tile() refuses the image itself as target", {
  img <- zeros(2, 2, 3, "8U")

  expect_snapshot(error = TRUE, tile(img, 2, 2, target = img))
})

test_that("as.array(), as.matrix() and `[` name the fix when the image is on the GPU", {
  img <- on_device(sample_image(), TRUE)

  expect_snapshot(error = TRUE, as.array(img))
  expect_snapshot(error = TRUE, as.matrix(img))
  expect_snapshot(error = TRUE, img[1])
})

test_that("image() rejects a numeric vector without dimensions", {
  expect_error(image(1:6), "3 dimensions")
  expect_error(image(c(1, 2, 3)), "3 dimensions")
})

test_that("image() names the invalid argument", {
  expect_snapshot(error = TRUE, image(NA_character_))
})

test_that("write.Image() writes a .PAM file that can be read back", {
  file <- withr::local_tempfile(fileext = ".PAM")
  img <- zeros(2, 3, 4, "8U")

  write.Image(img, file)
  expect_identical(as.array(image(file)), as.array(img))
})

test_that("cloneImage() keeps the device of an existing target", {
  for (src_gpu in c(FALSE, TRUE)) {
    img <- zeros(3, 4, 1)
    pset(img, 2, 2, matrix(9))
    pixels <- as.array(img)
    if (src_gpu) toGPU(img)

    for (target_gpu in c(FALSE, TRUE)) {
      target <- zeros(3, 4, 1)
      if (target_gpu) toGPU(target)
      cloneImage(img, target = target)

      expect_identical(onGPU(target), target_gpu)
      if (target_gpu) fromGPU(target)
      expect_identical(as.array(target), pixels)
    }

    expect_identical(onGPU(cloneImage(img)), src_gpu)
  }
})

test_that("fromGPU() returns the image invisibly", {
  img <- toGPU(zeros(2, 3))

  out <- expect_invisible(fromGPU(img))
  expect_identical(out, img)
})

test_that("[<- rejects a value of the wrong length or with NA", {
  img <- zeros(2, 2, 1, "8U")
  img[] <- 7

  expect_error(img[1:2, 1:2] <- 1:3, "must divide")
  expect_error(img[1, 1] <- numeric(0), "must divide")
  expect_error(img[1, 1] <- NA, "must not contain NA")
  expect_identical(as.matrix(img), matrix(7, 2, 2))

  float <- zeros(1, 1, 1, "32F")
  float[1, 1] <- NA_integer_
  expect_true(is.nan(as.matrix(float)))
})

test_that("[<- recycles logical indices over rows and columns", {
  img <- zeros(4, 4, 1, "8U")
  img[c(TRUE, FALSE), c(FALSE, TRUE)] <- 9

  expected <- matrix(0, 4, 4)
  expected[c(1, 3), c(2, 4)] <- 9
  expect_identical(as.matrix(img), expected)
})

test_that("toGPU() returns the image invisibly", {
  img <- zeros(2, 3)

  out <- expect_invisible(toGPU(img))
  expect_identical(out, img)
})

test_that("toGPU() warns and keeps a GPU image on the GPU", {
  img <- toGPU(zeros(2, 3))

  expect_warning(toGPU(img), "already on the GPU")
  expect_true(onGPU(img))
})

test_that("fromGPU() warns and keeps a CPU image on the CPU", {
  img <- zeros(2, 3)

  expect_warning(fromGPU(img), "already on the CPU")
  expect_false(onGPU(img))
})

test_that("dim() returns integers, and size arithmetic does not overflow", {
  img <- zeros(3, 5, 2)

  expect_identical(dim(img), c(3L, 5L, 2L))
  expect_error(tile(img, 1000000000L, 1L), "2147483647")
})

test_that("nchan() names the argument when x is not an Image", {
  expect_snapshot(error = TRUE, nchan(1))
})

test_that("the functions with a target name 'target' when it is not valid", {
  img <- zeros(8, 8, 3, "8U")
  ch <- zeros(8, 8, 1, "8U")

  expect_snapshot(error = TRUE, cloneImage(img, target = NULL))
  expect_snapshot(error = TRUE, cloneImage(img, target = NA))
  expect_snapshot(error = TRUE, cloneImage(img, target = c("new", "x")))
  expect_snapshot(error = TRUE, mergeChannels(list(ch, ch, ch), target = NULL))
  expect_snapshot(error = TRUE, mergeChannels(list(ch, ch, ch), target = NA))
  expect_snapshot(error = TRUE, extractChannel(img, 1, target = NULL))
  expect_snapshot(error = TRUE, extractChannel(img, 1, target = NA))
  expect_snapshot(error = TRUE, border(img, 1, target = NULL))
  expect_snapshot(error = TRUE, border(img, 1, target = NA))
  expect_snapshot(error = TRUE, subImage(img, 1, 1, 4, 4, target = NULL))
  expect_snapshot(error = TRUE, subImage(img, 1, 1, 4, 4, target = NA))
  expect_snapshot(error = TRUE, tile(img, 2, 2, target = NULL))
  expect_snapshot(error = TRUE, tile(img, 2, 2, target = NA))
})

test_that("border() gives an opaque border on an image with 4 channels", {
  for (nch in c(3, 4)) {
    img <- zeros(6, 6, nch, "8U")
    b <- border(img, 2, border_color = "red")

    expect_equal(
      c(pget(b, 1, 1)),
      c(0, 0, 255, if (nch == 4) 255),
      info = paste(nch, "channels")
    )
  }

  img <- zeros(6, 6, 4, "8U")
  b <- border(img, 2, border_color = "transparent")
  expect_equal(c(pget(b, 1, 1)), c(255, 255, 255, 0))

  b <- border(img, 2, border_color = "#FF000080")
  expect_equal(c(pget(b, 1, 1)), c(0, 0, 255, 128))
})

test_that("image() rejects an array with more than 4 channels", {
  expect_snapshot(error = TRUE, image(array(0L, c(4, 4, 5))))
  expect_snapshot(error = TRUE, image(array(0, c(4, 4, 8))))
  expect_equal(nchan(image(array(0L, c(4, 4, 4)))), 4)
})

test_that("dim(), nrow() and ncol() give the size of an Image", {
  img <- zeros(2, 3, 1)
  expect_equal(dim(img), c(2, 3, 1))
  expect_equal(nrow(img), 2)
  expect_equal(ncol(img), 3)
  expect_snapshot(error = TRUE, dim.Rcpp_Image(1))
})

test_that("an Image restored from a file is rejected", {
  f <- withr::local_tempfile()
  saveRDS(zeros(2, 2), f)
  img <- readRDS(f)

  expect_error(nchan(img), "must be an Image object")
  expect_error(bitdepth(img), "must be an Image object")
  expect_error(as.array(img), "restored from a file")
  expect_error(as.matrix(img), "restored from a file")
  expect_error(img[1, 1, ], "restored from a file")
})

test_that("operators, sum() and mean() reject a restored Image", {
  f <- withr::local_tempfile()
  saveRDS(zeros(2, 2), f)
  r <- readRDS(f)
  a <- zeros(2, 2)
  msg <- "restored from a file"

  for (op in list(add, subtract, multiply, divide, absdiff, bitAnd, bitOr)) {
    expect_error(op(a, r), msg)
    expect_error(op(r, a), msg)
    expect_error(op(a, a, r), msg)
    expect_error(op(r, 1), msg)
    expect_error(op(1, r), msg)
    expect_error(op(a, 1, r), msg)
  }

  expect_error(compare(a, r, ">"), msg)
  expect_error(compare(a, a, ">", r), msg)
  expect_error(compare(1, r, ">"), msg)
  expect_error(bitNot(r, "self"), msg)
  expect_error(bitNot(a, r), msg)
  expect_error(sum(r), msg)
  expect_error(sum(list(a, r)), msg)
  expect_error(sum(list(a), target = r), msg)
  expect_error(mean(list(a, r)), msg)
  expect_error(mean(list(a), target = r), msg)
})

test_that("an empty shell made with new() is not an open object", {
  shell <- methods::new(class(zeros(2, 2)))

  expect_false(isImage(shell))
  expect_error(onGPU(shell), "Image object")
})

test_that("nchan() and bitdepth() reject an empty Image", {
  expect_error(nchan(`_emptyImage`()), "must be an Image object")
  expect_error(bitdepth(`_emptyImage`()), "must be an Image object")
})

test_that("isImage() is FALSE for a Video", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  withr::defer(`_releaseVideo`(v))
  expect_identical(isImage(v), FALSE)
})

test_that("functions that create an image reject a size above the memory limit", {
  img <- zeros(2, 2, 1)
  target <- zeros(1, 1, 1)

  expect_snapshot(error = TRUE, zeros(2^30, 2^29, 4, "64F"))
  expect_snapshot(error = TRUE, ones(2^30, 2^29, 4, "64F"))
  expect_snapshot(error = TRUE, border(img, 2^30 - 2))
  expect_snapshot(error = TRUE, tile(img, 2^29, 2^29))
  expect_snapshot(error = TRUE, tile(img, 2^29, 2^29, target = target))
  expect_snapshot(error = TRUE, tile(img, 2^30, 1, target = target))
})

test_that("zeros() follows mem.maxVSize()", {
  old <- mem.maxVSize()
  withr::defer(mem.maxVSize(old))
  mem.maxVSize(1024)

  expect_snapshot(error = TRUE, zeros(40000, 40000, 1))
})

test_that("ones() sets every value to 1", {
  expect_true(all(as.array(ones(2, 3, 2, "16U")) == 1))
})

test_that("border() repeats the edge pixels with 'replicate'", {
  img <- sample_image()
  expect_equal(
    as.array(border(img, 1, border_type = "replicate")),
    as.array(img)[c(1, 1:3, 3), c(1, 1:4, 4), ]
  )
})

test_that("mergeChannels() rejects an empty list and a mismatched target", {
  chs <- splitChannels(zeros(2, 2, 3))
  expect_snapshot(error = TRUE, {
    mergeChannels(list())
    mergeChannels(chs[1:2], zeros(2, 2, 3))
    mergeChannels(chs, zeros(3, 2, 3))
    mergeChannels(chs, zeros(2, 3, 3))
    mergeChannels(chs, zeros(2, 2, 3, "16U"))
  })
})

test_that("mergeChannels() merges multi-channel images", {
  x <- list(zeros(2, 2, 2), ones(2, 2, 2))
  out <- mergeChannels(x)
  expect_equal(dim(out), c(2, 2, 4))
  expect_equal(range(as.array(out)[,, 3:4]), c(1, 1))
  target <- zeros(2, 2, 4)
  mergeChannels(x, target)
  expect_equal(as.array(target), as.array(out))
})

test_that("a CPU-only operation on a GPU image says to call fromGPU()", {
  img <- zeros(4, 4, 1, "8U")
  toGPU(img)

  expect_error(moments(img), "needs the image on the CPU. Call fromGPU")
})

test_that("cloneImage() returns nothing when it writes to a target", {
  expect_null(expect_invisible(cloneImage(zeros(2, 3), zeros(2, 3))))
})

test_that("subImage() rejects integer64, logical and overflowing arguments", {
  img <- zeros(3, 3, 1, "8U")
  # an integer64 without the bit64 package: only its class matters here
  big <- structure(1, class = "integer64")

  expect_snapshot(error = TRUE, {
    subImage(img, big, 1, 2, 2)
    subImage(img, 1, 1, big, 2)
    subImage(img, TRUE, 1, 2, 2)
    subImage(img, .Machine$integer.max, 1L, 2L, 2L)
  })
})
