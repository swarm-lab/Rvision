test_that("readMulti() labels each page with the requested colorspace", {
  file <- system.file("sample_img/multipage.tif", package = "Rvision")
  pages <- readMulti(file, colorspace = "RGB")

  expect_equal(
    vapply(pages, colorspace, character(1)),
    rep("RGB", length(pages))
  )
})

test_that("tile() keeps the colorspace of image", {
  img <- zeros(4, 5, 3, "8U", "RGB")
  tiled <- tile(img, 2, 3)

  expect_equal(dim(tiled), c(8, 15, 3))
  expect_equal(colorspace(tiled), "RGB")
})

test_that("plot() restores par(mar) when drawing fails", {
  withr::local_pdf(withr::local_tempfile(fileext = ".pdf"))
  img <- zeros(10, 10, 1, "8U", "GRAY")
  local_mocked_bindings(rasterImage = function(...) stop("boom"))
  old <- par("mar")

  expect_error(plot(img), "boom")
  expect_equal(par("mar"), old)
})

test_that("readMulti() reports a file that is not an image", {
  file <- withr::local_tempfile(lines = "not an image")

  expect_snapshot(readMulti(file), error = TRUE)
})

test_that("pset() rounds and saturates values to the bit depth", {
  img <- zeros(2, 2, 1, "8U", "GRAY")
  x <- c(1, 2, 1)
  y <- c(1, 2, 2)
  pset(img, x, y, matrix(c(300, -5, 1.7), nrow = 1))

  expect_equal(as.numeric(pget(img, x, y)), c(255, 0, 2))
})

test_that("pset() rounds and saturates values for 3-channel and 16U images", {
  bgr <- zeros(2, 2, 3, "8U", "BGR")
  pset(bgr, 1, 1, matrix(c(300, -5, 1.7), nrow = 3))
  expect_equal(as.numeric(pget(bgr, 1, 1)), c(255, 0, 2))

  gray16 <- zeros(2, 2, 1, "16U", "GRAY")
  pset(gray16, c(1, 2), c(1, 2), matrix(c(70000, -5), nrow = 1))
  expect_equal(as.numeric(pget(gray16, c(1, 2), c(1, 2))), c(65535, 0))
})

test_that("an empty Image is created on the CPU", {
  expect_false(new(Image)$GPU)
})

test_that("writeMulti() rejects images on the GPU", {
  file <- withr::local_tempfile(fileext = ".tif")
  img <- zeros(10, 10, 1, "8U", "GRAY")
  img$toGPU()

  expect_snapshot(writeMulti(file, list(img)), error = TRUE)
})

test_that("readHIS() reads a HIS file from a path starting with ~", {
  home <- withr::local_tempdir()
  withr::local_envvar(HOME = home)
  values <- c(10L, 20L, 30L, 40L, 50L, 60L)
  header <- integer(49)
  header[9] <- 2L
  header[10] <- 3L
  con <- file(file.path(home, "test.his"), "wb")
  writeBin(c(header, values), con, size = 2)
  close(con)

  img <- readHIS("~/test.his")

  expect_equal(dim(img), c(2, 3, 1))
  expect_equal(sum(as.matrix(img)), sum(values))
})

test_that("readHIS() reports a file that does not exist", {
  file <- withr::local_tempfile(fileext = ".his")

  expect_snapshot(readHIS(file), error = TRUE)
})
