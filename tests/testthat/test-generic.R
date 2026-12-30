restored <- function(x) {
  f <- withr::local_tempfile()
  saveRDS(x, f)
  readRDS(f)
}

test_that("a restored Image does not reach C++", {
  x <- restored(zeros(2, 2))

  expect_false(isImage(x))
  expect_snapshot(error = TRUE, dim(x))
  expect_snapshot(error = TRUE, onGPU(x))
  expect_snapshot(error = TRUE, simpleBlobDetector(x))
})

test_that("functions with a mask reject a restored Image", {
  img <- zeros(2, 2, 1, "32F")
  mask <- restored(zeros(2, 2, 1))

  expect_snapshot(error = TRUE, mean(img, mask = mask))
  expect_snapshot(error = TRUE, computeECC(img, img, mask))
  expect_snapshot(error = TRUE, findTransformECC(img, img, mask = mask))
  expect_snapshot(error = TRUE, matchTemplate(img, img, "SQDIFF", mask = mask))
})

test_that("an invalid window or output argument is not ignored", {
  img <- zeros(2, 2, 1, "32F")
  bad <- restored(img)

  expect_snapshot(error = TRUE, phaseCorrelate(img, img, window = bad))
  expect_snapshot(error = TRUE, cartToPolar(img, img, magnitude = bad))
  expect_snapshot(error = TRUE, cartToPolar(img, img, angle = bad))
  expect_snapshot(error = TRUE, polarToCart(img, img, x = bad))
  expect_snapshot(error = TRUE, polarToCart(img, img, y = bad))
})

test_that("a restored Image error names the argument and the call", {
  img <- zeros(2, 2)
  x <- restored(img)

  expect_snapshot(error = TRUE, add(img, x))
})

test_that("a restored Video does not reach C++", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  x <- restored(v)

  expect_false(isVideo(x))
  expect_snapshot(error = TRUE, dim(x))
  expect_snapshot(error = TRUE, queue(x))
})

test_that("a restored Queue does not reach C++", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  q <- queue(v, size = 3, delay = 1e9)
  x <- restored(q)

  expect_false(isQueue(x))
  expect_snapshot(error = TRUE, dim(x))
  expect_snapshot(error = TRUE, readNext(x))
  expect_snapshot(error = TRUE, readNext(x, target = zeros(2, 2)))
})

test_that("a Stream with a null pointer does not reach C++", {
  # A real Stream needs a camera
  x <- structure(list(.pointer = new("externalptr")), class = "Rcpp_Stream")

  expect_false(isStream(x))
  expect_snapshot(error = TRUE, dim(x))
})
