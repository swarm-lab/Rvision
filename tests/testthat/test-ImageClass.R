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
