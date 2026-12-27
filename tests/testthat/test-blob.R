test_that("isBlob() tests the class blob only", {
  dots <- image(system.file("sample_img/dots.jpg", package = "Rvision"))
  expect_identical(isBlob(simpleBlobDetector(dots)), TRUE)
  expect_identical(isBlob(structure(1, class = c("other", "blob"))), TRUE)

  for (x in list(NULL, NA, "blob", data.frame(x = 1, y = 1, size = 1))) {
    expect_identical(isBlob(x), FALSE)
  }
})
