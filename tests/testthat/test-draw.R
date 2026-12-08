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
