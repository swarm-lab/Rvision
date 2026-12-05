test_that("stream() opens a file from a path starting with ~", {
  home <- local_home()
  sample <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
  file.copy(sample, file.path(home, "balloon.mp4"))

  live <- stream("~/balloon.mp4")
  withr::defer(release(live))

  expect_identical(isStream(live), TRUE)
})
