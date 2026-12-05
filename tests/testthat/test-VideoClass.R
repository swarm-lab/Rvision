test_that("video() opens a file from a path starting with ~", {
  home <- local_home()
  sample <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
  file.copy(sample, file.path(home, "balloon.mp4"))

  vid <- video("~/balloon.mp4")
  withr::defer(release(vid))

  ref <- video(sample)
  withr::defer(release(ref))

  expect_equal(dim(vid), dim(ref))
})
