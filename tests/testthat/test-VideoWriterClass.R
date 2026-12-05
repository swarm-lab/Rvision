test_that("videoWriter() writes to a path starting with ~", {
  home <- local_home()

  writer <- videoWriter("~/out.avi", "MJPG", 10, 20, 20)
  writeFrame(writer, zeros(20, 20, 3, "8U"))
  release(writer)

  expect_identical(file.exists(file.path(home, "out.avi")), TRUE)
})
