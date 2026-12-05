local_home <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  testthat::local_mocked_bindings(
    path.expand = function(path) sub("~", home, path, fixed = TRUE),
    .env = env
  )
  home
}
