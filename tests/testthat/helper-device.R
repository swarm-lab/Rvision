sample_image <- function() {
  img <- zeros(3, 4, 3, "8U")
  pset(
    img,
    rep(1:4, each = 3),
    rep(1:3, 4),
    matrix(as.numeric(1:36), nrow = 3)
  )
  img
}

on_device <- function(img, gpu) {
  out <- cloneImage(img)
  if (gpu) {
    toGPU(out)
  }
  out
}

device_array <- function(img) {
  if (onGPU(img)) {
    fromGPU(img)
  }
  as.array(img)
}
