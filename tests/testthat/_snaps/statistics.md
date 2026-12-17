# min(), max() and mean() on an Image name the Image object they need

    Code
      min.Rcpp_Image(1)
    Condition
      Error in `min.Rcpp_Image()`:
      ! 'x' must be an Image object.

---

    Code
      max.Rcpp_Image(1)
    Condition
      Error in `max.Rcpp_Image()`:
      ! 'x' must be an Image object.

---

    Code
      mean.Rcpp_Image(1)
    Condition
      Error in `mean.Rcpp_Image()`:
      ! 'x' must be an Image object.

# mean() on a list names the valid values of target

    Code
      mean(list(img), target = "x")
    Condition
      Error in `mean.list()`:
      ! 'target' must be an Image object or "new".

# minMaxLoc(), countNonZero() and imhist() name the Image object

    Code
      minMaxLoc(1)
    Condition
      Error in `minMaxLoc()`:
      ! 'x' must be an Image object.

---

    Code
      countNonZero(1)
    Condition
      Error in `countNonZero()`:
      ! 'image' must be an Image object.

---

    Code
      imhist(1)
    Condition
      Error in `imhist()`:
      ! 'image' must be an Image object.

# imhist() names the depths it accepts

    Code
      imhist(zeros(2, 2, 1, "8S"))
    Condition
      Error in `imhist()`:
      ! 'image' must be an 8-bit (8U), 16-bit (16U) or 32-bit floating (32F) Image object.

