# morph() names the valid values of target (default kernel)

    Code
      morph(img, "erode", target = "x")
    Condition
      Error in `morph()`:
      ! 'target' must be an Image object, "self" or "new".

# morph() names the valid values of target (custom kernel)

    Code
      morph(img, "erode", kernel = matrix(1, 3, 3), target = "x")
    Condition
      Error in `morph()`:
      ! 'target' must be an Image object, "self" or "new".

