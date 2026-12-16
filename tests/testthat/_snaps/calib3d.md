# undistort() names the valid values of target

    Code
      undistort(img, k, matrix(0, 1, 5), target = "x")
    Condition
      Error in `undistort()`:
      ! 'target' must be an Image object or "new".

# remap() names the valid values of border_type

    Code
      remap(img, map, map, border_type = "x")
    Condition
      Error in `remap()`:
      ! 'border_type' must be one of: constant, replicate, reflect, wrap, reflect_101, transparent.

# remap() names the valid values of target

    Code
      remap(img, map, map, target = "x")
    Condition
      Error in `remap()`:
      ! 'target' must be an Image object or "new".

