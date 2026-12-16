# resize() names the valid values of target

    Code
      resize(img, height = 5, width = 5, target = "x")
    Condition
      Error in `resize()`:
      ! 'target' must be an Image object or "new".

# flip() names the Image object it needs

    Code
      flip("x")
    Condition
      Error in `flip()`:
      ! 'image' must be an Image object.

# flip() names the valid values of target

    Code
      flip(img, target = "x")
    Condition
      Error in `flip()`:
      ! 'target' must be an Image object, "self" or "new".

