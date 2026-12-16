# fillPoly() rejects a color with more than 4 values

    Code
      fillPoly(img, poly, color = c("red", "blue"))
    Condition
      Error:
      ! A color vector cannot have more than 4 numerical values.

# inpaint() names the valid values of target

    Code
      inpaint(img, mask, target = "x")
    Condition
      Error in `inpaint()`:
      ! 'target' must be an Image object, "self" or "new".

