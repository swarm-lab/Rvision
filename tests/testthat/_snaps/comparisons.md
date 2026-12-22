# matchTemplate() names the Image object it needs

    Code
      matchTemplate("x", "y", "CCORR")
    Condition
      Error in `matchTemplate()`:
      ! 'image' must be an Image object.

# matchTemplate() names the template it needs to be an Image

    Code
      matchTemplate(img, "y", "CCORR")
    Condition
      Error in `matchTemplate()`:
      ! 'template' must be an Image object.

# matchTemplate() names the valid values of target

    Code
      matchTemplate(img, tpl, "CCORR", target = "x")
    Condition
      Error in `matchTemplate()`:
      ! 'target' must be an Image object or "new".

# inRange() names the valid values of target

    Code
      inRange(img, target = "x")
    Condition
      Error in `inRange()`:
      ! 'target' must be an Image object or "new".

