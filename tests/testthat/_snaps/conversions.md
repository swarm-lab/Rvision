# changeColorSpace() names the argument that is not valid

    Code
      changeColorSpace(img, to = "GRAY")
    Condition
      Error in `changeColorSpace()`:
      ! 'from' must be a single string naming the color space of 'image'.

---

    Code
      changeColorSpace(img, "GRAY", gray)
    Condition
      Error in `changeColorSpace()`:
      ! 'to' must be a single string naming the color space to convert to.

---

    Code
      changeColorSpace(img, c("BGR", "RGB"), "GRAY")
    Condition
      Error in `changeColorSpace()`:
      ! 'from' must be a single string naming the color space of 'image'.

---

    Code
      changeColorSpace(1, "BGR", "GRAY")
    Condition
      Error in `changeColorSpace()`:
      ! 'image' must be an Image object.

---

    Code
      changeColorSpace(img, "BGR", "GRAY", target = "bad")
    Condition
      Error in `changeColorSpace()`:
      ! 'target' must be an Image object, "self" or "new".

# changeColorSpace() reports a conversion that does not exist

    Code
      changeColorSpace(img, "BGR", "BGR")
    Condition
      Error:
      ! Unknown conversion.

# changeBitDepth() names the argument that is not valid

    Code
      changeBitDepth(1, "8U")
    Condition
      Error in `changeBitDepth()`:
      ! 'image' must be an Image object.

---

    Code
      changeBitDepth(img, "8U", target = "bad")
    Condition
      Error in `changeBitDepth()`:
      ! 'target' must be an Image object, "self" or "new".

