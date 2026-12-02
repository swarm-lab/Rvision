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
      ! This is not an Image object.

---

    Code
      changeColorSpace(img, "BGR", "GRAY", target = "bad")
    Condition
      Error in `changeColorSpace()`:
      ! Invalid target.

# changeColorSpace() reports a conversion that does not exist

    Code
      changeColorSpace(img, "BGR", "BGR")
    Condition
      Error:
      ! Unknown conversion.

