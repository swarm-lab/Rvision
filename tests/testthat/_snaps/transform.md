# warpPolar() validates its arguments

    Code
      warpPolar(disc, mode = "bad")
    Condition
      Error in `warpPolar()`:
      ! mode must be 'linear' or 'log'.

---

    Code
      warpPolar(disc, target = "bad")
    Condition
      Error in `warpPolar()`:
      ! Invalid target.

---

    Code
      warpPolar(1)
    Condition
      Error in `warpPolar()`:
      ! 'image' is not an Image object.

