# readNext() on a stream names the valid values of target

    Code
      readNext(s, target = "x")
    Condition
      Error in `readNext.Rcpp_Stream()`:
      ! 'target' must be an Image object or "new".

# getProp() and setProp() on a stream check their arguments

    Code
      getProp(s, 1)
    Condition
      Error in `getProp.Rcpp_Stream()`:
      ! 'property' must be one character string that is not NA.

---

    Code
      setProp(s, "POS_FRAMES", "a")
    Condition
      Error in `setProp.Rcpp_Stream()`:
      ! 'value' must be one number that is not NA.

