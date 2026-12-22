# writeFrame() names the Image object it needs

    Code
      writeFrame(w, "x")
    Condition
      Error in `writeFrame()`:
      ! 'frame' must be an Image object.

# getProp() and setProp() on a video writer check their arguments

    Code
      getProp(w, 1)
    Condition
      Error in `getProp.Rcpp_VideoWriter()`:
      ! 'property' must be one character string that is not NA.

---

    Code
      setProp(w, "IS_COLOR", "a")
    Condition
      Error in `setProp.Rcpp_VideoWriter()`:
      ! 'value' must be one number that is not NA.

# a restored video writer does not reach C++

    Code
      dim(w2)
    Condition
      Error in `dim.Rcpp_VideoWriter()`:
      ! 'x' must be a VideoWriter object that was not restored from a file.

# dim.Rcpp_VideoWriter() names the invalid argument

    Code
      dim.Rcpp_VideoWriter(1)
    Condition
      Error in `dim.Rcpp_VideoWriter()`:
      ! 'x' must be a VideoWriter object that was not restored from a file.

